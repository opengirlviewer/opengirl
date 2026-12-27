{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.Frame.DrawLoopBody
--
-- Phase 0F Wave 5 extraction (2026-05-27) — the LOAD-BEARING extraction.
--
-- == Scope of this wave
--
-- Wave 5 lifts the outer per-object draw-loop iterator + the eye/eyelash
-- per-avatar sub-loop + the draw-count tally out of the @app\/OpenGirl.hs@
-- main do-block. It also absorbs the three Wave-2-deferred helpers
-- (@emitSkinnedSingle'@, @emitSkinnedPerFace'@, @unitFallback@) that
-- previously remained inline in @app\/OpenGirl.hs@ because their closures
-- spanned the rigged-mesh classifier branch + volume-cache miss branch.
--
-- The single entry point 'runDrawLoopBody' reproduces, bit-for-bit, the
-- iterator body that previously lived at @app\/OpenGirl.hs:5246-6214@
-- (post-Wave-4 line numbering):
--
--   * Per-object 'forM_' loop emitting 'DrawCommand' \/
--     'SkinnedDrawCommand' entries into the FFI bump arrays via the
--     'Viewer.Frame.DrawEmit' helpers.
--   * Per-kind branching: Avatar (proxy-skip) \/ Rigged-mesh (Bento,
--     mesh head, mesh clothing, sentinel fallthrough) \/ Static-mesh \/
--     Sculpt-map \/ Volumetric (volume-cache hit, volume-cache miss
--     with @unitFallback@).
--   * Scene graph Phase 3+4 add per object (when @sgMode && not avatarMoving@).
--   * Eye + eyelash per-avatar sub-loop (skipped on cache hit / sgWalking).
--   * Draw-count tally + draw-cache update + angvel surgical-update
--     dispatch + scene-graph populated-flag update.
--   * Bump-index 'free' + final @"DONE"@ 'crashPhasePtr' poke.
--
-- == Per-kind dispatcher split
--
-- The original inline body is /not/ a sequence of N per-kind passes —
-- it is a /single/ @forM_ drawLoopList@ where the per-iteration body
-- branches on @soPCode so == llPcodeAvatar@ then on @case meshBufs of
-- {Just h -> ... rigged-or-static ...; Nothing -> sculpt-or-volumetric}@.
--
-- We preserve this exact iteration order: the extracted entry point
-- contains a /single/ 'forM_' over 'dlfDrawLoopList' whose per-element
-- lambda branches into the same five kinds. Per-kind logic is grouped
-- into named @where@-bound helpers ('dispatchAvatar', 'dispatchRigged',
-- 'dispatchStatic', 'dispatchSculpt', 'dispatchVolumetric'). The helpers
-- close over the same 'DrawLoopBodyCtx' + 'DrawLoopFrameInputs' record
-- destructuring as the entry point, so GHC's simplifier sees five small
-- per-kind blocks instead of one ~700 LOC inline do-block.
--
-- == /CRITICAL — DO NOT RE-INTRODUCE these bugs/
--
-- > **Visibility classifier UNTOUCHED.** The predicates
-- > 'classifyMesh' \/ 'isNonSentinelTexIDs' \/ 'skinnedFaceInvisible' \/
-- > 'staticFaceInvisible' \/ 'staticLayerForFace' \/
-- > 'meshHeadLayerForFace' \/ 'meshHeadLayerSingle' \/
-- > 'findAvatarParent' \/ 'computeAvatarRootM44' \/
-- > 'resolveBakedTexFromAvatar' are /imported/ from
-- > "Viewer.Frame.DrawLoop" (Wave 3) and called verbatim. /No/
-- > re-classification or wrapper logic is introduced. Sclera fix
-- > @c8778c8@ preserved. CLAUDE.md: "DO NOT touch the visibility
-- > classifier — sclera fix is in c8778c8."
--
-- > **'crashPhasePtr' diagnostic pokes preserved verbatim.** All six
-- > 'pokeDrawCrash' section markers in the original scope are
-- > preserved byte-identical with the same call order:
-- >
-- >   * @"OBJ"@   — per-object loop-entry marker.
-- >   * @"RIG-S"@ — single-face skinned (rigged-mesh) draw, written
-- >                inside 'dispatchRigged' → absorbed @emitSkinnedSingle'@.
-- >   * @"RIG-F"@ — per-face skinned (rigged-mesh) draw, same dispatcher,
-- >                absorbed @emitSkinnedPerFace'@.
-- >   * @"EYE-L"@ — left eye system avatar draw (eye/eyelash sub-loop).
-- >   * @"EYE-R"@ — right eye system avatar draw (same sub-loop).
-- >   * @"LASH"@  — system avatar eyelash draw (same sub-loop).
-- >   * @"DONE"@  — final draw-loop-complete marker (run after counts tallied).
-- >
-- > In addition, three 'pokePhase' calls are preserved verbatim with
-- > the same call order:
-- >
-- >   * @pokePhase 32@ — before draw loop body (NOTE: in the original
-- >                     this fires /before/ 'runDrawLoopBody' is invoked;
-- >                     left at the call site in @app\/OpenGirl.hs@).
-- >   * @pokePhase 33@ — after the per-object loop, inside 'runDrawLoopBody'
-- >                     (formerly before the deleted eye/eyelash emission).
-- >   * @pokePhase 34@ — rigged mesh section (per-object, in
-- >                     'dispatchRigged').
-- >   * @pokePhase 35@ — non-rigged mesh section (per-object, in
-- >                     'dispatchStatic').
-- >
-- > CLAUDE.md: "DO NOT remove crashPhasePtr poke calls — they're crash
-- > diagnostics."
--
-- > **'paletteInvalidQueueRef' is NOT read or written here.** Carried
-- > forward from Wave 1 — palette buffers are freed on the render
-- > thread only via the queue pattern. This module reads
-- > 'peBonePalettePtr' (a stable pointer, no free) and may call
-- > 'PE.getOrBuildPalette' (which routes any palette frees through the
-- > Wave-1 'paletteInvalidQueueRef' pattern internally).
--
-- > **No 'forkIO' anywhere.** Render-thread-only. The per-object loop +
-- > eye/eyelash sub-loop + count tally all run on the calling thread.
--
-- > **No 'let !x = ...' strict-binding promotion** that changes IORef
-- > read timing. The original code uses ordinary @let@ bindings for
-- > impure reads (e.g. @let drawLoopList = ...@). We preserve laziness
-- > exactly: bang patterns appear in this module only at the same
-- > positions as in the original code.
--
-- == Effect-ordering preservation (Wave-5-specific failure-mode guard)
--
-- The original 1000-LOC do-block has a SPECIFIC execution sequence.
-- The Wave-5 dispatch flagged 4 sub-constraints; each one is
-- discharged here:
--
-- 1. /Per-object dispatch order matches the monolith./ Single 'forM_'
--    in 'runDrawLoopBody' (no multiple per-kind passes). Dispatch-on-kind
--    happens INSIDE the loop lambda, so iteration order = original
--    iteration order.
--
-- 2. /Shared-IORef read\/write sequencing preserved./ Reads + writes
--    against shared IORefs ('diagDcTotalRef', 'meshHeadAvatarsRef',
--    'visibleThisFrameRef', 'paletteTimeRef', 'curSg*Ref', 'volCacheRef',
--    'angVelDcMapRef', 'drawCache*Ref', etc.) occur at the same call
--    position relative to the surrounding @do@-block as in the original.
--    Where the original had a top-level @modifyIORef'@ at the start of
--    a branch, the dispatcher also has it at the start.
--
-- 3. /'crashPhasePtr' poke order intact./ The markers are a /sequence/.
--    @"RIG-S"@ → @"RIG-F"@ remain consecutive within a single
--    rigged-mesh dispatch. @"OBJ"@ → branch markers fire in original
--    order. @"DONE"@ remains last.
--
-- 4. /No strict-binding promotion changing forcing-time./ Where the
--    original had a lazy @let@ binding for a future read, this module
--    preserves it as a lazy let. Bang patterns only appear at original
--    positions (e.g. @!meshClass@ from 'classifyMesh').
--
-- == GHC INLINE discipline
--
-- Every exported function carries @{-# INLINE #-}@. Project-wide rule
-- (CLAUDE.md): @"Module extraction REQUIRES INLINE pragmas on all
-- exported functions — GHC binary layout sensitivity breaks TP without
-- them."@ This module is the load-bearing extraction for the
-- function-driven GHC peak; missing INLINE here would be a catastrophic
-- regression in the hottest loop of the renderer.
--
module Viewer.Frame.DrawLoopBody
  ( -- * Context (stable across-frame state)
    DrawLoopBodyCtx(..)
  , newDrawLoopBodyCtx

    -- * Per-frame inputs (loop-iteration values)
  , DrawLoopFrameInputs(..)

    -- * Entry point
  , runDrawLoopBody
    -- * DLBSPLIT 2026-08-17: the 20 level-2 leaves of dlbLoopMs + counters + worst leaf
  , takeDlbSplit
    -- * Which way the normals of a prim face point (read by prim-side-selftest)
  , legacyFaceSign
  , dlSplitLeafName
  , dsMarkBeforeCall
  , dsNow
  , dsInpBisect
    -- * STEP-7 7c shadow flag (read by the OpenGirl trigger)
  , skinOwnShadowEnabled
    -- * STEP-7 7d flip flag (engine owns skinned body draws; HS body reg suppressed)
  , skinOwnFlipEnabled
    -- * STEP-7 #6 re-home: pid-mint pre-pass gate + isolation oracle
  , skinPrePassEnabled
  , pidMintIsolateEnabled
    -- * STEP-7 LOOP-DELETE: skip dispatchRigged's material-resolve + emit (engine owns the render)
  , loopDeleteEnabled
    -- * fbTouch DELTA: change-gated built-mesh residency touch (default-ON opt-out + oracle flags)
  , fbTouchDeltaEnabled
  , fbTouchDeltaShadow
  , fbTouchDeltaNegctl
  , fbTouchBackstopEvery
  , readyRecomputeN
    -- * Scene-feed LEG-2 baked-tex residency poll (read at the OpenGirl call site)
  , pollTexPendReady
  , rawRootCensus                  -- [RAWROOT] blocking-texture census (2026-08-03)
    -- * Scene-feed LEG-2B mesh residency poll (same flag; read at the OpenGirl call site)
  , pollMeshPendReady
    -- * Incremental-readiness opt-out flag (read at the OpenGirl call site)
  , readyIncrEnabled
    -- * RUNG B 2026-08-17: the laziness barrier for the readiness-dirty union
  , Lazily(..)
  , unLazily
  , dirtyLidsLazyEnabled
    -- * SPEC#2 shared parent-index flags (read at the OpenGirl build site)
  , parentIndexEnabled
  , parentIndexOracleEnabled
    -- * PHASE-2 rung-2a: struct-gen re-key of the parent cache (2026-07-11)
  , parentGenKeyEnabled
  , pgenOracleNegCtlEnabled
    -- * palMs-reduction fold-fusion flags (2026-07-05 no-eyes arc)
  , palFuseEnabled
  , palFuseOracleEnabled
    -- * PALPREP-FUSE single-pass fusion flags (2026-07-11)
  , palPrepFuseEnabled
  , palPrepFuseOracleEnabled
  , palPrepFuseNegCtlEnabled
    -- * WORKER-WIDENING Inc-1: palPrep Grade-A onto the SDB worker (2026-07-11)
  , palPrepWorkerEnabled
  , palPrepWorkerNegCtlEnabled
  , palPrepAgeFreeEnabled        -- RIP-OUT #3: bundle-coupled gate (2026-08-05)
  , readySigGateEnabled          -- [HEALTH] feature-map (2026-07-12)
    -- * [DCDIAG] dispatch-attrition counters (2026-06-10)
  , readResetDcDiag
    -- * resolved!=drawn detector (C4-regression fix 2026-06-18)
  , readResetVisibleButWarmSkipped
  , peekVisibleButWarmSkipped
    -- * A1 step-3 material-key oracle capture (NON-PRODUCTION)
  , g_matKeyCapRef
  , canonicalMaterialKey
    -- * A3 stage-b NRDRAW hover-hash oracle capture (NON-PRODUCTION)
  , g_nrHoverCapRef
    -- * A2 Stage-b slice-1 skinned-draw oracle capture (NON-PRODUCTION)
  , g_skinRecCapRef
  , g_skinShadowArmed
    -- * Skin-input production arm (the C++ skinned build is unconditional)
  , g_skinProdArmed
    -- * CENSUS-V2 (2026-07-27): element counts of this module's PRIVATE
    --   process-lifetime maps, for the [RETAINER-CENSUS] line
  , drawLoopBodyCensus
  , ensureVolumeCached
  ) where

import Viewer.LaunchManifest (maskAvatarId)
import Foreign.Ptr (Ptr, castPtr, plusPtr, ptrToWordPtr, nullPtr, WordPtr)
import Foreign.Storable (peek, peekByteOff, peekElemOff, poke, pokeElemOff, sizeOf)
import Foreign.Marshal.Alloc (free, alloca, allocaBytes, callocBytes, mallocBytes)
import Data.Bits ((.&.), (.|.), xor, shiftR, shiftL)   -- READY-MEMOHASH: shiftL for the 64-bit UUID mixer
import GHC.Float (castFloatToWord32)
import Viewer.Frame.DrawCacheBuilt (markDrawCacheBuilt)
import Data.Int (Int64)
import Data.IORef
import Viewer.Frame.AvatarClosure (avatarClosureEnabled, readyPipeClosureEnabled, readyPreUsable)
import Data.Word (Word8, Word16, Word32, Word64)
import Control.Monad (when, unless, forM, forM_, foldM, void)
import Control.Exception (try, evaluate, SomeException)
import Data.Maybe (isNothing, isJust)
import Data.List (foldl', nub)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Unsafe as BSU   -- RIGLEAN: in-place slot wrap for the sentinel compare
import Numeric (showFFloat, showHex)
import GHC.Clock (getMonotonicTimeNSec)   -- [VOLGEN-SLOW]
import System.IO (Handle, hFlush, stdout, stderr, hPutStrLn)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Linear (V3(..), V4(..), M44, (!*!))

import Viewer.Animesh (currentAnimeshOwners)   -- lane-PET H1: owner roots in the grace/stick prune
import Renderer.Types
  ( DrawCommand(..), SkinnedDrawCommand(..)
  , MaterialParams(..), AlphaMode(..), alphaModeToWord32
  , RenderLayer(..), renderLayerToWord32
  , defaultDrawCommand, defaultSkinnedDrawCommand
  , defaultMaterialParams
  , BufferHandle, MaterialHandle, TextureHandle, PBRVertex(..), pvPos
  , pattern INVALID_TEXTURE, pattern INVALID_MATERIAL
  )
import Renderer.FFI
  ( rendererLookupTexture, rendererGetTextureState, rendererCreateMaterial
  , engineSetFaceCentroids
  , engineSetFaceSigns               -- [LEGACY-FACE-SIGN]
  , rendererSnapshotFailedTextures   -- [RAWROOT] terminal-fail discriminator
  , rendererSceneSnapshotCommittedSkinnedBodyAvatarIds
  , rendererSceneAddMulti
  , rendererPaletteRegister, rendererPaletteUpdate
  , rendererPaletteUpdateGather   -- S1a: birth-populate gather source at mint
  , rendererSceneUpdateTransform, rendererSceneRemove
  , engineRegisterSkinInput   -- A2 Stage-b slice-1 skinned-draw oracle (NON-PRODUCTION)
  , engineRiggedMeshSetInvbind -- STEP-7 7a additive: per-mesh invBind feed
  , engineAvatarSkinStateSet   -- STEP-7 7a additive: per-avatar skin-state feed
  , engineRiggedInvbindCount   -- STEP-7 7a validation counter
  , engineAvatarSkinStateCount -- STEP-7 7a validation counter
  , engineRiggedSetDecisions   -- STEP-7 7b shadow: rigged decision upsert
  , engineSkinInputBegin      -- A2 Stage-b PRODUCTION flip: begin a per-frame skin-input cycle
  , rendererGetEngineFrameCount -- [MUDDY P v4 D1 clock] engF= on [CLOUD-KEEP-V4H] / [ARRIVAL-GAP] (print-only)
  )
import Viewer.Win32 (queryPerformanceCounter)

import LLCommon.UUID
  ( LLUUID(..), uuidToString, uuidFromString, uuidBytes, isNull, nullUUID
  , isBakedSentinel, sentinelToBakedTEIndex, imgUseBakedHead
  , imgInvisible, imgWhite, uuidToMeshHash
  , defaultObjectTexture   -- READYCLOSE #2: IMG_DEFAULT_OBJECT, client-side default
  )
import LLPrimitive.TextureEntry (LLTextureEntry(..), teGetFullbright, teGetTexGen, uniformFaceEntries)
import TransformModel (Pos(..), Rot(..), Scale(..), buildModelMatrix, SL)
import Viewer.SceneTypes (SceneObject(..), VolumeParams(..))
import Viewer.SceneFFI
  ( CSceneObject, sceneGetObjectsBatch, cSceneObjectSize, cToSceneObject
  , sceneAvatarBakedTexIds, sceneMaxTexIds, cTextureEntrySize
    -- READY-DEDUP: the distinct peek + the peek-generalised batch
  , peekAvatarTexIds, peekAvatarTexIdsDistinctN
  , sceneAvatarBakedTexIdsDistinct, sceneAvatarBakedTexIdsDistinctN
  , sceneAvatarBakedTexIdsBatchWith )
import Viewer.SlimSpine (slimObjectsEnabled)
import Viewer.PrimGeom (llPcodeAvatar, soPos, soRot, buildObjectDraw, llPcodeLegacyTree, llPcodeLegacyGrass, isLegacyFoliage, billboardVertices, billboardIndices, buildFoliageModelMatrix)
import LLPrimitive.TreeSpecies (treeSpecies, grassSpecies, TreeSpecies(..), GrassSpecies(..))
import Viewer.Foliage (generateTreeMesh, generateGrassMesh)
import Viewer.PrimMesh (MeshType(..), FaceRange, selectMeshType)
import Viewer.Volume
  ( generatePrim, VolumeMesh(..), dequantizeParams, DequantizedParams(..)
  )
import Viewer.Frame.LampProbe (lampProbeGen)
import Viewer.SculptCache (SculptBuffers(..))
import Viewer.Skeleton
  ( defaultBodySize, defaultPelvisToFoot, defaultRestWorldMatricesCvScaled )
import Viewer.VisualParams (AvatarDistortions)
import Viewer.GLTFMaterialCache (GLTFMatEntry(..))
import Viewer.MeshCache
  ( MeshCache, MeshBuffersH, lookupMeshWithSnapshot, peekMesh, touchMesh
  , selectLODBuffers, selectLODBuffersEngine, eodDrawRecEnabled
  , mbGetIsRigged, mbGetSkinJointCount
  , gpuSkinSplitEnabled
  )
import qualified Viewer.GoldHighlight as GoldHighlight
import Viewer.Frame.DrawRecOracle
  ( drawRecOracleEnabled, drawRecRiggedDistanceLod
  , drawRecKeyNormal, drawRecOracleReset, drawRecOracleRecord, drawRecOracleCompare )
import Viewer.Camera (vSub, slToEnginePos, columnMajorToM44)
import Viewer.Materials
  ( createSimpleMaterial, createTexturedMaterial
  , createTexturedMaterialWith, createTexturedMaterialWith', createTexturedMaterialWithUV
  , createTexturedMaterialWithColor, createTexturedMaterialWithColorUV
  , createTexturedMaterialWithColorXform, khrToCenterXform
  , createTexturedMaterialWithColorA, createTexturedMaterialWithUVA
  , createTexturedMaterialWithColorUVA, createTexturedMaterialWithColorXformA
  , hasNonDefaultUV, hasNonDefaultColor, hasFullbrightOrGlow, linearizeTint
  , teUVKey, teColorKey, teFBGlowKey
  , createVertexBuffer, createIndexBuffer
  , createPrimBuffers   -- [PRIMTAN-CPP]
  , rememberMaterial
  )
import qualified Viewer.Skinning.PaletteEngine as PE
import Viewer.Skinning.PaletteEngine
  ( PaletteEngineCtx(..)
  , computeDistortedRest, pokeWorldMats, peekWorldMat
  )
import qualified Viewer.Frame.DrawEmit as DE
import Viewer.Frame.DrawEmit
  ( DrawEmitCtx(..), PerObjectArgs(..), PerObjectFns(..) )
import Viewer.Frame.DrawLoopParity
  ( ParityCtx
  , recordNonSkinnedEmit, recordObjectFingerprint
  , runParityCheck, objectMaterialFingerprint
  , bufferHashFromLOD
  )
import Viewer.Frame.RetainedDraw
  ( RetainedDrawCtx(..)
  , bufHashFromEmittedPtr, recordRetainedClassify, runRetainedTelemetry
  , recordPreEmitBlocks, checkPreEmitMatch, resetPreEmitFrame, logPreEmitSummary
  , staticFpAugNoTier
  )
import qualified Viewer.Frame.DrawLoop as DL
import Viewer.Frame.DrawLoop
  ( MeshClassification(..), classifyMesh
  , findAvatarParent, computeAvatarRootM44, resolveBakedTexFromAvatar
  , staticFaceInvisible, staticLayerForFace
  , skinnedFaceInvisible, meshHeadLayerSingle, meshHeadLayerForFace
  )
import Viewer.CloudParticleTest (cloudPlaceholderEnabled, cloudDrawnEnabled, syncCloudPlaceholders, recordCloudLoadState,
                                 cloudUntilLoadedEnabled, readCloudKeepAvatarIds,   -- [MUDDY P v2]
                                 filterHeldPresent)                                 -- [MUDDY P v5]
-- S3 (OPENGIRL_READY_PIPE): the worker-precomputed Phase-A grouping type. No cycle —
-- SceneDoubleBuffer's closure does not import DrawLoopBody.
import Viewer.SceneDoubleBuffer (ReadyGroupPre(..))
import qualified Viewer.Frame.TelPhase as TPH  -- [TELPHASE R5 2026-09-14] diagnostic-cadence de-clustering

-- ---------------------------------------------------------------------------
-- [HeadDiag] missing-head telemetry (2026-06-06)
-- ---------------------------------------------------------------------------
--
-- ALWAYS-ON, ungated, cheap per-frame counters that catch "avatar heads
-- vanish" WITHOUT a human looking at the screen. Module-level IORef CAFs so
-- they need no wiring through 'DrawLoopBodyCtx' / 'newDrawLoopBodyCtx' (the
-- ctx-record is already 60+ fields; threading 6 more counters + their main.hs
-- allocations would be a large diff for pure observability). Incremented in
-- the hottest rigged-draw path (a single 'modifyIORef'' per rigged mesh), then
-- snapshot+reset once every 120 frames in 'runDrawLoopBody' and printed as
--
--   [HeadDiag] frame=N meshHead(70j)=emit/seen hidden=H zeroIdx=Z
--              body(74j+)=emit/seen rigged=R eyes=E lash=L
--
-- Reading: meshHead seen-but-not-emit (emit << seen) ⇒ a 70-joint LeLutka-style
-- head mesh is being CLASSIFIED but dropped before the engine — check hidden
-- (skinnedFaceInvisible' hid every face) and zeroIdx (LOD picked an empty index
-- buffer). body emit << body seen ⇒ the 85-joint Bento body+face mesh (which
-- CARRIES the face for single-mesh-head avatars) is being dropped. If BOTH emit
-- counts track their seen counts but heads are still missing on-screen, the
-- drop is downstream in the ENGINE — see the [JointSkip] counter in
-- vk_engine.cpp (the MAX_JOINT_MATRICES overflow 'continue').
--
-- The counters are split mesh-head (exactly 70j) vs body-detail (74j+) because
-- the two carry the face for the two avatar topologies (separate mesh head vs
-- single body+head mesh) and we cannot tell from outside which the scene uses;
-- the split lets the log disambiguate.
-- All-objects-load arc (2026-06-11): per-frame prim volume-generation budget.
-- The old hardcoded 20 starved cold-loads (a 2k-distinct-prim region took
-- 100+ frames of stand-in unit boxes); paired with the dlbVolPendingRef
-- re-dispatch forcing, the budget now only bounds per-frame CPU, not final
-- correctness. OPENGIRL_VOL_GEN_BUDGET, default 48.
-- | [VOLGEN-TIMEBOX rung 13, 2026-09-09] the draw-loop spike class: a prim-arrival burst generated
-- 46 volumes in ONE frame (~7.5 ms each: Haskell sweep + list-marshalled GPU buffers) = 345 ms on
-- hs-render (TestVenue 95-av replay frame 2171; 65 ms at frame 1644). The count budget bounds work per
-- frame only in units, not time. This is the TIME budget: once the frame has spent it, further
-- misses are deferred exactly like a count-budget miss (volPending re-dispatch). At least one
-- generation always runs per frame (cold loads keep progressing; a single pathological prim can
-- still cost its own time once). OPENGIRL_VOL_GEN_BUDGET_MS, default 2; 0 = off (count-only).
{-# NOINLINE volGenHashOn #-}
volGenHashOn :: Bool
volGenHashOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_VOLGEN_HASH"
  pure $! v == Just "1"

{-# NOINLINE volGenNegCtl #-}
volGenNegCtl :: Bool
volGenNegCtl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_VOLGEN_NEGCTL"
  pure $! v == Just "1"

-- FNV-1a 64 over the float bit patterns, colours and indices of a generated volume.
volGenHash :: [PBRVertex] -> [Word16] -> Word64
volGenHash vs is =
  let step :: Word64 -> Word64 -> Word64
      step h x = (h `xor` x) * 1099511628211
      f h x = step h (fromIntegral (castFloatToWord32 x))
      v3 h (a, b, c) = f (f (f h a) b) c
      vert h (PBRVertex pos nrm (u, w) (tx, ty, tz, tw) (r, g, bb, aa)) =
        let h1 = v3 (v3 h pos) nrm; h2 = f (f h1 u) w; h3 = f (f (f (f h2 tx) ty) tz) tw
        in step (step (step (step h3 (fromIntegral r)) (fromIntegral g)) (fromIntegral bb)) (fromIntegral aa)
      hv = foldl' vert 14695981039346656037 vs
  in foldl' (\h i -> step h (fromIntegral i)) hv is

{-# NOINLINE volGenSpentNsRef #-}
volGenSpentNsRef :: IORef Word64
volGenSpentNsRef = unsafePerformIO (newIORef 0)

-- [MUDDY P v3] cumulative per-frame witnesses of the cloud block (print-only, [CLOUD-KEEP-V3]); render thread only.
{-# NOINLINE keepOvrFramesRef #-}
keepOvrFramesRef :: IORef Int
keepOvrFramesRef = unsafePerformIO (newIORef 0)

{-# NOINLINE keptNoCloudFramesRef #-}
keptNoCloudFramesRef :: IORef Int
keptNoCloudFramesRef = unsafePerformIO (newIORef 0)

{-# NOINLINE keptNoCloudMaxRef #-}
keptNoCloudMaxRef :: IORef Int
keptNoCloudMaxRef = unsafePerformIO (newIORef 0)

-- [MUDDY P v4 WITNESS] (Envy 12-21 prereg-DELTA conditions 1, 4 + ask (c)). PRINT-ONLY: no decision reads any of these.
-- PIN_RENDER: read and written only in the dlCloud leaf, on hs-render. No new sole-forcer domain: they hold Ints and lid
-- sets built from fields that leaf already forces (soLocalID; SceneObject fields strict, SceneTypes.hs:54).
--   H1 keptNotInAvatars = kept lids (the read set) that are not in dlfAvatars (no cloud is possible for them this frame).
{-# NOINLINE kniaFramesRef #-}
kniaFramesRef :: IORef Int
kniaFramesRef = unsafePerformIO (newIORef 0)

{-# NOINLINE kniaMaxRef #-}
kniaMaxRef :: IORef Int
kniaMaxRef = unsafePerformIO (newIORef 0)

-- | H1: lid -> first frame of its current keptNotInAvatars run (one [CLOUD-KEEP-KNIA] row when the run opens, one when
-- it closes).
{-# NOINLINE kniaSinceRef #-}
kniaSinceRef :: IORef (IntMap.IntMap Int)
kniaSinceRef = unsafePerformIO (newIORef IntMap.empty)

-- | H2: lid -> first frame of its current run in the keep-set read (keptSinceF).
{-# NOINLINE keptSinceRef #-}
keptSinceRef :: IORef (IntMap.IntMap Int)
keptSinceRef = unsafePerformIO (newIORef IntMap.empty)

-- | H3 ARRIVAL GAP (REPORT): one pending arrival = a lid in dlfAvatars (same self filter as `held`) with no cloud and no
-- draw yet. Frames are dlfFrameCount; -1 = not yet.
data ArrivalRec = ArrivalRec
  { arId    :: !LLUUID   -- soFullID (printed masked)
  , arF0    :: !Int      -- first frame in dlfAvatars
  , arT0    :: !Word64   -- getMonotonicTimeNSec at f0
  , arObj   :: !Bool     -- in dlfObjectsRaw at f0
  , arKeepF :: !Int      -- first frame in the keep-set read
  , arLdF   :: !Int      -- first frame with a loadedMap entry
  , arSeenF :: !Int      -- [D1] first seen: the open frame of the lid's KNIA run that closes at f0 (kept before it was
                         -- in dlfAvatars), else f0. Arrival window (Envy 12-21) = [seenF, f0); preFrames = f0 - seenF.
  }

{-# NOINLINE arrivalPendRef #-}
arrivalPendRef :: IORef (IntMap.IntMap ArrivalRec)
arrivalPendRef = unsafePerformIO (newIORef IntMap.empty)

-- | H3: lids already reported, while they stay in dlfAvatars (a lid that leaves and comes back is a new arrival).
{-# NOINLINE arrivalDoneRef #-}
arrivalDoneRef :: IORef IntSet.IntSet
arrivalDoneRef = unsafePerformIO (newIORef IntSet.empty)

-- | H3 counts: (reported via cloud or draw, left dlfAvatars before either, of the reported: initial).
{-# NOINLINE arrivalStatsRef #-}
arrivalStatsRef :: IORef (Int, Int, Int)
arrivalStatsRef = unsafePerformIO (newIORef (0, 0, 0))

-- | [MUDDY P v4] part 1 (Envy 12-21 GO): a KEPT avatar holds its cloud from the frame it is in the keep-set read, even
-- with no loadedMap entry yet (the v3 P5 class: a new arrival kept by the census before the 8-frame fold has its entry).
-- Default ON; OPENGIRL_CLOUD_KEEP_NOENTRY=0 is the opt-out (the v4 MOCK arm = the fix off).
{-# NOINLINE cloudKeepNoEntryEnabled #-}
cloudKeepNoEntryEnabled :: Bool
cloudKeepNoEntryEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CLOUD_KEEP_NOENTRY"
  pure (v /= Just "0")

{-# NOINLINE volGenBudgetNs #-}
volGenBudgetNs :: Word64
volGenBudgetNs = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_VOL_GEN_BUDGET_MS"
  pure $! case v >>= readMaybe of
    Just ms | ms >= (0 :: Double) -> round (ms * 1.0e6)
    _                              -> 2000000

{-# NOINLINE dlbVolGenBudget #-}
dlbVolGenBudget :: Int
dlbVolGenBudget = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_VOL_GEN_BUDGET"
  pure $ case v >>= readMaybe of
    Just n | n > 0 -> n
    _              -> 48

-- | [VOLPENDING-RESTORE 2026-08-18] Re-dispatch forcing for BUDGET-DEFERRED prim
-- volumes. Default ON; opt-out OPENGIRL_VOLPENDING_REDISPATCH=0.
--
-- WHY THIS EXISTS. 'ensureVolumeCached' generates at most 'dlbVolGenBudget' prim
-- volumes per frame; the rest MISS and are deferred. The mechanism that keeps a
-- deferred prim re-dispatchable until a frame with budget generates it —
-- 'dlbVolPendingRef' + volPendingLIDs (introduced fe9ecd9a5, "stand-in geometry
-- must not become permanent", the floating-pictures class) — had its insert/delete
-- DELETED as collateral of the draw-loop-deletion refactor (306085e5f), which
-- replaced 'dispatchVolumetric' with 'ensureVolumeCached'. The CONSUMER
-- (volPendingLIDs in drawLoopList candidateLids + the g_nrDeltaSet feed) survived,
-- but the ref is now only ever CLEARED, never populated — so a KEPT budget-deferred
-- prim's ONLY re-dispatch path became the mod-31 resync-shard WALK. Removing that
-- walk (OPENGIRL_MOD31_WALK_SHARD unset, the mod31fix) therefore STRANDS every
-- deferred prim uncached until a frustum exit/re-entry re-enters it via v2Delta —
-- measured: the Blue Moon lampshade (lid 6924) FIRST-dispatches then is never
-- retried with the walk off. This restores the deleted forcing so deferral heals
-- via volPending (bounded, self-emptying) instead of the wasteful full-shard walk.
{-# NOINLINE volPendingRedispatchOn #-}
volPendingRedispatchOn :: Bool
volPendingRedispatchOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_VOLPENDING_REDISPATCH"
  pure $! v /= Just "0"

{-# NOINLINE hdMeshHeadSeenRef #-}
hdMeshHeadSeenRef :: IORef Int
hdMeshHeadSeenRef = unsafePerformIO (newIORef 0)

{-# NOINLINE hdMeshHeadEmitRef #-}
hdMeshHeadEmitRef :: IORef Int
hdMeshHeadEmitRef = unsafePerformIO (newIORef 0)

{-# NOINLINE hdMeshHeadHiddenRef #-}
hdMeshHeadHiddenRef :: IORef Int
hdMeshHeadHiddenRef = unsafePerformIO (newIORef 0)

{-# NOINLINE hdMeshHeadZeroIdxRef #-}
hdMeshHeadZeroIdxRef :: IORef Int
hdMeshHeadZeroIdxRef = unsafePerformIO (newIORef 0)

-- A1 step-3 MATERIAL-KEY oracle (NON-PRODUCTION, OPENGIRL_DRAWBUILD_SHADOW only).
-- Render-thread only (single-threaded; forkIO banned), so module-level IORefs are
-- safe scratch — avoids threading two refs through DlbContext/DrawLoopFrameInputs.
-- g_matKeyEmitRef = the current object's per-slot canonical keys in EMIT ORDER
-- (prepended, so reverse at read). Reset at dispatchPrim start (gated). Appended
-- in getMaterialForFace'' once per emitted visible face. g_matKeyCapRef = the
-- frame's slot->canonical-key map (key objLID*256+slot), cleared per shadow frame
-- by OpenGirl, written at the capture site, read by the [DRAWREC-A1DIFF] diff.
{-# NOINLINE g_matKeyEmitRef #-}
g_matKeyEmitRef :: IORef [Word64]
g_matKeyEmitRef = unsafePerformIO (newIORef [])

-- ⚠ RESOLVED 2026-08-03, leg E2C3: THIS SITE DOES NOT RUN IN PRODUCTION. The STEP-7 FULL
-- DELETE branch at ~:3628 (`loopDeleteEnabled && not skinOwnShadowEnabled`, default ON since
-- 2026-06-28) hands EVERY skinned body draw to the engine self-build and skips dispatchRigged
-- entirely -- palette, invBind, pid, material and emit all live in C++ now. The census below
-- therefore reads rigged=0 forever, and that is not evidence about avatars: it is evidence
-- that the code is unreachable. The proof is the [HeadDiag] SEEN counters, which that same
-- early-exit branch deliberately keeps alive: on leg E2C3 frame 3720 it reports
--   meshHead(70j)=0/262  body(74j+)=0/429  rigged=2927     (format is emit/seen)
-- i.e. 2927 rigged meshes classified, ZERO reaching any emit path. Consequences for the
-- bake-flap arc (_BAKEFLAP_DESIGN_2026-08-03): E2 cannot be run here, and section 7.1's
-- proposed per-avatar re-scoping of `dupBakedHidden` would be a no-op on dead code. If the
-- beard has a duplicate-baked-head mechanism it is in the ENGINE build --
-- skFinishSlot / resolveSkinnedFaceMat in draw_builder.cpp -- and that is where the
-- discriminator has to be rebuilt. Independently: dlfBakedMeshSizes is EMPTY (bakedMeshSizesN=0,
-- keys=[]) on all 11 windows, matching the one-shot [MeshVis] dump's tex=[] on every 70-joint
-- mesh, so `_oldDupBakedHidden` would take its `Nothing -> False` branch even if it ran.
--
-- [BEARD-E2] the dup-baked-head DISCRIMINATOR (_BAKEFLAP_DESIGN_2026-08-03 §8 E2).
-- The whole Mechanism-A case rests on there being TWO TE-8 (head-bake sentinel) meshes
-- on one avatar; that was only ever inferred from the shape of the dead dedup code,
-- never observed. This is one bounded printf at the dispatch site, default ON, and it
-- settles the question: >=2 TE-8 objects with distinct mic on the SAME avatar in one
-- build = CONFIRMED; exactly one everywhere = REFUTED.
--
-- Bounded by DISTINCT FRAMES, not by line count: a per-line cap could truncate mid-frame
-- and manufacture a false "exactly one" reading, which is the answer the experiment is
-- supposed to be able to reject. State = (last frame logged, distinct frames logged).
-- Render-thread only, same discipline as g_matKeyEmitRef above.
{-# NOINLINE g_beardE2Ref #-}
g_beardE2Ref :: IORef (Int, Int)
g_beardE2Ref = unsafePerformIO (newIORef (-1, 0))

-- | How many distinct builds [BEARD-E2] reports before going silent.
beardE2Builds :: Int
beardE2Builds = 20

-- [BEARD-E2 v2] POSITIVE CONTROL. Leg R1A returned ZERO [BEARD-E2] lines over 8160 frames.
-- Zero would be a stronger refutation than the design's "exactly one" -- but only if the
-- probe was alive, and a silent instrument is exactly what rail 2 forbids treating as
-- evidence (the 16-day dark consumer). So the probe now runs a CENSUS on every 600th frame:
-- it counts every rigged dispatch it sees, how many carry any baked sentinel, how many are
-- 'isRiggedFallthrough', and how many carry the HEAD bake (TE 8) on face 0 vs on ANY face.
-- rigged>0 with te8Face0=0 is a LIVE zero; rigged=0 means the site was never reached and the
-- readout is void. The any-face column also widens the design's face-0-only predicate, so a
-- head bake sitting on a non-zero face cannot hide from the answer.
--
-- Cost: the census branch is one integer modulo per dispatched rigged object, and the
-- counters only move on 1 frame in 600.
{-# NOINLINE g_beardE2CensusRef #-}
g_beardE2CensusRef :: IORef (Int, Int, Int, Int, Int, Int)
  -- ^ (riggedSeen, anySentinel, riggedFallthrough, te8OnFace0, te8OnAnyFace, emptyTexList)
g_beardE2CensusRef = unsafePerformIO (newIORef (0, 0, 0, 0, 0, 0))

-- | [BEARD-E2-CENSUS] cadence. A WINDOW, not a single frame -- v2's single-frame sample
-- (frameCount mod 600 == 0) reported rigged=0 on all 13 samples of a 420s leg and looked
-- like a live zero, but the draw list is EMPTY on draw-cache-HIT frames and only ~21 pct of
-- frames rebuild; gcd(600, the rebuild cadence) made the sample land off every rebuild.
-- The existing always-on [HeadDiag] print caught rigged=3238 on frame 7440 of the same leg,
-- which is what exposed it. A 40-frame window misses every rebuild with probability
-- ~0.79^40 ~= 7e-5, so rigged=0 becomes a real zero instead of an aliasing artifact.
-- Banked shape: a cadence-sampled instrument must have its sample period checked against
-- the period of the thing it samples, or it measures the beat frequency instead.
beardE2CensusEvery :: Int
beardE2CensusEvery = 600

beardE2CensusWindow :: Int
beardE2CensusWindow = 40

-- ── [DLBBRK] R7: bracket the residue-5 dlbLoop hitch ───────────────────────────────────
-- dlbLoopMs (PerfTrace) = tPostLoop - tBeforeCall = this whole function up to the post-loop
-- timer. On frames where @frameCount \`mod\` 16 == 5@ -- the readiness-fold due tick, see
-- 'readyRecomputeN' -- that number is ~28ms against ~2.8ms off-residue, and it has survived
-- six merges. 'computeReadyAvatars' itself was MEASURED not to be it (readyMs 0.76ms/due,
-- [DRAWPROF]), so the occupant of the other ~27ms is unnamed. This splits the subject into
-- pre / loop / tail and accumulates the two residue classes SEPARATELY, so the readout says
-- which phase carries the hitch -- and, via the object/draw counts, whether the residue-5
-- frame does MORE work or the SAME work more slowly.
--
-- Self-cost: THREE QueryPerformanceCounter calls + four pointer peeks per frame, on a frame
-- whose off-residue mean is 2.8ms. The existing [DRAWPROF] instrument is per-OBJECT (~6 QPC
-- x N objects) and env-gated for exactly that reason; this one is per-PHASE and default-ON.
data DlbBrk = DlbBrk
  { dbN    :: !Int     -- ^ frames accumulated in this residue class
  , dbTot  :: !Int64   -- ^ QPC: function entry -> tPostLoop (the dlbLoopMs subject)
  , dbPre  :: !Int64   -- ^ QPC: entry -> first object (skin-input begin, readiness, clouds)
  , dbLoop :: !Int64   -- ^ QPC: the per-object dispatch loop
  , dbTail :: !Int64   -- ^ QPC: loop end -> tPostLoop (parity, retained telemetry)
  , dbObj  :: !Int     -- ^ objects the loop iterated
  , dbDc   :: !Int     -- ^ draw commands the loop emitted
  , dbSdc  :: !Int     -- ^ skinned draw commands the loop emitted
  }

emptyDlbBrk :: DlbBrk
emptyDlbBrk = DlbBrk 0 0 0 0 0 0 0 0

{-# NOINLINE g_dlbBrkR5Ref #-}
g_dlbBrkR5Ref :: IORef DlbBrk
g_dlbBrkR5Ref = unsafePerformIO (newIORef emptyDlbBrk)

{-# NOINLINE g_dlbBrkOffRef #-}
g_dlbBrkOffRef :: IORef DlbBrk
g_dlbBrkOffRef = unsafePerformIO (newIORef emptyDlbBrk)

-- | Fold one frame's phase split into its residue class's accumulator.
addDlbBrk :: Int64 -> Int64 -> Int64 -> Int64 -> Int -> Int -> Int -> DlbBrk -> DlbBrk
addDlbBrk tot pre lp tl nObj nDc nSdc b = b
  { dbN = dbN b + 1, dbTot = dbTot b + tot, dbPre = dbPre b + pre
  , dbLoop = dbLoop b + lp, dbTail = dbTail b + tl
  , dbObj = dbObj b + nObj, dbDc = dbDc b + nDc, dbSdc = dbSdc b + nSdc }

-- ─────────────────────────────────────────────────────────────────────────────────────
-- [DLBSPLIT] 2026-08-17 — LEVEL 2 of 'dlbLoopMs', main's #1 addressable row.
-- Prereg: _DLBSPLIT_PREREG_2026-08-17.md, committed before this code.
-- ⛔ INSTRUMENTS ONLY. No mechanism change; no performance claim.
--
-- SUBJECT. @dlbLoopMs = pfiTPostLoop - pfiTBeforeCall@ (PerfTrace.hs:1408) = the whole
-- of 'runDrawLoopBody' up to its post-loop stamp. On main it is 9.745 ms mean / 3.408
-- p50 / 116.17 p99, 1.49x BoxName's, and its parent 'drawLoopMs' is the dominant phase
-- on 555 frames > 150 ms (_MAIN_REBASE_2026-08-17.md 4.2 + 5).
--
-- ⚠ THE ROW WAS 0 % TILED. The dl* columns are 'dlbLoopMs'\'s SIBLINGS, not its
-- children: @drawLoopMs = dlXform + dlPrep + dlbLoop + dlPostLoop + dlMid + dlKept +
-- dlEnd@ (PerfTrace.hs:1374). 'DlbBrk' above splits it three ways but is print-only,
-- cumulative-since-frame-0, and far too coarse to name a mechanism.
--
-- WHY THE TAIL, NOT THE MEDIAN, IS THE POINT. Main's own 08-17 legs already carry the
-- shape in the [DLBBRK] line (@f=4080@): the readiness due tick @frame \`mod\` 16 == 5@
-- costs @totMs=62.878@ of which @preMs=59.274@, while the other 15/16 cost @4.705@ of
-- which @preMs=1.422@. Frame-weighted that is pre 5.04 / loop 3.30 / tail 0.001 — so
-- ~60 % of this row is a ONE-IN-SIXTEEN PRE-PHASE SPIKE, @p50 = 3.408@ is the
-- off-residue frame, and a median-only attribution names the wrong mechanism for most
-- of the mass. R7's own note records 'computeReadyAvatars' MEASURED at 0.76 ms/due, so
-- ~58 of those 59 ms are unnamed. The leaves below are placed to decide, not to guess,
-- between the three named suspects: 'computeReadyInputSig' (a fold over the whole of
-- 'dlfVisible', outside every existing bracket), a lazy 'Map'\/'Set' force landing on a
-- sibling leaf, and the fold itself.
--
-- SELF-COST. Nine QPC reads per frame in the pre\/tail phases plus FIVE per object in
-- the loop, against ~222 objects\/frame — ~1 100 reads, arithmetic bound ~25 us. The
-- five per-object stamp POINTS are not new: they are [DRAWPROF]'s own tTop\/tA\/tB\/tC\/tD,
-- which this instrument arms alongside the (default-off) profile flag rather than
-- duplicating. Accumulation is into a raw 'Ptr Int64' slab — one peek + one poke per
-- leaf, no boxing and no GC traffic on the render thread's hottest loop.
{-# NOINLINE dlbSplitOn #-}
dlbSplitOn :: Bool
dlbSplitOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_DLBSPLIT"
  pure (v /= Just "0")

-- | Witness cadence. ⛔ 127 IS PRIME, AND THAT IS THE WHOLE POINT — the evictsplit
-- 5.1 defect (a fixed cadence against a fixed period measures one phase forever, and a
-- witness that lies about which leaf is worst is worse than no witness) avoided BEFORE
-- the fact rather than after. Live periods inside this function: readiness
-- @mod 16 == 5@, [AvatarGate]\/[DRAWPROF]\/[DLBBRK] @mod 120 == 0@, beard census
-- @mod 600@, draw cache @mod 31@. @gcd(127, {16,120,600,31}) = 1@, so the witness
-- residue walks every phase of every one of them. The CSV is unaffected either way —
-- it carries every frame — this is the witness line's correctness only.
{-# NOINLINE dlbSplitEvery #-}
dlbSplitEvery :: Int
dlbSplitEvery = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_DLBSPLIT_EVERY"
  pure $! case v >>= readMaybe of { Just k | k >= 2 -> k; _ -> 127 }

-- | Frames whose whole-function span exceeds this many ms get a [DLB-TAIL] leaf
-- breakdown. 50 ms is the prereg's number: it sits far above the 4.7 ms off-residue
-- frame and just below the 62.9 ms residue-5 frame, so the line fires on the severity
-- tail and is silent at idle.
{-# NOINLINE dlbSplitTailMs #-}
dlbSplitTailMs :: Double
dlbSplitTailMs = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_DLBSPLIT_TAILMS"
  pure $! case v >>= readMaybe of { Just k | k > 0 -> k; _ -> 50.0 }

-- | Slab slots. Ids in 'dlSplitLeafName' are @slot + 1@ (1-based, matching
-- 'evSplitLeafName'\'s convention). APPEND ONLY — a corpus query joins on the id.
dlsArm, dlsRdyGate, dlsRdySig, dlsRdyFold, dlsRdyRest, dlsRehome :: Int
dlsGateTel, dlsCloud, dlsPreRest :: Int
dlsObjTop, dlsAvDisp, dlsAvRet, dlsFol, dlsPrim, dlsSkipNR :: Int
dlsSgAdd, dlsRetTel, dlsLoopRest, dlsTailTel, dlsTailRest, dlsInpBuild :: Int
dlsArm      = 0;  dlsRdyGate = 1;  dlsRdySig  = 2;  dlsRdyFold  = 3
dlsRdyRest  = 4;  dlsRehome  = 5;  dlsGateTel = 6;  dlsCloud    = 7
dlsPreRest  = 8;  dlsObjTop  = 9;  dlsAvDisp  = 10; dlsAvRet    = 11
dlsFol      = 12; dlsPrim    = 13; dlsSkipNR  = 14; dlsSgAdd    = 15
dlsRetTel   = 16; dlsLoopRest= 17; dlsTailTel = 18; dlsTailRest = 19
-- ★ Leaf 21, found by the first smoke leg's tiling FAILURE and added rather than
-- explained away: the 20 leaves above tile this function's own span exactly (three of
-- them are residuals by construction), yet they left a near-CONSTANT 1.83 ms / 37 % gap
-- against the CSV's dlbLoopMs. The gap is exactly @dlbBrkT0 - pfiTBeforeCall@, i.e. the
-- work between main's stamp and this function's first statement -- which is the WHNF
-- match on 'DrawLoopFrameInputs'. That record has 43+ STRICT fields, so the match forces
-- every one of them; a strict field holding a lazily-built snapshot pays for the whole
-- snapshot HERE. It is inside 'dlbLoopMs' and it was invisible.
dlsInpBuild = 20

-- ── dlInpBuild BISECT (leaves 22-25) ─────────────────────────────────────────────────
-- Leaf 21 said WHERE (the call boundary) but not WHICH of the record's 43+ strict
-- fields. These four split it by GROUP. Each group is closed by an 'evaluate' to WHNF
-- of fields that are ALREADY DECLARED STRICT, so the record's own match would have
-- forced exactly the same thunks to exactly the same depth: the work is identical and
-- only its ATTRIBUTION moves (the same forcing caveat as dlRdySig, and the parent is
-- still stamped outside all of it). A field that is not strict is NOT forced here --
-- forcing one would be adding work, which is a mechanism change, not an instrument.
dlsInpLists, dlsInpSnaps, dlsInpDirty, dlsInpCtx :: Int
dlsInpLists = 21  -- drawLoopList / avatars / visible
dlsInpSnaps = 22  -- the eight Map snapshots + the parent index
dlsInpDirty = 23  -- the readyDirtyLids 7-way IntSet.unions
dlsInpCtx   = 24  -- the DrawEmitCtx record

-- Counter slots (same slab, same read-and-zero; counts not ticks).
dlsNObj, dlsNSkip, dlsNAv, dlsNAvRet, dlsNPrim, dlsNFol :: Int
dlsNDc, dlsNSdc, dlsNVis, dlsTBefore :: Int
dlsNObj = 25; dlsNSkip = 26; dlsNAv  = 27; dlsNAvRet = 28; dlsNPrim = 29
dlsNFol = 30; dlsNDc   = 31; dlsNSdc = 32; dlsNVis   = 33
-- Scratch: main's pfiTBeforeCall stamp, published by 'dsMarkBeforeCall'. Not a counter
-- and not zeroed by the take -- it is overwritten every frame before the call.
dlsTBefore = 34

-- ── PRIMACTED "acted" counters (2026-08-18, _PRIMACTED_PREREG_2026-08-18.md) ──────────
-- DLBSPLIT §3.3's stated prerequisite: post-loop-delete 'dispatchPrim' emits 0 draws, so
-- the dc/sdc cursors are the WRONG "acted" measure. These nine partition the objects that
-- ENTER dispatchPrim ('dlsPrimN') by whether each produced a NEW/CHANGED durable side-
-- effect (ACTED) or reproduced already-cached state / did nothing (WASTED). Each is one
-- 'dsInc' beside an existing 'modifyIORef' dcd*Ref' / 'pure ()' at an ALREADY-forced
-- branch — no added force, no inline machinery (cliff discipline). Denominator = dlsPrimN.
-- PARTITION IDENTITY (Bar A, asserted in analysis): dlsNMissVol + dlsNWstVol + dlsNWstSculpt
-- + dlsNActClass + dlsNWstNoMesh + dlsNActRig + dlsNRigStub + dlsNWstHeldRig == dlsPrimN;
-- dlsNActVol ⊆ dlsNMissVol is the one deliberate sub-count (excluded from the partition sum).
dlsNActVol, dlsNMissVol, dlsNWstVol, dlsNWstSculpt, dlsNActClass :: Int
dlsNWstNoMesh, dlsNActRig, dlsNRigStub, dlsNWstHeldRig :: Int
dlsNActVol     = 35  -- prim: volume NEWLY generated + cached (ACTED)
dlsNMissVol    = 36  -- prim: volume cache MISS total (ACTED-need; ⊇ dlsNActVol)
dlsNWstVol     = 37  -- prim: volume cache HIT, no-op (WASTED — the big class)
dlsNWstSculpt  = 38  -- sculpt: own engine lane, no volume work (WASTED)
dlsNActClass   = 39  -- non-rigged mesh: classification (re)write (ACTED, first-sighting)
dlsNWstNoMesh  = 40  -- mesh object, buffers unresolved / not resident (WASTED)
dlsNActRig     = 41  -- rigged full dispatchRigged (ACTED — diag arm, ~0 in production)
dlsNRigStub    = 42  -- rigged loop-delete stub, engine owns draw (ACTED-bookkeeping, default)
dlsNWstHeldRig = 43  -- rigged held/gated 2C, emits nothing (WASTED)

-- ── PRIMSPLIT rung 0b (2026-09-04, BoxName draw-loop lane) ─────────────────────────────
-- The [DRAWPROF]-only stub bracket read 26 % of dlPrimMs on the current TestVenue capture
-- (falsifier for RIGSTUB-MEMO fired), so the remaining prologue mass is tiled here with
-- the SAME slab/read-and-zero discipline: the per-object 'hydrateForDraw' (outer loop),
-- the Just-h pre-branch block (mbGetIsRigged + touch + visible insert + non-rigged-class
-- map op) and the rigged loop-delete stub. Spans (ticks), END-appended to the CSV as
-- dlsPrimHydMs / dlsPrimPreMs / dlsPrimStubMs. All 0 under OPENGIRL_DLBSPLIT=0.
dlsPrimHyd, dlsPrimPre, dlsPrimStub, dlsPrimLeanRd :: Int
dlsPrimHyd  = 44  -- hydrateForDraw span (prim path only; foliage path not counted)
dlsPrimPre  = 45  -- dispatchPrim Just-h pre-branch block
dlsPrimStub = 46  -- rigged loop-delete stub (== [DRAWPROF] stubMs, now unconditional)
dlsPrimLeanRd = 47  -- RIGLEAN: the lean slot read inside the stub (subset of dlsPrimStub)

dlsLeafCount, dlsSlots :: Int
dlsLeafCount = 25
dlsSlots     = 48

-- | The accumulator. Raw off-heap Int64 slab: the per-object leaves are touched ~222
-- times a frame on the render thread, where 'modifyIORef'' on an @IORef Int64@ would
-- box a fresh Int64 every touch. Zeroed by 'takeDlbSplit' once per frame at the CSV
-- build, so at the readout site it holds exactly THIS frame's values.
{-# NOINLINE dlsSlab #-}
dlsSlab :: Ptr Int64
dlsSlab = unsafePerformIO (callocBytes (dlsSlots * 8))

-- | QPC read only when the split is armed; otherwise 0 and no syscall — the 'esNow' /
-- 'epNow' idiom, so @OPENGIRL_DLBSPLIT=0@ is byte-for-byte the old code.
{-# INLINE dsNow #-}
dsNow :: IO Int64
dsNow = if dlbSplitOn then queryPerformanceCounter else pure 0

-- | The per-object stamp: armed by EITHER this instrument or the pre-existing
-- (default-off) [DRAWPROF] flag, so the two share one set of stamp points.
{-# INLINE dsNowP #-}
dsNowP :: Bool -> IO Int64
dsNowP prof = if dlbSplitOn || prof then queryPerformanceCounter else pure 0

-- | Add a span to a leaf. One peek + one poke, no allocation.
{-# INLINE dsAcc #-}
dsAcc :: Int -> Int64 -> Int64 -> IO ()
dsAcc slot t0 t1 = when dlbSplitOn $ do
  v <- peekElemOff dlsSlab slot
  pokeElemOff dlsSlab slot (v + (t1 - t0))

-- | Bump a counter slot.
{-# INLINE dsInc #-}
dsInc :: Int -> Int -> IO ()
dsInc slot n = when dlbSplitOn $ do
  v <- peekElemOff dlsSlab slot
  pokeElemOff dlsSlab slot (v + fromIntegral n)

-- | Write a residual leaf: @parent span - the named leaves under it@. Signed on
-- purpose — a NEGATIVE residual would mean double-counted brackets, which is a defect
-- the reader must see rather than a number to clamp away.
{-# INLINE dsSetResid #-}
dsSetResid :: Int -> Int64 -> [Int] -> IO ()
dsSetResid slot parentSpan named = when dlbSplitOn $ do
  s <- foldM (\a i -> (a +) <$> peekElemOff dlsSlab i) 0 named
  pokeElemOff dlsSlab slot (parentSpan - s)

-- | Fixed leaf-id table (id = slot + 1). Stable across commits; APPEND, never renumber.
dlSplitLeafName :: Int -> String
dlSplitLeafName i = case i of
  1  -> "dlArm";     2  -> "dlRdyGate"; 3  -> "dlRdySig";  4  -> "dlRdyFold"
  5  -> "dlRdyRest"; 6  -> "dlRehome";  7  -> "dlGateTel"; 8  -> "dlCloud"
  9  -> "dlPreRest"; 10 -> "dlObjTop";  11 -> "dlAvDisp";  12 -> "dlAvRet"
  13 -> "dlFol";     14 -> "dlPrim";    15 -> "dlSkipNR";  16 -> "dlSgAdd"
  17 -> "dlRetTel";  18 -> "dlLoopRest";19 -> "dlTailTel"; 20 -> "dlTailRest"
  21 -> "dlInpBuild"
  22 -> "dlInpLists";  23 -> "dlInpSnaps"; 24 -> "dlInpDirty"; 25 -> "dlInpCtx"
  _  -> "none"

-- | Publish one of the four 'dlInpBuild' bisect groups (0..3 = lists\/snaps\/dirty\/ctx).
-- Called from main between 'dsMarkBeforeCall' and the record construction, so these
-- four plus the dlInpBuild remainder tile the call boundary exactly.
{-# INLINE dsInpBisect #-}
dsInpBisect :: Int -> Int64 -> Int64 -> IO ()
dsInpBisect g t0 t1 = dsAcc (dlsInpLists + g) t0 t1

-- | Publish main's @pfiTBeforeCall@ stamp so the call-boundary leaf can be closed
-- against the SAME stamp the CSV's 'dlbLoopMs' is measured from. Taking a fresh QPC
-- read here instead would leave a gap that no arithmetic could close.
{-# INLINE dsMarkBeforeCall #-}
dsMarkBeforeCall :: Int64 -> IO ()
dsMarkBeforeCall t = when dlbSplitOn $ pokeElemOff dlsSlab dlsTBefore t

-- | Read + zero the 20 leaf spans, the 9 counters and the frame's worst leaf. Called
-- once per frame by the CSV builder in @main@, exactly where 'takeEvictSplit' is —
-- a separate take rather than a widened tuple so a stale caller fails to COMPILE.
-- Every value is 0 under @OPENGIRL_DLBSPLIT=0@ (no QPC read is ever issued).
takeDlbSplit :: IO ([Int64], [Int64], [Int64], [Int64], Int64, Int)
takeDlbSplit = do
  leaves <- forM [0 .. dlsLeafCount - 1] $ \i -> do
              v <- peekElemOff dlsSlab i; pokeElemOff dlsSlab i 0; pure v
  cnts   <- forM [dlsNObj .. dlsNVis] $ \i -> do
              v <- peekElemOff dlsSlab i; pokeElemOff dlsSlab i 0; pure v
  -- PRIMACTED (2026-08-18): the nine "acted"-vs-"wasted" counters that partition
  -- dlsPrimN. Same read-and-zero discipline; 0 under OPENGIRL_DLBSPLIT=0.
  actCnts <- forM [dlsNActVol .. dlsNWstHeldRig] $ \i -> do
              v <- peekElemOff dlsSlab i; pokeElemOff dlsSlab i 0; pure v
  -- PRIMSPLIT rung 0b (2026-09-04): hydrate / pre-branch / stub spans. Same discipline.
  primSplit <- forM [dlsPrimHyd .. dlsPrimLeanRd] $ \i -> do
              v <- peekElemOff dlsSlab i; pokeElemOff dlsSlab i 0; pure v
  -- Worst leaf. Seeded at 0, not minBound: under OPENGIRL_DLBSPLIT=0 every leaf is
  -- exactly 0, and a minBound seed would still name leaf 1 as "worst" -- a NEGCTL
  -- deviation invented by the reporting rather than by the measurement. id 0 = none.
  let (wTk, wIx) = foldl' (\acc@(bt, _) (t, ix) -> if t > bt then (t, ix) else acc)
                          (0, -1) (zip leaves [0 ..])
  pure (leaves, cnts, actCnts, primSplit, wTk, wIx + 1)
{-# INLINE takeDlbSplit #-}

-- | Rigged-only filter: cache of LID -> meshID classified
-- NON-RIGGED. Populated in dispatchPrim when mbGetIsRigged returns False; an entry
-- whose meshID still matches lets the outer loop SKIP dispatchPrim entirely (no
-- lookupMeshWithSnapshot, no per-object lets) — the rebuild-spike removal, so the
-- loop iterates only RIGGED + UNCLASSIFIED objects. Keyed by meshID so an attachment
-- swap (meshID change) re-classifies (rigged-ness is a property of the mesh asset).
-- Render-thread only; single-threaded so the module-level IORef is safe scratch.
{-# NOINLINE g_nonRiggedClassRef #-}
g_nonRiggedClassRef :: IORef (Map.Map Word32 LLUUID)
g_nonRiggedClassRef = unsafePerformIO (newIORef Map.empty)

-- | Resolve a parsed GLTF material's declared alpha mode + cutoff into the
-- engine 'AlphaMode' the material-creation path consumes. gmeAlphaMode is the
-- glTF integer code (0=OPAQUE / 1=BLEND / 2=MASK; parsed in
-- GLTFMaterialCache). Foliage soft-blend fix (2026-06-21): BLEND → forward
-- transparent soft alpha; MASK → feathered cutoff-discard at the declared
-- cutoff; anything else → opaque (unchanged behavior). Caller gates this to
-- WORLD objects only — avatar attachments/clothing never reach here.
{-# INLINE resolveGltfAlpha #-}
resolveGltfAlpha :: GLTFMatEntry -> (AlphaMode, Float)
resolveGltfAlpha e = case gmeAlphaMode e of
  1 -> (AlphaModeBlend, gmeAlphaCutoff e)
  2 -> (AlphaModeMask,  gmeAlphaCutoff e)
  _ -> (AlphaModeOpaque, 0.5)

-- Legacy tree/grass billboard: one shared crossed-quad mesh (lazy-created on the
-- render thread on first foliage draw, when the renderer is up) + a per-texture
-- billboard-material cache. Borrowed process-lifetime state, like g_matKeyEmitRef.
{-# NOINLINE foliageBufRef #-}
foliageBufRef :: IORef (Maybe (BufferHandle, BufferHandle, Word32))
foliageBufRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE foliageMatRef #-}
foliageMatRef :: IORef (Map TextureHandle MaterialHandle)
foliageMatRef = unsafePerformIO (newIORef Map.empty)

-- v2: per-species procedural 3D mesh caches (generate + upload once per species,
-- instanced per object). Keyed by the wire species byte (soState).
{-# NOINLINE treeMeshCacheRef #-}
treeMeshCacheRef :: IORef (Map Word8 (BufferHandle, BufferHandle, Word32))
treeMeshCacheRef = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE grassMeshCacheRef #-}
grassMeshCacheRef :: IORef (Map Word8 (BufferHandle, BufferHandle, Word32))
grassMeshCacheRef = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE g_matKeyCapRef #-}
g_matKeyCapRef :: IORef (Map.Map Word64 Word64)
g_matKeyCapRef = unsafePerformIO (newIORef Map.empty)

-- A3 stage-b NRDRAW shadow oracle (OPENGIRL_NRDRAW_SHADOW): the frame's
-- slot->hoverHash map (key objLID*256+slot == the [NRDRAW-A3DIFF] diff key). The
-- Haskell picking hash (objHoverHash = uuidToMeshHash (soFullID so)) is the SAME
-- per object across all its slots, but we capture per-slot so the diff aligns
-- 1:1 with the C++ DrawBuildA1Rec.a1HoverHash. Cleared per shadow frame by
-- OpenGirl, written at the non-skinned capture site, read by the NRDRAW diff.
{-# NOINLINE g_nrHoverCapRef #-}
g_nrHoverCapRef :: IORef (Map.Map Word64 Word32)
g_nrHoverCapRef = unsafePerformIO (newIORef Map.empty)

-- A2 Stage-b slice-1 (OPENGIRL_DRAWBUILD_SHADOW): the frame's SDC-slot ->
-- (avatarLID, the Haskell-poked SkinnedDrawCommand) map, keyed by the SDC array
-- slot 'idx' (== the C++ SkinDrawA2Rec.slot). Cleared per shadow frame by
-- OpenGirl BEFORE the draw loop; written at each skinned emit (single + per-face)
-- ONLY when armed (g_skinShadowArmed); read by the [SKINREC-A2DIFF] diff. The
-- emit helpers ALSO call engineRegisterSkinInput with the same inputs so the C++
-- side can reassemble + diff. Render-thread only.
-- Clothing alpha-transparency flag (sheer clothing). DEFAULT-ON, opt-out via
-- OPENGIRL_CLOTHING_ALPHA=0 (yeuph 2026-06-21) — same env var + semantics as
-- Viewer.Occlusion.AvatarOcclusion.clothingAlphaEnabled (both read
-- OPENGIRL_CLOTHING_ALPHA, so render + occlusion agree on which faces are sheer).
-- Routes deliberately-sheer clothing faces (TE alpha 0.01..1.0) to alpha-blend + the
-- forward transparent pass. Set OPENGIRL_CLOTHING_ALPHA=0 to disable (opt-out).
{-# NOINLINE clothingAlphaEnabled #-}
clothingAlphaEnabled :: Bool
clothingAlphaEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CLOTHING_ALPHA"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- S5-hot / M44b: route dispatch's T/F/R/G reads through one freshly-fetched
-- full CSceneObject slot instead of forcing the slim boxed fields. DEFAULT-OFF
-- (OPENGIRL_S5_HYDRATE=1 to route; the exception to default-on: off-heap
-- migration increment held behind its own oracle until proven). Flag-off =
-- byte-identical to today. OPENGIRL_S5_HYDRATE_VERIFY=1 runs the per-object
-- [S5-HYDRATE-VERIFY] drift oracle (peeked lists vs boxed) without routing.
-- S5-hot routing is FORCED ON whenever the S6 slim marshal is armed
-- (OPENGIRL_SLIM_OBJECTS): a slim non-avatar prim carries EMPTY soTextureIDs/
-- soFaceData, so getMaterialForFace'' MUST source them from the bounded packed-slot
-- decode over the resident CSceneObject ('hydrateFaces') — the fat lists no longer
-- exist on the boxed record. (Avatars stay full, but they render via the skinned
-- path, not this per-face prim resolver.) M44b extends that same fetch to R/G
-- and carries the hydrated record through all six post-fetch readers.
{-# NOINLINE s5HydrateEnabled #-}
s5HydrateEnabled :: Bool
s5HydrateEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_S5_HYDRATE"
  let envOn = case v of { Just "1" -> True; Just "true" -> True; _ -> False }
  pure $! (envOn || slimObjectsEnabled)

{-# NOINLINE s5HydrateVerify #-}
s5HydrateVerify :: Bool
s5HydrateVerify = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_S5_HYDRATE_VERIFY"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

{-# NOINLINE s5HydrateVerifyRef #-}
s5HydrateVerifyRef :: IORef Int
s5HydrateVerifyRef = unsafePerformIO (newIORef 0)

-- M44b R/G starvation audit. DEFAULT-OFF, evidence-only, capped so a capture
-- cannot flood stderr. A row proves that a slim record's empty maps were
-- replaced from the same packed slot that already supplies T/F.
{-# NOINLINE rgHydrateAuditEnabled #-}
rgHydrateAuditEnabled :: Bool
rgHydrateAuditEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RG_HYDRATE_AUDIT"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

{-# NOINLINE rgHydrateAuditRef #-}
rgHydrateAuditRef :: IORef Int
rgHydrateAuditRef = unsafePerformIO (newIORef 0)

-- RIGLEAN (draw-loop rung 1, 2026-09-04, _RIGLEAN_DESIGN_2026-09-04.md §1.2): classify a
-- RIGGED mesh's texture list WITHOUT hydrating. The rigged loop-delete stub consumes
-- exactly one fact from the hydrated record -- 'isNonSentinelTexIDs' over the SAME
-- texIDs dispatchPrim would derive -- so this reads that fact straight off the packed
-- slot: the same 'sceneGetObjectsBatch' source 'hydrateFaces' uses (a fresh marshal
-- per call), but only texIdCount@120 / faceCount@119, each 16-byte texture slot
-- @121+16i (two Word64 zero-test == 'isNull'; 'unsafePackCStringLen' wraps the slot
-- bytes IN PLACE for 'isBakedSentinel' -- no copy, no pinned allocation, valid only
-- inside the alloca) and each face's colorA @841+74i+28. Offsets are the ones the
-- 'CSceneObject' Storable peek uses (SceneFFI.hs); 16 faces == sceneMaxFaces
-- (841 + 16*74 == 2025 == the hasMeshID offset).
-- Returns (needsFb, rawNonSentinel):
--   needsFb        -- the legacy 'needsFaceDataFallback' predicate over the RAW lists (any
--                     null texID, or faces non-empty and ALL colorA < 0.01). The caller then
--                     reproduces the legacy selection: the mesh-asset face-data snapshot
--                     entry replaces the raw list iff it has a non-empty texIDs list.
--                     (First ON leg, 21:38 ET: 39.5 % of rigged objects fire it -- it is a
--                     first-class path for rigged attachments, not a corner case.)
--   rawNonSentinel -- 'isNonSentinelTexIDs' over the RAW slot texture list.
-- Slot fetch n == 0 (object vanished between snapshot and now) mirrors 'hydrateFaces'
-- returning the record itself: the predicates over the record's own lists (empty under
-- SLIM). Non-SLIM config ('hydrateForDraw' is 'pure so' there): the boxed lists.
-- RIGLEAN rung 1b (2026-09-05, the READ): round 2 measured the lean read at 2.93 us/object,
-- 86 % of the lean stub. Two of its three parts are Haskell-side and draw-loop-local:
-- 'allocaBytes 2633' (a pinned allocation per object per frame) and the batch wrapper's
-- 'withArrayLen [lid]' + a SAFE ccall (capability release/reacquire per call). Replaced by
-- ONE process-lifetime scratch slot (render-thread only, like every other module-level
-- IORef here) and an UNSAFE import of the single-object entry 'scene_get_object' -- the
-- same read the batch performs for one id (shared-lock store read + marshal; the project
-- already imports scene_object_texsigs / the resolve lookups unsafe). The third part, the
-- C++ full-CSceneObject marshal, is measured by dlsPrimLeanRdMs after this change.
foreign import ccall unsafe "scene_get_object"
  c_rigLeanGetObject :: Word32 -> Ptr Word8 -> IO Word8

{-# NOINLINE g_rigLeanSlotPtr #-}
g_rigLeanSlotPtr :: Ptr Word8
g_rigLeanSlotPtr = unsafePerformIO (mallocBytes cSceneObjectSize)

rigLeanClassify :: SceneObject -> IO (Bool, Bool)
rigLeanClassify so
  | not (s5HydrateEnabled || s5HydrateVerify) = pure $! boxed (soTextureIDs so) (soFaceData so)
  | otherwise = do
      n <- c_rigLeanGetObject (soLocalID so) g_rigLeanSlotPtr
      if n == 0
        then do
          modifyIORef' g_rigLeanCntRef (\c -> c { rlNoSlot = rlNoSlot c + 1 })
          pure $! boxed (soTextureIDs so) (soFaceData so)
        else do
          let p = g_rigLeanSlotPtr
          fc  <- peekByteOff p 119 :: IO Word8
          tic <- peekByteOff p 120 :: IO Word8
          let nT = min (fromIntegral tic) sceneMaxTexIds
              nF = min (fromIntegral fc) (16 :: Int)
              goNull i
                | i >= nT   = pure False
                | otherwise = do
                    lo <- peekByteOff p (121 + i * 16) :: IO Word64
                    hi <- peekByteOff p (129 + i * 16) :: IO Word64
                    if lo == 0 && hi == 0 then pure True else goNull (i + 1)
              goAllLowA i
                | i >= nF   = pure True
                | otherwise = do
                    a <- peekByteOff p (841 + i * cTextureEntrySize + 28) :: IO Float
                    if a < 0.01 then goAllLowA (i + 1) else pure False
              goSent i
                | i >= nT   = pure False
                | otherwise = do
                    bs <- BSU.unsafePackCStringLen (castPtr (p `plusPtr` (121 + i * 16)), 16)
                    if isBakedSentinel (LLUUID bs) then pure True else goSent (i + 1)
          anyNull <- goNull 0
          needsFb <- if anyNull then pure True
                     else if nF > 0 then goAllLowA 0 else pure False
          s <- goSent 0
          let !rawNonSent = not s
          pure (needsFb, rawNonSent)
  where
    boxed tids fds =
      let needsFb = any isNull tids || (not (null fds) && all (\te -> teColorA te < 0.01) fds)
      in (needsFb, not (any isBakedSentinel tids))

-- M44b: hydrate all four slim-empty fat fields atomically from one packed
-- CSceneObject. Retain every spine field from the caller's frame snapshot; only
-- T/F/R/G are replaced. On an arrival race, retain the original record.
hydrateFaces :: SceneObject -> IO SceneObject
hydrateFaces so = allocaBytes cSceneObjectSize $ \buf -> do
  n <- sceneGetObjectsBatch [soLocalID so] buf 1
  if n == 0
    then pure so
    else do
      packed <- peek buf :: IO CSceneObject
      let full = cToSceneObject packed
          hydrated = so
            { soTextureIDs     = soTextureIDs full
            , soFaceData       = soFaceData full
            , soRenderMaterials = soRenderMaterials full
            , soGLTFOverrides  = soGLTFOverrides full
            }
          recoveredR = Map.null (soRenderMaterials so)
                       && not (Map.null (soRenderMaterials full))
          recoveredG = Map.null (soGLTFOverrides so)
                       && not (Map.null (soGLTFOverrides full))
      when (rgHydrateAuditEnabled && (recoveredR || recoveredG)) $ do
        row <- atomicModifyIORef' rgHydrateAuditRef $ \i -> let j = i + 1 in (j, j)
        when (row <= 64) $ hPutStrLn stderr
          ("[M44B-RG-HYDRATE] lid=" ++ show (soLocalID so)
           ++ " rawR=" ++ show (Map.size (soRenderMaterials so))
           ++ " rawG=" ++ show (Map.size (soGLTFOverrides so))
           ++ " fullR=" ++ show (Map.size (soRenderMaterials full))
           ++ " fullG=" ++ show (Map.size (soGLTFOverrides full)))
      pure hydrated

-- Preserve the old S5 verify contract while routing the complete hydrated
-- record. In a non-slim diagnostic run the boxed and packed views must match
-- bit-for-bit. In production slim mode, routing is forced on and the empty
-- boxed fat fields are deliberately replaced rather than compared as peers.
hydrateForDraw :: SceneObject -> IO SceneObject
hydrateForDraw so
  | not (s5HydrateEnabled || s5HydrateVerify) = pure so
  | otherwise = do
      hyd <- hydrateFaces so
      when (s5HydrateVerify && not slimObjectsEnabled) $ do
        let ht = soTextureIDs hyd
            hf = soFaceData hyd
            hr = soRenderMaterials hyd
            hg = soGLTFOverrides hyd
            boxT = soTextureIDs so
            boxF = soFaceData so
            boxR = soRenderMaterials so
            boxG = soGLTFOverrides so
            -- Bit-exact LLTextureEntry compare (NaN-safe: Float fields via
            -- castFloatToWord32; UUID fields via raw bytes; Word8 direct).
            teEqBits a b =
              uuidBytes (teID a) == uuidBytes (teID b)
              && uuidBytes (teMaterialID a) == uuidBytes (teMaterialID b)
              && teBump a == teBump b
              && teMediaFlags a == teMediaFlags b
              && castFloatToWord32 (teColorR a)  == castFloatToWord32 (teColorR b)
              && castFloatToWord32 (teColorG a)  == castFloatToWord32 (teColorG b)
              && castFloatToWord32 (teColorB a)  == castFloatToWord32 (teColorB b)
              && castFloatToWord32 (teColorA a)  == castFloatToWord32 (teColorA b)
              && castFloatToWord32 (teScaleS a)  == castFloatToWord32 (teScaleS b)
              && castFloatToWord32 (teScaleT a)  == castFloatToWord32 (teScaleT b)
              && castFloatToWord32 (teOffsetS a) == castFloatToWord32 (teOffsetS b)
              && castFloatToWord32 (teOffsetT a) == castFloatToWord32 (teOffsetT b)
              && castFloatToWord32 (teRotation a) == castFloatToWord32 (teRotation b)
              && castFloatToWord32 (teGlow a)    == castFloatToWord32 (teGlow b)
            mapBits m = [ (k, uuidBytes u) | (k, u) <- Map.toAscList m ]
            texDrift = if map uuidBytes ht == map uuidBytes boxT then 0 else (1 :: Int)
            faceDrift = if length hf == length boxF && and (zipWith teEqBits hf boxF)
                          then 0 else (1 :: Int)
            renderDrift = if mapBits hr == mapBits boxR then 0 else (1 :: Int)
            gltfDrift = if mapBits hg == mapBits boxG then 0 else (1 :: Int)
            drift = texDrift + faceDrift + renderDrift + gltfDrift
        row <- atomicModifyIORef' s5HydrateVerifyRef $ \i -> let j = i + 1 in (j, j)
        when (row <= 64 || drift > 0) $ hPutStrLn stderr
          ("[S5-HYDRATE-VERIFY] lid=" ++ show (soLocalID so)
           ++ " texDrift=" ++ show texDrift ++ " faceDrift=" ++ show faceDrift
           ++ " renderDrift=" ++ show renderDrift ++ " gltfDrift=" ++ show gltfDrift
           ++ " drift=" ++ show drift)
      pure (if s5HydrateEnabled then hyd else so)

-- STEP-7 7c: engine-owned rigged registration SHADOW. Default-OFF DIAGNOSTIC
-- (OPENGIRL_SKINOWN_SHADOW=1 — the exception to default-on: throwaway diagnostic,
-- deleted at the flip). When on, dispatchRigged upserts each rigged mesh's decision
-- to the engine and the per-frame [SKINOWN-DIFF] runs; flag-off = byte-identical.
{-# NOINLINE skinOwnShadowEnabled #-}
skinOwnShadowEnabled :: Bool
skinOwnShadowEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SKINOWN_SHADOW"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- STEP-7 7d: the FLIP (OPENGIRL_SKINOWN_FLIP=1). The ENGINE becomes the source of
-- skinned BODY draws (engine_build_skinned_draws_own → g_skinInputs) and the Haskell
-- per-object body registration is SUPPRESSED. dispatchRigged STILL runs (palette compute,
-- decision upsert, residency touch); eye/lash stay Haskell. Reversible (default-off);
-- device-lost-safe (engine builds only valid resident draws — proven by the 7c shadow).
-- ⚠ DEFAULT-ON (yeuph 2026-07-01 directive): paired with OPENGIRL_LOOPDELETE default-on
-- so the engine submits the self-built skinned draws by default (opt-OUT OPENGIRL_SKINOWN_FLIP=0).
-- KNOWN-BROKEN checkpoint (see loopDeleteEnabled).
{-# NOINLINE skinOwnFlipEnabled #-}
skinOwnFlipEnabled :: Bool
skinOwnFlipEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SKINOWN_FLIP"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- STEP-7 #6 re-home: the unified per-avatar pid-mint pre-pass (and the
-- activeSet widen that feeds it standing-avatar world-mats) runs whenever the
-- engine self-build is active — i.e. under the shadow OR the flip. OFF in the
-- normal viewer => the pre-pass never runs, activeSet is unchanged =>
-- byte-INERT. This is the SINGLE gate for #6's behavior change.
{-# NOINLINE skinPrePassEnabled #-}
skinPrePassEnabled :: Bool
skinPrePassEnabled = skinOwnShadowEnabled || skinOwnFlipEnabled

-- STEP-7 #6 ISOLATION oracle (OPENGIRL_PIDMINT_ISOLATE=1, default-OFF). Defeats
-- the tautology that the loop mint + the pre-pass mint both write
-- dlbSgAvatarPidRef: when set, the per-object loop's mint branch returns pid 0
-- WITHOUT minting (it keeps the decision upsert), so dlbSgAvatarPidRef can only
-- be populated by the #6 pre-pass. With the pre-pass minting BEFORE the loop,
-- the loop's Map.lookup still finds the pre-pass pid => commitPidZero stays 0
-- iff the re-home is correct. Only meaningful with skinPrePassEnabled on.
{-# NOINLINE pidMintIsolateEnabled #-}
pidMintIsolateEnabled :: Bool
pidMintIsolateEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PIDMINT_ISOLATE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- STEP-7 LOOP-DELETE (OPENGIRL_LOOPDELETE, DEFAULT-ON, opt-OUT =0): the engine
-- self-build (buildRiggedSkinInputSelf, fully decision-free) OWNS the skinned
-- render. FULL DELETE (2026-07-01 #2): the rigged live-branch of dispatchPrim no
-- longer calls dispatchRigged AT ALL — no palette/invBind/pid/material/emit/upsert.
-- Re-homed: invBind build+feed (OpenGirl D pre-pass), joint-pos overrides (N2
-- pre-pass), pid mint + restW birth (#6 pre-pass), restW moving-refill (split
-- refresh), mesh-head set + [HeadDiag] SEEN (hoisted into the rigged branch),
-- settle/interest-list (committedSkin). Pairs with the engine getenv
-- OPENGIRL_LOOPDELETE (routes the enum to Self) + OPENGIRL_SKINOWN_FLIP (submits).
-- =0 restores the FULL loop (the pre-delete good-viewer config, byte-identical).
-- OPENGIRL_SKINOWN_SHADOW=1 (diagnostic) also restores the full dispatch + emits so
-- PHASE-1 can [SKINOWN-DIFF] the engine self-build against the live HS reference.
{-# NOINLINE loopDeleteEnabled #-}
loopDeleteEnabled :: Bool
loopDeleteEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_LOOPDELETE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- RIGLEAN (draw-loop rung 1, 2026-09-04, DEFAULT-ON, opt-OUT OPENGIRL_RIGLEAN=0;
-- _RIGLEAN_DESIGN_2026-09-04.md): for a RIGGED mesh under the production loop-delete
-- stub, the outer loop takes 'dispatchRiggedLean' -- no 'hydrateForDraw', no
-- dispatchPrim prologue -- and reproduces the stub's side effects in legacy order.
-- Rung 0b measured the hydrate at 40 % of dlPrimMs and the rigged stub at 75-78 % of
-- the prim-path population (11.9 us/object on MISS-heavy frames). A pure DELETE: no
-- memo, no cache, no new getter. Legacy is taken automatically under
-- OPENGIRL_LOOPDELETE=0 / OPENGIRL_SKINOWN_SHADOW=1 / ovoid diag / drawbuild shadow cap.
{-# NOINLINE rigLeanEnabled #-}
rigLeanEnabled :: Bool
rigLeanEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RIGLEAN"
  let e = case v of { Just "0" -> False; Just "false" -> False; _ -> True }
  when (not e) $ putStrLn "[RIGLEAN] DISABLED via OPENGIRL_RIGLEAN=0 -- legacy hydrate + dispatchPrim for rigged"
  pure $! e

-- Same-input oracle cadence: every Nth frame the lean stub ALSO runs the legacy
-- derivation (hydrateForDraw -> fallback selection -> classifyMesh) into shadow and
-- compares the full MeshClassification. 0 = off. Default 16.
{-# NOINLINE rigLeanOracleEvery #-}
rigLeanOracleEvery :: Int
rigLeanOracleEvery = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RIGLEAN_ORACLE_EVERY"
  -- Diagnostic default-OFF (owner directive 2026-09-07; diagnostics never ship
  -- default-on). 0 disables via the `rigLeanOracleEvery > 0` guard at the call
  -- site (DrawLoopBody.hs:5009). Force >0 via OPENGIRL_RIGLEAN_ORACLE_EVERY=K at
  -- gate time to prove byte-identity of the lean rigged path.
  pure $! case v >>= readMaybe of { Just n | n >= 0 -> n; _ -> 0 }

-- NEGCTL (diagnostic, default OFF): the REFERENCE texIDs' sentinel-ness is inverted on
-- every oracle-checked object => [RIGLEAN] mism == chk on every window that checks.
{-# NOINLINE rigLeanNegCtl #-}
rigLeanNegCtl :: Bool
rigLeanNegCtl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RIGLEAN_NEGCTL"
  let e = case v of { Just "1" -> True; Just "true" -> True; _ -> False }
  when e $ putStrLn "[RIGLEAN] NEGCTL armed (OPENGIRL_RIGLEAN_NEGCTL=1) -- reference sentinel-ness inverted; mism == chk expected"
  pure $! e

-- Per-window counters (render-thread only; read-and-zero by the [RIGLEAN] line).
data RigLeanCnt = RigLeanCnt
  { rlLean   :: !Int   -- rigged stub handled by the lean path
  , rlHeld   :: !Int   -- held/gated rigged handled by the lean path
  , rlFb     :: !Int   -- of rlLean: the face-data fallback predicate fired (resolved lean)
  , rlNoSlot :: !Int   -- slot fetch n == 0 (record's own lists used)
  , rlChk    :: !Int   -- oracle-checked objects
  , rlMism   :: !Int   -- oracle mismatches
  }

{-# NOINLINE g_rigLeanCntRef #-}
g_rigLeanCntRef :: IORef RigLeanCnt
g_rigLeanCntRef = unsafePerformIO (newIORef (RigLeanCnt 0 0 0 0 0 0))

-- [PRIMSKIP] class 3 (lane-HOT 2026-11-22; memory/lanes/lane-HOT_CLASS3_DESIGN_2026-11-22.md,
-- Envy READ OK AC4F52CC). A prim/sculpt (soMeshID = Nothing) whose dispatchPrim visit is a pure
-- no-op -- a sculpt (own engine lane), or a prim whose volume is already in dlbVolCacheRef --
-- skips hydrateForDraw + dispatchPrim, and the outer loop reproduces that visit's side effects in
-- legacy order. No memo: the check reads the same `so` and the same live cache that
-- ensureVolumeCached reads, at the same loop position, so it takes the legacy decision.
-- soVolume is a slim spine field (SceneFFI peekSceneObjectSlim) and hydrateFaces keeps every
-- spine field, so the un-hydrated record carries the value the legacy lookup uses. Default ON.
--
-- Same-input oracle (diagnostic, default OFF: OPENGIRL_PRIMSKIP_ORACLE=1; needs the counter slab,
-- OPENGIRL_DLBSPLIT on = the default). On every frame with f mod 37 == 19 the skip is DISARMED,
-- the legacy visit runs, and the predicate is judged against what that visit actually did:
-- counter slots, DCDIAG refs, draw / shadow-draw indices, pending set, vol-cache size.
-- 37 IS PRIME AND COPRIME WITH {16, 120, 600, 31, 127}: a cadence sharing a factor with the
-- draw-cache / drawRec mod-31 period or a telemetry period measures one phase forever (the
-- defect the dlbSplitEvery note warns about). One [PRIMSKIP-ORACLE] line per fire, by class,
-- printed even when it checked nothing (skip lanes leave dlfDrawLoopList empty).
primSkipOracleEvery, primSkipOraclePhase :: Int
primSkipOracleEvery = 37
primSkipOraclePhase = 19

{-# NOINLINE primSkipOracleOn #-}
primSkipOracleOn :: Bool
primSkipOracleOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PRIMSKIP_ORACLE"
  let e = case v of { Just "1" -> True; Just "true" -> True; _ -> False }
  when (e && not dlbSplitOn) $
    putStrLn "[PRIMSKIP] ORACLE NOT ARMED: needs OPENGIRL_DLBSPLIT on (the counter slab is its truth)"
  when (e && dlbSplitOn) $
    putStrLn ("[PRIMSKIP] ORACLE armed: f mod " ++ show primSkipOracleEvery
              ++ " == " ++ show primSkipOraclePhase)
  pure $! e && dlbSplitOn

-- NEGCTL (diagnostic, default OFF): the predicate is inverted on every oracle-checked row
-- => mism == hit + sculpt + miss + other on every fire that checks a row.
{-# NOINLINE primSkipNegCtl #-}
primSkipNegCtl :: Bool
primSkipNegCtl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PRIMSKIP_NEGCTL"
  let e = case v of { Just "1" -> True; Just "true" -> True; _ -> False }
  when e $ putStrLn "[PRIMSKIP] NEGCTL armed (OPENGIRL_PRIMSKIP_NEGCTL=1) -- predicate inverted; mism == checked rows expected"
  pure $! e

-- Per-fire counters (render-thread only; read-and-zero by the [PRIMSKIP-ORACLE] line).
data PrimSkipCnt = PrimSkipCnt
  { psHit    :: !Int   -- checked rows whose legacy visit was a vol-cache HIT
  , psSculpt :: !Int   -- checked rows that were sculpts
  , psMiss   :: !Int   -- checked rows that took a vol-cache MISS
  , psOther  :: !Int   -- checked rows that were none of the three
  , psMism   :: !Int   -- predicate /= what the legacy visit did
  }

{-# NOINLINE g_primSkipCntRef #-}
g_primSkipCntRef :: IORef PrimSkipCnt
g_primSkipCntRef = unsafePerformIO (newIORef (PrimSkipCnt 0 0 0 0 0))

{-# NOINLINE g_primSkipMismRowsRef #-}
g_primSkipMismRowsRef :: IORef Int
g_primSkipMismRowsRef = unsafePerformIO (newIORef 0)

-- The slab's counter slots (the timing leaves move on every visit and are not state).
primSkipCntSlots :: [Int]
primSkipCntSlots = [dlsNObj .. dlsNVis] ++ [dlsNActVol .. dlsNWstHeldRig]

-- One legacy prim visit's observable state: counter slots, dcdAttempted, dcdStatic, the draw
-- and shadow-draw indices, the vol-pending set, the vol-cache size.
data PrimSkipSnap = PrimSkipSnap ![Int64] !Int !Int !Int !Int !IntSet.IntSet !Int

{-# NOINLINE primSkipSnap #-}
primSkipSnap :: Ptr Int -> Ptr Int -> IORef IntSet.IntSet -> Int -> IO PrimSkipSnap
primSkipSnap dcPtr sdcPtr pendRef vcSize = do
  cs <- mapM (peekElemOff dlsSlab) primSkipCntSlots
  a <- readIORef dcdAttemptedRef
  st <- readIORef dcdStaticRef
  dc <- peek dcPtr
  sdc <- peek sdcPtr
  p <- readIORef pendRef
  pure $! PrimSkipSnap cs a st dc sdc p vcSize

-- Judge the predicate against the visit. noop = exactly the effects the skip arm reproduces:
-- dcdAttempted +1, dcdStatic +1, (dlsNWstSculpt | dlsNWstVol) +1, every other counter slot 0,
-- no draw / shadow draw, the HIT's idempotent pending delete, the vol cache unchanged in size.
{-# NOINLINE primSkipCheck #-}
primSkipCheck :: Int -> Word32 -> Bool -> Bool -> PrimSkipSnap -> PrimSkipSnap -> IO ()
primSkipCheck frame lid isSculpt pred0
              (PrimSkipSnap c0 a0 s0 dc0 sdc0 p0 v0) (PrimSkipSnap c1 a1 s1 dc1 sdc1 p1 v1) = do
  let d = zipWith (-) c1 c0
      dAt slot = sum [ x | (k, x) <- zip primSkipCntSlots d, k == slot ]
      wantSlot = if isSculpt then dlsNWstSculpt else dlsNWstVol
      want = [ if k == wantSlot then 1 else 0 | k <- primSkipCntSlots ]
      pWant = if volPendingRedispatchOn && not isSculpt
                then IntSet.delete (fromIntegral lid) p0 else p0
      pendOk = p1 == pWant
      noop = d == want && a1 - a0 == 1 && s1 - s0 == 1 && dc1 == dc0 && sdc1 == sdc0
             && pendOk && v1 == v0
      predSkip = if primSkipNegCtl then not pred0 else pred0
      bad = predSkip /= noop
      bumpCls c
        | dAt dlsNWstSculpt == 1 = c { psSculpt = psSculpt c + 1 }
        | dAt dlsNWstVol == 1    = c { psHit = psHit c + 1 }
        | dAt dlsNMissVol == 1   = c { psMiss = psMiss c + 1 }
        | otherwise              = c { psOther = psOther c + 1 }
  modifyIORef' g_primSkipCntRef
    (\c -> let c' = bumpCls c in c' { psMism = psMism c' + (if bad then 1 else 0) })
  when bad $ do
    rows <- atomicModifyIORef' g_primSkipMismRowsRef (\i -> (i + 1, i + 1))
    when (rows <= 8) $ hPutStrLn stderr $
      "[PRIMSKIP-ORACLE] MISMATCH f=" ++ show frame ++ " lid=" ++ show lid
      ++ " sculpt=" ++ show isSculpt ++ " pred=" ++ show predSkip ++ " noop=" ++ show noop
      ++ " dAtt=" ++ show (a1 - a0) ++ " dStatic=" ++ show (s1 - s0)
      ++ " dDc=" ++ show (dc1 - dc0) ++ " dSdc=" ++ show (sdc1 - sdc0)
      ++ " pendOk=" ++ show pendOk ++ " dVc=" ++ show (v1 - v0)
      ++ " dSlots=" ++ show d

{-# NOINLINE g_rigLeanMismRowsRef #-}
g_rigLeanMismRowsRef :: IORef Int   -- stderr rows printed (capped at 8 per process)
g_rigLeanMismRowsRef = unsafePerformIO (newIORef 0)

-- fbTouch DELTA (2026-07-10, OPENGIRL_FBTOUCH_DELTA, DEFAULT-ON, opt-OUT =0): the
-- FULL-DELETE eviction-touch pass (readback ~2-4k built mesh UUIDs -> touchMesh +
-- visible-set insert, ~2.5ms/build-frame) re-derives the SAME touched set every
-- build frame in a settled crowd. Under this flag the pass runs only when the
-- engine's built-mesh content SIGNATURE changed (membership / LOD-band / eviction /
-- vb-ib re-mint) or the backstop cadence elapsed; the touched set is a pure function
-- of the UUID set so an unchanged signature => an identical touch outcome. =0 =
-- byte-identical legacy every-build-frame readback+touch (no signature FFI).
{-# NOINLINE fbTouchDeltaEnabled #-}
fbTouchDeltaEnabled :: Bool
fbTouchDeltaEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FBTOUCH_DELTA"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- fbTouch DELTA oracle (OPENGIRL_FBTOUCH_DELTA_SHADOW=1, throwaway diagnostic,
-- default-OFF, delete after leg): on a would-be-skip frame run the readback ANYWAY
-- and diff the ACTUAL built UUID set against the set touched at the last full-touch
-- frame. A signature-unchanged frame MUST have an identical set; a diff = a signature
-- collision / stale-sig bug. Prints [FBTOUCH-SHADOW] frames=N mism=M on the periodic
-- cadence (window print appears even at mism=0 — silence is not green).
{-# NOINLINE fbTouchDeltaShadow #-}
fbTouchDeltaShadow :: Bool
fbTouchDeltaShadow = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FBTOUCH_DELTA_SHADOW"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- fbTouch DELTA negative control (OPENGIRL_FBTOUCH_DELTA_NEGCTL=1, throwaway, delete
-- before ship): FREEZE the change signal — the effective signature is pinned to a
-- constant and the backstop is disabled, so after the first frame the delta ALWAYS
-- early-outs even while the real set churns. Run with the shadow on: the frozen
-- reference set diverges from the live set under any orbit/TP churn, provably firing
-- [FBTOUCH-SHADOW] mism>0. This proves the shadow is a LIVE detector, not a tautology.
{-# NOINLINE fbTouchDeltaNegctl #-}
fbTouchDeltaNegctl :: Bool
fbTouchDeltaNegctl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FBTOUCH_DELTA_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- fbTouch DELTA backstop cadence (OPENGIRL_FBTOUCH_BACKSTOP, default 4): force a
-- full re-touch every N build frames even when the signature is unchanged, so the
-- rendered set's eviction age is re-stamped. 4 is well inside BOTH the 60-frame
-- evict min-age AND the K=8 visSet history window (mirrors keptTouchEvery=4), so a
-- steady-state mesh is never allowed to age toward eviction between backstops.
{-# NOINLINE fbTouchBackstopEvery #-}
fbTouchBackstopEvery :: Int
fbTouchBackstopEvery = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FBTOUCH_BACKSTOP"
  pure $! case v >>= readMaybe of { Just n | n >= 1 -> n; _ -> 4 }

-- | Shared LID→avatar-root parent index (SPEC#2, perf-arc 2026-07-05,
-- OPENGIRL_PARENT_INDEX, **default OFF — premise REFUTED at 42av** 2026-07-05
-- night ABAB (pidxZperf/pidxYperf, matched 41.9/41.3av: drawLoopMs 19.35 vs
-- 18.14, palMs +0.52 build cost, no bucket improved). Mechanism: typical
-- parent chains are 1-3 Map hops (64 is a CAP, not depth) — an O(log n) index
-- lookup per call replaces work that was already ~1 hop, and the widened build
-- gate adds O(visible) on frames that skipped it. Correctness fully PROVEN
-- ([PIDX-ORACLE] drift=0, [DLB-READY] driftN=0 both arms) — retest shape if
-- revisited at 80av: short-circuit parentless objects before the Map.lookup,
-- and only consult the index for soParent/=0 chains. =1 enables.
-- When ON, the per-face material site (#1)
-- and the two readiness Phase-A sites (#3/#4) reuse the curGen-keyed parent
-- index built ONCE per frame at the palRehome/skinAvSet site
-- (app/OpenGirl.hs) instead of each re-walking the up-to-64-deep parent chain.
-- Key = curGen (content-gen), NOT struct-gen: a texture re-bake bumps curGen but
-- not struct-gen, and readiness reads 'soTextureIDs' off the cached parent, so a
-- struct-gen key would serve a stale ready verdict. Position site (#2,
-- 'computeAvatarRootM44') is DELIBERATELY excluded — it reads mutable
-- soPosX/Y/Z/soRot not covered by curGen, so it stays on the direct walk.
{-# NOINLINE parentIndexEnabled #-}
parentIndexEnabled :: Bool
parentIndexEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PARENT_INDEX"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Parent-index drift oracle (SPEC#2, OPENGIRL_PARENT_INDEX_ORACLE, default
-- OFF/opt-in diagnostic). When ON, the build site re-derives a sample of cached
-- parents from the SAME objectsRaw every 120 frames and asserts
-- topology-consistency ([PIDX-ORACLE] drift=0 required). Proves no stale entry
-- survived a curGen epoch it should not have; it is NOT a position guarantee
-- (position was never a cache consumer after excluding site #2).
{-# NOINLINE parentIndexOracleEnabled #-}
parentIndexOracleEnabled :: Bool
parentIndexOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PARENT_INDEX_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | PHASE-2 rung-2a (2026-07-11 bottleneck report §3): re-key the parent cache on
-- the C++ STRUCTURAL generation instead of the CONTENT generation. Default-ON
-- opt-out (@OPENGIRL_PARENT_GEN_KEY=0@ restores the exact curGen keying,
-- byte-identical). The parent memo (render 'peParentCacheRef' AND the worker's
-- 'rwParentCache', threaded via 'wiParentGen') was keyed on @curGen@
-- (sceneGetGeneration), which bumps on EVERY content write — texture/TE/sound/
-- gltf-override AND every quiet appearance-replace — so at a live venue it churns
-- every frame, clearing the cache wholesale → 13-20k @findAvatarParent@ 64-deep
-- walks/frame paid on BOTH threads. The STRUCT gen (sceneGetStructGeneration)
-- bumps ONLY on object add / remove / removeBatch / reparent / clear
-- (scene_object_manager.cpp: _sgInsertNew/_sgReplaceReparent[parentId||state||
-- pcode||animesh-mark changed]/_sgRemove/_sgClear; a QUIET replace bumps _sgReplaceQuiet, NOT
-- _structGen — V4 2026-07-04; the animesh mark joined lane-PET H1 11-04, since the
-- walks answer by it and it can arrive late). Parent-chain membership can change ONLY on those
-- structural mutations, so the struct gen is the EXACT invalidation key; content
-- churn cannot re-parent an object. The cached parent record is read ONLY for its
-- identity-stable soFullID/soLocalID (never position — site #2 stays on the direct
-- walk), so a within-gen quiet-replace position update on the cached parent is
-- correct-by-consumer. ORDERING: the struct gen is captured at the SAME frame-top
-- point as curGen (OpenGirl.hs:4855), BEFORE objectsRaw is built, so the cache tag
-- can never run AHEAD of the data (the red-team skew the old curGen comment cited
-- came from reading struct-gen ~4400 lines LATE at the palette site — this reads it
-- early). The mod-64 defensive scrub is retained render-side (cheap insurance).
{-# NOINLINE parentGenKeyEnabled #-}
parentGenKeyEnabled :: Bool
parentGenKeyEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PARENT_GEN_KEY"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | [PGEN-ORACLE] negative control (@OPENGIRL_PGEN_ORACLE_NEGCTL=1@, gate-leg-only,
-- default-off). When ON, the render-side mod-240 [PGEN-ORACLE] deliberately
-- compares ONE sampled parent against a WRONG expected value (a neighbouring
-- cache entry), so it MUST report mism>=1 — proving the soFullID comparator is
-- LIVE end-to-end (a mism=0 with negctl on = the assert is a tautology). Inert
-- unless the oracle itself is running (parentGenKeyEnabled).
{-# NOINLINE pgenOracleNegCtlEnabled #-}
pgenOracleNegCtlEnabled :: Bool
pgenOracleNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PGEN_ORACLE_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | palMs-reduction WI1 fold-fusion (2026-07-05 no-eyes arc). When ON, the
-- palette pre-pass builds visibleAvatarUUIDs / visibleAttachParents /
-- animThrottleD2Map in ONE foldl' over 'visible' instead of three separate
-- O(visible) comprehensions. Set-identical over the frame-immutable 'visible'
-- (Set.fromList == Set.insert fold; Map.fromList == Map.insert fold, both
-- last-writer-wins on dup keys). ⛔ FLIPPED default-OFF 2026-07-07 (opt-IN =1):
-- part of the palfuse-arc trio held OFF by the 0.1%-lows regression verdict
-- (_REGRESSION_VERDICT_2026-07-07.md — trio-off recovers p99.9 936→369ms at
-- matched crowd; see AnimationState.hs animPoseFastEnabled for the full note).
{-# NOINLINE palFuseEnabled #-}
palFuseEnabled :: Bool
palFuseEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALFUSE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }  -- default-OFF (2026-07-07 tail verdict)

-- | palFuse drift oracle (OPENGIRL_PALFUSE_ORACLE, default OFF/opt-in). When ON,
-- the build site re-derives the three sets via the legacy comprehensions and
-- asserts set-equality every frame ([PALFUSE-ORACLE] drift MUST stay 0).
{-# NOINLINE palFuseOracleEnabled #-}
palFuseOracleEnabled :: Bool
palFuseOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALFUSE_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }    -- opt-in harness

-- | PALPREP-FUSE — palette pre-pass SINGLE-PASS fusion (2026-07-11). Default-ON
-- opt-out: @OPENGIRL_PALPREP_FUSE=0@ restores the exact separate passes byte-
-- identically. When ON, ONE @foldl'@ over 'visible' produces ALL of the palette
-- pre-pass's per-visible products at once: the avatar parent index
-- (@visibleAvParents@, still curGen-cached), @visibleAvatarUUIDs@,
-- @visibleAttachParents@, @animThrottleD2Map@, AND the avatar-budget @(d2,center)@
-- input list — collapsing the THREE separate O(visible) traversals (the parent
-- fold, the WI1 fold, and the cheapSet comprehension) into one. The squared
-- camera distance @d2@ is computed ONCE and shared by the throttle map and the
-- budget input (it was BYTE-IDENTICAL but computed twice). The fused outputs are
-- FORCED at the pre-pass so the single traversal is billed to @palPrepMs@, not
-- @palSkinAMs@. ⛔ cheapSet membership is byte-identical (feeds avCheap → the
-- FIF-convergence denial) and the visibleAvParents curGen cache invalidation/
-- backfill order is preserved EXACTLY — see the fold site in app/OpenGirl.hs.
{-# NOINLINE palPrepFuseEnabled #-}
palPrepFuseEnabled :: Bool
palPrepFuseEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALPREP_FUSE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | PALPREP-FUSE drift oracle (@OPENGIRL_PALPREP_FUSE_ORACLE=1@, opt-in
-- diagnostic, mod-240 cadence when armed). Re-derives @visibleAvParents@, the
-- cheapSet input list, and the three WI1 products via the LEGACY comprehensions
-- and asserts equality against the LIVE fused values
-- (@[PALPREP-FUSE-ORACLE]@ driftN MUST be 0). Drift prints go to BOTH stdout and
-- stderr (the pmtn3 lesson).
{-# NOINLINE palPrepFuseOracleEnabled #-}
palPrepFuseOracleEnabled :: Bool
palPrepFuseOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALPREP_FUSE_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | PALPREP-FUSE oracle NEGATIVE CONTROL (@OPENGIRL_PALPREP_FUSE_NEGCTL=1@,
-- opt-in). Perturbs ONE folded avatar's @d2@ by @+1.0@ in the ORACLE's LEGACY
-- recompute ONLY (never the live path), so the oracle MUST then report driftN>0
-- — proving the equality assertion is LIVE (a non-zero driftN here = the compare
-- is wired to the real fused values, not a tautology). Inert unless the oracle is
-- also armed.
{-# NOINLINE palPrepFuseNegCtlEnabled #-}
palPrepFuseNegCtlEnabled :: Bool
palPrepFuseNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALPREP_FUSE_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | WORKER-WIDENING Increment 1 — move the palPrep Grade-A fold onto the SDB
-- resolve worker (2026-07-11). Default-ON opt-out: @OPENGIRL_PALPREP_WORKER=0@
-- restores the exact existing render-side fused fold (which ALSO remains live as
-- the per-frame fallback whenever there is no fresh worker product: mBundle=Nothing
-- / rbPalPre=Nothing / bundleAge>1). When ON and a fresh (bundleAge<=1) bundle
-- carries a 'PalPre', the render thread consumes the worker's parent-pairs / avatar
-- sets / avatar rows, merges the sticky-held residue (byte-identical by foldl'
-- associativity), then runs the O(avatars) d2/budget pass against the CURRENT-frame
-- camera and the gen-gated parent-cache backfill. The always-on [PALPREP-W] oracle
-- (mod-240, bundleAge==1 only) asserts byte-equality vs the legacy render-side fold.
--
-- ✅ DEFAULT-ON (re-land 2026-07-11 night, leg rearm1 @75av). The hold history is
-- the arc's best story: Inc-0's instrumentation caught the worker ALREADY SATURATED
-- (~140-165ms, bundleAge 2-3 — the "8-15ms worker" was folklore), so Inc-1 was held
-- until the Phase-2 diet (structGen re-key + incremental force + bucket sort) took
-- the worker to ~93ms. RE-LAND GATE PASSED: with the fold armed the worker carries
-- palPre=8-9ms at totalMs 68-85 age med=1 p90=2, the RENDER side drops to
-- palPrepMs med=1.0 (bar was <=2.0), [PALPREP-W] driftN=0 at cmp=61/window,
-- [BREATHE-FIF] violations=0. The fold genuinely runs on the second core.
-- =0 opts out (render-side fused fold, byte-identical fallback which also serves
-- age>1 / Nothing-bundle frames). The flag gates BOTH sides (wiPalPrepOn).
{-# NOINLINE palPrepWorkerEnabled #-}
palPrepWorkerEnabled :: Bool
palPrepWorkerEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALPREP_WORKER"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | WORKER-WIDENING Inc-1 NEGATIVE CONTROL (@OPENGIRL_PALPREP_WORKER_NEGCTL=1@,
-- gate-leg-only, default-off). Threaded to the worker (wiPalPrepNegCtl), which then
-- omits ONE avatar row from ppAvRowsRev → the render-side [PALPREP-W] oracle MUST
-- report drift≥1. Proves the comparator is LIVE end-to-end through the worker
-- handoff (the 2026-07-10 lesson: NEGCTL cmp=0 = liveness unproven).
{-# NOINLINE palPrepWorkerNegCtlEnabled #-}
palPrepWorkerNegCtlEnabled :: Bool
palPrepWorkerNegCtlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALPREP_WORKER_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | [OVR-FALL] interim (lane-HP 11-08): a glTF override face keeps its ready render
-- material's xform + alpha and swaps only the base texture. Twin of draw_builder.cpp
-- ovrFallthroughEnabled; default-ON opt-out @OPENGIRL_OVR_FALLTHROUGH=0@ = texture only.
{-# NOINLINE ovrFallthroughEnabled #-}
ovrFallthroughEnabled :: Bool
ovrFallthroughEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_OVR_FALLTHROUGH"
  pure $! case v of { Just "0" -> False; _ -> True }

-- | RIP-OUT #3 (2026-08-05) — BUNDLE-COUPLED palPrep gate. Default-ON opt-out:
-- @OPENGIRL_PALPREP_AGEFREE=0@ restores Inc-1's original @bundleAge <= 1@
-- staleness condition VERBATIM.
--
-- WHY THE AGE GATE WAS THE WRONG PREDICATE. Inc-1 gated worker-product
-- consumption on @bundleAge <= 1@ as a freshness proxy. But on ANY frame where a
-- bundle drove the frame, the render thread's @visible@ is derived FROM THAT SAME
-- BUNDLE (@OpenGirl.hs:8318@: @case mBundle of Just rb -> applyCullHystSticky rb@)
-- and @objectsRaw@ is rebound to the bundle's NF snapshot (the DBUF lag-1
-- rebind). The worker's 'PalPre' was folded over that bundle's own pre-sticky
-- @visible@ with that same @objRaw@ (@SceneDoubleBuffer.hs:3207@), and the render
-- side merges the sticky-held residue (@cullHystHeldRows@, threaded out of the
-- same @applyCullHystSticky@) by foldl' associativity. So product-vs-@visible@
-- consistency is STRUCTURAL — guaranteed by @mBundle = Just@, not by age. A stale
-- bundle yields a stale @visible@ AND a matching stale 'PalPre'; age never enters
-- the identity argument. The two things age COULD skew are both handled
-- independently and per-frame: the camera (d2/budget recomputed render-side
-- against the CURRENT camera, STEP 2) and the scene generation (the parent-cache
-- backfill is gen-gated on @ppGen == parentCacheGen@, the FM-A2 drop, STEP 3).
--
-- WHY IT MATTERED. Inc-1's re-land gate measured @age med=1 p90=2@; the pipeline
-- has since shifted and the RTSATTR 08-05 leg (@_legs_rtsattrib\\s2_perf.csv@,
-- 7152 settled rows @~68.4av) reads @age=1@ on only 18.8% of frames and @age=2@
-- on 81.2%. Split by age: @palPrepMs@ = 0.645 on age-1 (worker path) vs 3.794 on
-- age-2 (fallback re-fold). The optimisation had gone DARK on 81% of frames at
-- exactly the crowd venues it was built for — while the worker kept building and
-- forcing the product anyway (@palPreJob@ runs on the consumer pool in parallel
-- with the ~18ms ready stage, @[DBUF-BUILD] palPre=0.00@ = fully overlapped, i.e.
-- ALREADY PAID). The render thread then threw it away and re-folded O(visible).
-- This flag stops the discard. No new computation is introduced anywhere: worker
-- cost unchanged, engine untouched, zero FFI change.
--
-- The always-on [PALPREP-W] byte-equality oracle widens with this flag (it was
-- itself pinned to @bundleAge == 1@ and therefore never exercised age-2
-- consumption); with AGEFREE on it fires on every consumed frame regardless of
-- age, so driftN=0 across a leg IS the proof for the ages now consumed.
{-# NOINLINE palPrepAgeFreeEnabled #-}
palPrepAgeFreeEnabled :: Bool
palPrepAgeFreeEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PALPREP_AGEFREE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | Shared parent-index lookup (SPEC#2). idxOn=False falls back to the direct
-- per-site 'findAvatarParent' walk (opt-out, byte-identical legacy). A
-- 'Just Nothing' entry in the index is AUTHORITATIVE ("no avatar parent"); a key
-- MISS (rare coverage gap when dlfVisible ⊋ the build's 'visible') walks.
{-# INLINE lookupParent #-}
lookupParent :: Bool -> Map Word32 (Maybe SceneObject)
             -> Map Word32 SceneObject -> SceneObject -> Maybe SceneObject
lookupParent idxOn idx objMap so
  | idxOn     = case Map.lookup (soLocalID so) idx of
                  Just mpav -> mpav
                  Nothing   -> findAvatarParent objMap so
  | otherwise = findAvatarParent objMap so

-- | Avatar-readiness recompute cadence (perf-arc 2026-07-03, OPENGIRL_READY_N,
-- default 8, =1 restores every-frame legacy). 'computeReadyAvatars' is a full
-- O(visible) scan (findAvatarParent walk + peekMesh STM + mbGetIsRigged FFI +
-- memoized texture FFI per part) measured ~40ms/frame at TestVenue dd=64 — the
-- single largest [DRAWPROF] bucket. Readiness is a VISUAL-cohesion gate
-- (residency/device-lost safety lives in the engine self-build gates), and the
-- grace/stick hysteresis already smooths multi-frame edges, so the map is
-- recomputed on a cadence and carried (dlbReadyMapRef) between. Off-cadence
-- frames still recompute whenever an in-frustum upload completed last frame
-- (dlfPrevVisibleUploads>0) so a just-finished avatar reveals promptly during
-- load; a settled scene pays the scan only 1-in-N frames.
{-# NOINLINE readyRecomputeN #-}
readyRecomputeN :: Int
readyRecomputeN = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_N"
  pure $! case v >>= readMaybe of
    Just n | n >= 1 -> n
    -- 8 → 16 (2026-07-11 drawLoop recon): the READY_INCR fix removed the per-part
    -- FFI/STM but KEPT the O(visible) part→root cheap fold every due frame — at
    -- ~14ms×(1/8) it was the bulk of the dlbLoop 2.3ms settled mean. Halving the
    -- cadence trades reveal latency ≤8f → ≤16f (~0.27s @60fps, imperceptible
    -- against the ≥1s asset-load pipeline it gates); [DLB-READY] driftN stays the
    -- oracle. OPENGIRL_READY_N=8 restores.
    _               -> 16

-- | drawLoop lever #4 — readiness cheap-fold CHANGE-GATE (2026-07-11,
-- OPENGIRL_READY_SIG_GATE, default ON — opt-out; =0\/false restores the
-- every-due-frame fold BYTE-IDENTICALLY). The READY_INCR fix removed the per-part
-- FFI\/STM for clean still-ready roots but KEPT the O(visible) part→root cheap fold
-- (Phase-A grouping + Phase-B reuse bookkeeping + grace pass) on EVERY due frame,
-- even when NO fold input changed — the bulk of the settled dlbLoop readyMs. This
-- gate computes a cheap Word64 signature ('computeReadyInputSig') over the fold's
-- inputs and, when it matches the previous run AND that run saw NO held roots (the
-- up-flip carve-out — held roots ALWAYS recompute), DEGRADES the due frame into a
-- not-due-equivalent: it reuses the persisted 'dlbReadyMapRef' exactly as the
-- caller's existing 'not due' cadence path already does (no grace\/stick advance
-- either → identical semantics). fullMode frames (the ~128f safety rescan + the
-- [DLB-READY] driftN oracle) are NEVER skipped, so driftN stays live + unchanged.
-- CORRECTNESS rests on the SAME premise as driftN=0: every output-changing event
-- (part-set membership, mesh\/baked-tex signature, and the per-LID readiness-dirty
-- union — which carries eviction via the same-frame evictDelta) enters the sig; the
-- residual ready→unready direction is device-lost-SAFE regardless (engine buffer
-- guards). Oracle: the mod-'readySigOracleN' forced [READY-SIG] compare (mism==0).
--
-- ⛔ HELD DEFAULT-OFF (rsig leg, 2026-07-11 ~18:15Z): its OWN falsifier fired —
-- [READY-SIG] skipRate=0% across the whole leg at the ~33av parked venue (skip=0,
-- fire=7-8/window). The signature churns EVERY due frame, so the gate is pure
-- overhead (one O(visible) sig fold per due frame buying nothing). Prime suspect =
-- the per-LID readiness-dirty union term (continuous texture/LRU churn keeps SOME
-- visible LID dirty every due window). RE-LAND BAR: instrument WHICH sig term flips
-- (a per-term change counter on the mod-240 forced frame), scope/hysterese that
-- term, re-leg, require skipRate>50% at settle. =1 re-arms for that diagnosis.
{-# NOINLINE readySigGateEnabled #-}
readySigGateEnabled :: Bool
readySigGateEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_SIG_GATE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | drawLoop lever #4 NEGATIVE CONTROL (OPENGIRL_READY_SIG_NEGCTL=1, default OFF —
-- throwaway diagnostic scaffolding). When ON, the gate SKIPS unconditionally (it
-- ignores the sig + held-root carve-out, and PINS the sig-state — never refreshing
-- 'dlbReadySigRef' between forced frames), so at a churning venue the frozen reused
-- map diverges from reality; the mod-'readySigOracleN' forced compare then RUNS the
-- real fold and reports [READY-SIG] mism>0 = the oracle's liveness is PROVEN (it can
-- catch an unsafe skip). MUST be OFF in production, where mism is 0 by construction.
-- Requires OPENGIRL_READY_SIG_GATE on (the default).
{-# NOINLINE readySigNegctl #-}
readySigNegctl :: Bool
readySigNegctl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_SIG_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | drawLoop lever #4 forced-oracle cadence: every Nth frame, EVEN when the gate
-- would skip, run the fold and assert it equals the map the skip would have reused
-- ([READY-SIG] cmp\/mism accumulate; mism MUST be 0). Independent of the driftN
-- safety-net cadence so the skip-vs-run lane is exercised at a bounded 1-in-N cost.
readySigOracleN :: Int
readySigOracleN = 240

-- | drawLoop lever #4 RE-LAND (2026-07-12, OPENGIRL_READY_SIG_V2 — PRE-MERGE posture:
-- opt-IN (=1 arms; unset/off = the pre-feature every-due-frame fold BYTE-IDENTICALLY).
-- The gate leg arms this explicitly; the eventual merge commit flips the default to ON
-- per the ship-default-on rule — the flip belongs to the merge, not this branch.
--
-- The 2026-07-11 gate ('readySigGateEnabled') was HELD by its OWN falsifier: skipRate
-- was 0% because the sig churned every due frame. The re-land bar (per-term flip
-- instrument, OPENGIRL_READY_SIG_TERMS) NAMED the churner = the per-LID readiness-dirty
-- lane (pDirty/rDirty) folded into 'computeReadyInputSig'. Continuous texture/LRU/eviction
-- churn keeps SOME visible LID in 'dlfReadyDirtyLids' every due window, so the dirty
-- lane flips the sig every frame — even though the READINESS OUTPUT (the readyMap) did
-- NOT change, because a dirty root that does not FLIP its ready verdict produces the same
-- entry.
--
-- SCOPED FIX: V2 DROPS the dirty-bit lane from the sig. The dirty bits drove WHICH roots
-- recompute inside the fold, but both output-changing flip directions are ALREADY covered
-- without them:
--   * held→ready UP-flip: the held root sets 'dlbReadyHeldRef' True → 'prevHadHeld' forces
--     the NEXT due frame to RUN the fold (the up-flip carve-out — a skip is refused whenever
--     any visible root was raw-not-ready last compute). So a newly-resident mesh/tex that
--     flips a HELD root to ready is never skipped.
--   * ready→held DOWN-flip: the device-lost-SAFE direction the incremental path already
--     tolerates as stale-TRUE (engine buffer guards make an over-shown avatar safe), bounded
--     by the ~128-frame full-rescan net ('fullByMode') this gate NEVER skips.
-- Everything else that changes the readyMap (part enter/leave, re-parent, mesh swap, re-bake)
-- is STILL in the sig via part/root LID + mesh hash + texSig. So with the dirty lane dropped,
-- the sig only churns on genuine membership/asset changes → settles → skipRate climbs HIGH,
-- while the two verdict-flip directions stay covered by the carve-out + safety net.
--
-- The forced-oracle ([READY-SIG] cmp/mism, mod-'readySigOracleN') + NEGCTL prove the skip is
-- safe (mism MUST be 0 in production; NEGCTL pins the state → churn fires mism>0 = liveness).
-- Default-ON opt-out (=0 disables; flipped at the 2026-07-13 merge per ship-default-on).
-- Gate leg 2026-07-13: mism=0 real arm; NEGCTL fired the designed MISM line. Value note:
-- skipRate=0% at a heavy-churn venue-state — the [READY-SIG-TERMS] diag shows the STRUCT
-- term flipping 76-93% of frames there (the v1 dirty-lane churner IS dead: v2 term 11-17%).
-- Wins land at calm/settled states (struct ~30% → skips ~60-70%); byte-identical whenever
-- it doesn't skip. Follow-up lever: struct-SCOPED sig (per-root sub-sig) to unlock skips
-- under global structGen churn.
{-# NOINLINE readySigV2Enabled #-}
readySigV2Enabled :: Bool
readySigV2Enabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_SIG_V2"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | ★ DLBTAIL RUNG A — CHEAP-CONJUNCTS-FIRST (OPENGIRL_READY_SIG_ORDER, default ON —
-- opt-out; =0 restores the pre-rung evaluation order for the NEGCTL arm).
--
-- THE DEFECT. The gate's decision was written
--
--   wantSkip = newSig == prevSig && not prevHadHeld && not (Map.null prevReady) && not fullByMode
--
-- and Haskell's '&&' is left-to-right and short-circuiting. The FIRST operand is an
-- O(visible) fold — 'computeReadyInputSig' over 13,178 entries, MEASURED at 20.0 ms per
-- due tick and 15.1 % of the whole 'dlbLoopMs' row
-- (_DLBSPLIT_RESULT_2026-08-17.md §1, §5.2). The other three operands are O(1) reads.
-- So the viewer paid a 20 ms walk to produce an operand of a conjunction that three free
-- tests could already have decided — and 'prevHadHeld' is
-- @any (not . ready)@ over EVERY visible root (:5761), which at a 95-avatar club is True
-- whenever a single avatar anywhere is still streaming.
--
-- ⛔ THIS IS NOT "the gate is dead". The 'skip=0, fire=240' falsifier is real, but it is
-- evidence about the DECISION, not about the SIGNATURE: a gate whose cheap veto fires
-- first can never reach its expensive test, and would report exactly the same counters.
-- Deleting the signature (the obvious reading of that falsifier) would have removed a
-- mechanism that still earns at calm venues — the in-source note at 'readySigV2Enabled'
-- records skips of 60-70 % at settle — in exchange for a saving this reordering gets for
-- nothing.
--
-- WHAT CHANGES. The three O(1) conjuncts are evaluated first; the signature is computed
-- ONLY if all three pass. '&&' over total 'Bool's is commutative, all four operands are
-- total (pure, no bottoms, no exceptions), so 'wantSkip' has the same VALUE on every
-- frame — only the demand changes. See 'dlbReadySigRef' for the one deliberate
-- (strictly-more-conservative) semantic consequence: a fire that never computed a sig
-- invalidates the comparison basis rather than desyncing it.
{-# NOINLINE readySigOrderEnabled #-}
readySigOrderEnabled :: Bool
readySigOrderEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_SIG_ORDER"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- ---------------------------------------------------------------------------
-- ★ DLBUNION RUNG B — a one-constructor laziness barrier for the readiness-dirty union.
-- ---------------------------------------------------------------------------

-- | A box whose field is deliberately NOT strict. Forcing @Lazily x@ to WHNF yields the
-- constructor and leaves @x@ untouched, so a STRICT record field of this type is forced
-- by the record's own pattern match without forcing the value inside it.
--
-- WHY THIS EXISTS. 'dlfReadyDirtyLids' is a strict field holding a 7-way
-- @IntSet.unions@. 'DrawLoopFrameInputs' has 43+ strict fields, so the WHNF match at the
-- call boundary forced that union on EVERY frame — measured **2.0657 ms/frame, 20.9 % of
-- the whole 'dlbLoopMs' row**, and **2.9375 ms on draw-cache-HIT frames against
-- 0.0022 ms on cache-MISS frames**, a 1,335x inversion
-- (_DLBSPLIT_RESULT_2026-08-17.md §8). The union's ONLY consumers are
-- 'computeReadyAvatars' and 'computeReadyInputSig', and both run on due frames only
-- (1-in-16). **Fifteen frames in sixteen built a set nothing read.**
--
-- ⛔ WHY NOT "make it strict at construction" OR "maintain it incrementally" — the two
-- options that look right and are not. It is the SAME seven sets on a HIT frame and on a
-- MISS frame. If @IntSet.unions@ itself were the cost, the MISS frame would pay it too;
-- it pays 1,335x less, because upstream draw-list work has already forced the sources
-- there. So the mass is FORCING SEVEN LAZILY-BUILT SOURCES, not merging them — and both
-- of those options still build all seven every frame, while the incremental one also adds
-- a write side to seven producers, which is exactly the shape that lost in
-- 'OPENGIRL_EVICT_INCR' (2026-07-15: a 3.45 ms write side bought a 1.35 ms read side).
-- The correct mechanism for "the consumer runs 1 frame in 16" is *build what is read*.
--
-- NOT a re-hiding of the cost: the work moves from the 'dlInpDirty' leaf into
-- 'dlRdyFold', which is inside the SAME parent, so 'dlbLoopMs' still tiles end to end and
-- the move is visible in the leaf table rather than asserted. A leaf that falls without
-- its sibling rising by the same amount is the proof that work was DELETED and not
-- RELOCATED — the distinction `_MAIN_REBASE_2026-08-17.md` §8.9's conversion law requires
-- every rung to declare.
--
-- PIN TAXONOMY: no pin changes. Both the old force site (the record match in the draw
-- loop) and the new one ('computeReadyAvatars') are on @hs-render@; this moves a force
-- between two points on the SAME thread and creates no new sole-forcer domain.
data Lazily a = Lazily a

{-# INLINE unLazily #-}
unLazily :: Lazily a -> a
unLazily (Lazily a) = a

-- | ★ RUNG B opt-out (OPENGIRL_DLB_DIRTYLAZY, default ON; =0 restores the pre-rung
-- 'evaluate' at the call boundary, so 'dlInpDirty' reads its baseline mass again and the
-- NEGCTL arm is witnessed rather than argued).
{-# NOINLINE dirtyLidsLazyEnabled #-}
dirtyLidsLazyEnabled :: Bool
dirtyLidsLazyEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_DLB_DIRTYLAZY"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }  -- default-ON opt-out

-- | Incremental-readiness opt-out (perf-arc 2026-07-04, OPENGIRL_READY_INCR,
-- default ON; =0\/false restores the byte-identical full-scan path). When True,
-- 'computeReadyAvatars' recomputes the expensive per-part FFI\/STM only for
-- avatar roots whose readiness INPUTS changed, reusing the cached raw verdict of
-- clean, still-ready roots (see the contract block above 'computeReadyAvatars').
{-# NOINLINE readyIncrEnabled #-}
readyIncrEnabled :: Bool
readyIncrEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_INCR"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | Upload-narrow readiness opt-out (perf-arc 2026-07-05,
-- OPENGIRL_READY_UPLOAD_NARROW, default ON; =0\/false restores the legacy
-- full-rescan-on-upload). The 'fullMode' upload trigger re-scanned EVERY ready
-- root through the expensive per-part FFI\/STM on the frame after any
-- in-frustum upload — measured 130.8ms vs 14.0ms dlbLoop on ~24% of frames at
-- a streaming 80av venue. The upload-REVEAL path never needed it: a held (not
-- ready) root is never a cache hit ('rrcReady' gate in the reuse arm), so it
-- recomputes on every due frame anyway — and upload frames are already due.
-- Ready roots can only flip DOWN (eviction), carried per-LID by the evictDelta
-- dirty set the same frame + the ~128-frame safety rescan (stale-TRUE is the
-- device-lost-SAFE direction; engine residency guards own buffer safety).
-- Oracle: [DLB-READY] driftN must stay 0.
{-# NOINLINE readyUploadNarrowEnabled #-}
readyUploadNarrowEnabled :: Bool
readyUploadNarrowEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_UPLOAD_NARROW"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | Caller upload-trigger cadence (perf-arc 2026-07-06, OPENGIRL_READY_UPLOAD_CADENCE).
-- Default 1 = current every-upload-frame behavior (byte-identical). The
-- readyUploadNarrowEnabled shipment narrowed the INNER fullMode upload trigger
-- (:3401) but the OUTER caller due-gate (:1579) still forces a computeReadyAvatars
-- CALL on EVERY cold-load frame (every frame has in-frustum uploads), bypassing the
-- readyRecomputeN cadence and paying Phase-A grouping + the F1 held-root re-poll
-- every frame (~16.8ms/frame post-TP storm). This throttles that trigger:
--   K = 1  : fire on every upload frame            (pre-flip; base cadence unaffected)
--   K >= 2 : fire only when dlfFrameCount `mod` K == 0  (throttle to 1-in-K)
--   K = 0  : upload trigger OFF — base readyRecomputeN cadence only (true 1-in-N)
-- The base readyRecomputeN cadence ALWAYS still fires, so held roots keep
-- recomputing; this only removes the UPLOAD-forced extra calls. EYES-CLASS: a held
-- avatar that finishes on a throttled frame reveals up to min(N,K)-1 frames later
-- (see reveal-latency contract). driftN is caller-side unaffected → must stay 0.
-- DEFAULT FLIPPED 1→8 (2026-07-06 ~23:05Z, yeuph voice-gated): cold-load readyMs
-- −~50%, readyGroupMs −60-85% at K=0 measurement; K=8 = the eyes-queue value.
-- OPENGIRL_READY_UPLOAD_CADENCE=1 restores the pre-flip every-upload-frame behavior.
{-# NOINLINE readyUploadCadence #-}
readyUploadCadence :: Int
readyUploadCadence = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_UPLOAD_CADENCE"
  pure $! case v >>= readMaybe of
    Just n | n >= 0 -> n
    _               -> 8

-- | Scene-feed LEG-1 F1 held-root relaxation (OPENGIRL_READY_EVENT_F1, default
-- OFF — the design-mandated HOLD for leg 2). When ON, a HELD (not-ready) root
-- may cache-reuse its prior verdict iff NEITHER any part LID (rgDirty) NOR the
-- root LID itself (rootDirty = the baked-tex up-flip signal delivered by the
-- engine noteEmitSkipUnresolved record -> g_texSkipPending poll -> nrReadyLids
-- fan over the root's soTextureIDs) is in 'dlfReadyDirtyLids'. This collapses the
-- post-TP F1 held-root re-poll storm to O(roots-that-flipped). It is HELD DEFAULT-OFF
-- because flipping it gates on the leg-1 coverage oracle ([READYTEX-COVERAGE] 100%
-- over a full TestVenue cross-region TP session): a missed up-flip is the headline
-- INVISIBLE-AVATAR class, so the relaxation ships perf-inert until coverage is
-- proven green. When OFF, the readiness cache-hit gate keeps its original
-- 'rrcReady c' requirement -> byte-identical (held roots always recompute). The
-- ~128-frame full-rescan net + grace/stick pass stay the permanent backstop either
-- way. Leg 2 flips this default-ON in the same arc (ship-default-on) on green coverage.
--
-- STAYS DEFAULT-OFF until the NEXT gate: flipping F1 is justified ONLY when a
-- [READYTEX-COVERAGE] leg WITH the LEG-2 texture-event feed (OPENGIRL_READY_TEXPEND,
-- below — default ON) shows pct ~ 100 (hits+misses > 0) over a full TestVenue cross-region
-- TP. LEG-2's poll fans the tex-reveal signal this rule relaxes ON — so F1 can only be
-- safely relaxed once that feed is PROVEN to cover the tex-miss class (measured tex=97%
-- of misses at leg-1). Until then a missed up-flip is the headline INVISIBLE-AVATAR class.
{-# NOINLINE readyEventF1Enabled #-}
readyEventF1Enabled :: Bool
readyEventF1Enabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_EVENT_F1"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Scene-feed LEG-2 readiness residency-event feed (OPENGIRL_READY_TEXPEND, default
-- ON — opt-out; =0 disables the record + poll ENTIRELY, byte-identical). ONE
-- pending-feed feature, TWO held-root classes under the SAME flag:
--
--   * LEG-2 baked-TEXTURE class ([READYTEX-COVERAGE] measured tex=97% of misses):
--     the readiness pass records each HELD root's NOT-yet-uploaded baked UUID (the
--     'partTexturesReady' FAIL branch -> dlbTexPendingRef), and a cadence-aligned
--     residency poll ('pollTexPendReady') fans the root's LID into 'dlfReadyDirtyLids'
--     the frame its appearance texture goes resident.
--   * LEG-2B MESH-residency class (the newly-exposed tail after leg-2 de-noised the
--     tex misses: mesh=9/12 REAL live-reason misses = held roots whose part MESH went
--     GPU-resident with no event signal within K): the readiness pass records each HELD
--     root's NOT-yet-resident mesh UUID (the 'foldPartsReady' peekMesh==Nothing branch
--     -> dlbMeshPendingRef), and 'pollMeshPendReady' fans the root's LID into
--     'dlfReadyDirtyLids' the frame its mesh goes resident (probed via 'peekMesh', the
--     SAME residency mechanism the readiness verdict uses).
--
-- Both are the up-flip that reveals a held avatar, which otherwise has NO reliable
-- per-LID carrier (avatars are excluded from uploadAffectedLids/structuralDirtyLids;
-- nrReadyLids carries neither reliably for a HELD avatar root).
--
-- CORRECTNESS RISK ~ 0 (why this ships default-ON while F1 stays OFF): unlike the F1
-- relaxation, this ONLY ADDS dirty signals -- MORE recomputes become possible, never
-- fewer. A missed/duplicate event can at worst cause a spurious recompute (safe: the
-- readiness gate is a visual-cohesion gate; a stale-TRUE cannot device-lost), and can
-- NEVER leave an avatar stale-held (the failure the invisible-avatar class needs runs
-- the OTHER direction). The ~128-frame full-rescan net + grace/stick pass remain the
-- backstop regardless. Kept DEFAULT-ON per ship-core-features-default-on.
{-# NOINLINE readyTexPendEnabled #-}
readyTexPendEnabled :: Bool
readyTexPendEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_TEXPEND"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- ---------------------------------------------------------------------------
-- ★ READYCACHE RUNG — the held-root residency cache, and the poll cap that
--   blocks it.
-- ---------------------------------------------------------------------------

-- | ★ READYCACHE (OPENGIRL_READYCACHE, default ON — opt-out; =0 restores the
-- pre-rung "held roots always recompute" gate BYTE-IDENTICALLY, cap included).
--
-- THE SUBJECT. 'computeReadyAvatars' Phase B either reuses a cached root verdict or
-- calls 'foldPartsReady' — the money lane: 'peekMesh' (STM) + 'mbGetIsRigged' (FFI)
-- + 'sceneAvatarBakedTexIds' (FFI + allocaBytes) + memoized 'rendererLookupTexture',
-- per part. [DRAWPROF] on the dlbpair leg measured **readyCompute 113.13 ms
-- (97.7 % of the fold) against readyGroup 1.94 ms (1.7 %)**. The cache exists; the
-- venue turns its hit rate to zero, because the reuse gate requires @rrcReady c@ and
-- this project's own census reads (:6185, dirsplit 2026-08-03):
--
--   "At Blue Moon Bay ~97 % of avatar roots are PERMANENTLY raw-not-ready
--    (why{held=180} of 185 root-visits), so NO ROOT IS EVER A READINESS CACHE HIT."
--
-- ⛔ NO DIRTY-SET CAN DELETE THAT. A held root recomputes because it is HELD, not
-- because anything changed. The lever is to let a held root cache-hit too, and
-- invalidate it ONLY on the events that can flip its verdict.
--
-- WHY THE INVALIDATION SET IS COMPLETE. Every way a root's RAW verdict can flip UP
-- already has a carrier, and each carrier is the SAME mechanism the verdict tests
-- with (no UUID-domain mismatch):
--
--   1. a part's MESH goes GPU-resident — 'dlbMeshPendingRef' records EVERY blocking
--      part (the 'peekMesh == Nothing' branch of 'foldPartsReady'; 'goP' does not
--      short-circuit), and 'pollMeshPendReady' probes with 'peekMesh' itself, fanning
--      the root LID into 'dlfReadyDirtyLids' -> 'rootDirty'.
--   2. a rigged part's BAKED TEXTURE uploads — 'dlbTexPendingRef' records the
--      blocking UUID on the 'partTexturesReady' FAIL branch, and 'pollTexPendReady'
--      probes with 'rendererLookupTexture' itself. A part with two dead textures
--      records only the first; when it lands the fan forces the recompute that
--      records the second, so the chain is closed by induction, not by luck.
--   3. a blocking texture goes terminally FAILED (the dead-asset exemption satisfies
--      the AND) — the FAILFAN edge-fan, which runs UNCONDITIONALLY over the pending
--      map each cadence, even when the map is empty.
--   4. a RIGGED BODY appears where the root had only accessories (hasBody False->True),
--      and 5. part enter/leave, re-parent, mesh swap, re-bake — all are membership or
--      appearance changes, so they move 'finalSig' (mesh hash XOR root soTextureIDs
--      XOR part count) and 'cacheHit' fails on the SIGNATURE, before any dirty test.
--   6. the DOWN direction (eviction / LOD / structural churn) rides the six other
--      members of the readiness-dirty union, and is in any case the device-lost-SAFE
--      direction the incremental path has always tolerated.
--
-- ⛔ THE ONE HOLE — AND IT IS THE POLL CAP, WHICH IS WHY THIS SHIPS WITH THE UNCAP.
-- Both polls were capped at 32 UUIDs per cadence with a round-robin start. At a venue
-- with ~180 held roots the pending maps hold HUNDREDS of blocking UUIDs, so a landed
-- asset waited up to ceil(N/32) cadences to be seen. Today that is invisible — held
-- roots recompute every due tick anyway, so the poll is decoration. UNDER THIS CACHE
-- THE POLL BECOMES THE REVEAL PATH, and a capped reveal path is a late avatar. The
-- uncap is affordable precisely because the poll's per-UUID cost is ONE C++ hashmap
-- lookup, against the fold's per-part STM + two FFI + an allocaBytes marshal: the rung
-- replaces sum(held roots x parts x heavy) with sum(distinct blocking assets x one
-- lookup).
--
-- NOT AN INCREMENTAL WRITE-SIDE REBUILD. The reverse index this invalidates through
-- ALREADY EXISTS and is ALREADY maintained by the fold; the rung adds no producer-side
-- bookkeeping. That is deliberate — the write-side shape is exactly what lost in
-- 'OPENGIRL_EVICT_INCR' (2026-07-15: a 3.45 ms write side bought a 1.35 ms read side).
--
-- PIN TAXONOMY: no pin changes. The polls, the fold and the cache are all @hs-render@
-- ('PIN_RENDER'); no new sole-forcer domain, no off-render-thread lane.
--
-- SAFETY: the ~128-frame fullMode rescan (never reused, never skipped) and the
-- grace/stick pass remain the permanent backstops, 'revealMiss' measures the invisible-
-- avatar class directly on every one of those frames, and '[READYCACHE-AUDIT]' below
-- closes the window BETWEEN them.
{-# NOINLINE readyCacheEnabled #-}
readyCacheEnabled :: Bool
readyCacheEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READYCACHE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | ★ READYCACHE LIVENESS POISON (OPENGIRL_READYCACHE_NEGCTL=1, default OFF —
-- throwaway diagnostic scaffolding; requires 'readyCacheEnabled').
--
-- WHY THE OPT-OUT IS NOT THE NEGATIVE CONTROL THAT MATTERS. With the cache DISABLED
-- nothing reuses, so '[READYCACHE-AUDIT]' samples zero roots and reports zero
-- mismatches — trivially, and while proving nothing. A green reading from an
-- instrument that CANNOT go red is worth nothing.
--
-- WHAT THE POISON DOES. The cache stays armed but the invalidation feed is SUPPRESSED:
-- the dirty conjuncts ('rootDirty' via the pending fan, 'rgDirty' via part-LID overlap)
-- are ignored, so a held root's cached verdict FREEZES. At a venue where assets are
-- landing continuously the frozen verdicts diverge from truth and the audit MUST report
-- 'revealMiss > 0'. That is the liveness proof: the audit can catch an incomplete
-- invalidation set, so its zero on the shipping arm is evidence rather than decoration.
--
-- 'fullMode' is deliberately NOT suppressed. Disabling the ~128-frame safety rescan
-- would risk a genuinely invisible avatar in the poisoned leg, and the poison does not
-- need it: mismatches accumulate between rescans and the audit samples every due tick.
{-# NOINLINE readyCacheNegctl #-}
readyCacheNegctl :: Bool
readyCacheNegctl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READYCACHE_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | The poison is only meaningful with the cache armed; folding the conjunction here
-- keeps every use site a single constant test.
{-# NOINLINE readyCachePoison #-}
readyCachePoison :: Bool
readyCachePoison = readyCacheEnabled && readyCacheNegctl

-- | '[READYCACHE-AUDIT]' sample mask. A reused root is re-polled through the REAL
-- 'foldPartsReady' when @(rootLID `xor` frameCount) .&. mask == 0@ — a 1-in-64 sample
-- whose membership ROTATES with the frame counter, so every root is covered over
-- successive due ticks rather than the same slice forever.
--
-- 15 = 1/16, RAISED FROM 1/64 ON THE SMOKE LEG'S OWN READING. At 1/64 the bluemoon
-- smoke leg sampled 4 roots per 120-frame window and 0 in several windows — an oracle
-- that thin is a rounding error dressed as a gate, and this rung's whole licence to
-- serve HELD roots from cache is that the oracle is strong. 1/16 yields ~30 samples
-- per window (~900 over a leg) and still costs one sixteenth of the lane the rung
-- deleted, so the saving survives the oracle by an order of magnitude.
readyCacheAuditMask :: Int
readyCacheAuditMask = 15

-- | '[READYCACHE-AUDIT]' window accumulator: (sampled, revealMiss, staleShow, heldReuse).
--
--   * 'revealMiss' — cache said HELD, ground truth says READY. ⛔ THE INVISIBLE-AVATAR
--     CLASS. MUST be 0 on every shipping-default leg. This is the rung's gate.
--   * 'staleShow'  — cache said READY, ground truth says HELD. The device-lost-SAFE
--     direction (engine buffer guards); reported as a witness, never a gate.
--   * 'heldReuse'  — how many HELD roots the cache actually served. If this reads 0 the
--     mechanism did nothing and the audit's zero proves nothing: it is the attribution
--     falsifier, not merely the effect one.
--
-- 'driftN' already measures the same two directions, but ONLY on fullMode frames
-- (~1-in-8 due ticks, ~1-in-128 frames). The audit is what closes that blind window,
-- at a bounded 1/64 of the cost it replaced.
{-# NOINLINE g_readyCacheAuditRef #-}
g_readyCacheAuditRef :: IORef (Int, Int, Int, Int)
g_readyCacheAuditRef = unsafePerformIO (newIORef (0, 0, 0, 0))

-- | Per-frame cap on the LEG-2 residency polls (round-robin; shared by
-- 'pollTexPendReady' over dlbTexPendingRef AND 'pollMeshPendReady' over
-- dlbMeshPendingRef — one cap per mechanism).
--
-- ★ READYCACHE: the cap is LIFTED when the held-root cache is armed. Pre-rung the poll
-- was decoration (held roots recomputed every due tick regardless) so 32/cadence with a
-- rotated start was ample; under the cache the poll IS the reveal path and a capped
-- reveal path is a late avatar — see 'readyCacheEnabled' for the argument. 4096 is a
-- bound, not a budget: at ~180 held roots the maps hold hundreds of UUIDs and each probe
-- is a single C++ hashmap lookup. Cache off (or poisoned) restores 32 exactly, so the
-- opt-out arm is byte-identical.
texPendPollCap :: Int
texPendPollCap
  | readyCacheEnabled && not readyCacheNegctl = 4096
  | otherwise                                 = 32

-- ---------------------------------------------------------------------------
-- READYCLOSE follow-up #2 — the DEAD-ASSET readiness exemption.
-- ---------------------------------------------------------------------------

-- | Treat a TERMINALLY-DEAD baked texture as a SATISFIED readiness requirement
-- (OPENGIRL_READYCLOSE_DEADEXEMPT=0 opts out; default ON per ship-default-on).
--
-- WHY. 'texUploaded' exempted only 'isNull', so a rigged root holding a 404'd or
-- client-side-default texture could NEVER close its readiness AND — the demand is
-- unsatisfiable by construction and the avatar reveals only when the 600-frame
-- grace clock expires (the 10-14s pop-in). The rawfix A/B measured this directly:
-- with the rigged publisher live, 53 of the blocking UUIDs resolved to
-- engine-terminal-FAILED (census fail= went 0 -> 53) and mask[tex] still read
-- 38/38 held roots.
--
-- THIS IS NOT A NEW POLICY. The non-rigged hide gate (:3583, block comment
-- "the failed-exemption so a 403/broken texture never hides the object forever")
-- has exempted exactly this class since 2026-06-28, and the engine's own
-- skipUntextured applies the same three-way test (g_failedTex / IMG_WHITE /
-- IMG_DEFAULT_OBJECT, draw_builder.cpp:607 + :1651). The rigged readiness lane was
-- simply never brought into line. This aligns it.
--
-- WHAT CHANGES VISUALLY. An avatar holding dead textures reveals PROMPTLY with the
-- same faces the display policy already shows once grace expires — the end state is
-- byte-identical, only the latency changes (~10-14s -> ~2-4s). It cannot reveal an
-- avatar that grace would have kept hidden: grace expiry reveals unconditionally.
--
-- SOURCE OF TRUTH. The engine's own failed set, snapshotted ONCE per due frame via
-- 'rendererSnapshotFailedTextures'. NOT 'dlfFailedTex': that field is computed at
-- app/OpenGirl.hs:16378 under @hideUntextured && not drawCacheHit@, so it is EMPTY
-- on every draw-cache-HIT frame. Keying the exemption on it would make a root ready
-- on miss frames and held on hit frames — a readiness FLIP-FLOP of exactly the class
-- named on 2026-08-02. The engine set is the same underlying data ('dlfFailedTex' is
-- derived from this very call) but is frame-stable. Cost: one FFI per DUE frame
-- (~1 in 16), strictly CHEAPER than the existing per-cache-miss-frame call it mirrors.
{-# NOINLINE readyDeadExemptEnabled #-}
readyDeadExemptEnabled :: Bool
readyDeadExemptEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READYCLOSE_DEADEXEMPT"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- ---------------------------------------------------------------------------
-- FAILFAN (2026-08-04) — the dead-asset exemption's EVENT CARRIER.
-- ---------------------------------------------------------------------------

-- | Give the READYCLOSE #2 exemption a reveal EVENT (OPENGIRL_READYCLOSE_FAILFAN=0
-- opts out; default ON per ship-default-on).
--
-- WHY. The exemption creates a reveal path with NO CARRIER. A held root goes ready
-- because one of its blocking baked textures entered the engine terminal-FAILED set
-- — a transition that happens engine-side with nothing fanning a readiness-dirty LID
-- for it. The readyclose rev-2 bench measured the consequence exactly: [READY-COV]
-- scored 41-50% on the busiest fix windows with 100% of the misses in the @tex@
-- bucket (mesh=0 rig=0 partset=0 on every window of every leg). Not a correctness
-- defect at today's defaults (F1 is OFF, so held roots always recompute and pick the
-- flip up within one due frame; revealMiss=0 across 35 samples) — but READY-COV IS
-- the gate for the F1 flip, so an uncarried reveal path closes that lane.
--
-- TWO MECHANISMS, one flag; both operate on 'dlbTexPendingRef' — the map the
-- readiness fold already maintains as @(blocking baked UUID -> held root LIDs)@.
--
--   (A) THE EDGE FAN. Snapshot the engine failed set once per poll and fan the held
--       root LIDs of every UUID that ENTERED it since the previous poll. EDGE, not
--       level: the failed set is a fixed point at steady state, so re-fanning its
--       members every poll would mark ~35 roots dirty every cadence forever — the
--       rev-1 republish defect in a new costume (measured there as repubSkip 8740 ->
--       26 and a settle window that could never stretch). @Set.difference@ against
--       the previous snapshot makes each UUID fan exactly ONCE per entry, and a TP
--       (which clears the engine set, draw_builder.cpp:4295) correctly re-arms it.
--       Pending entries are NOT deleted: the [RAWROOT] census classifies that very
--       map, and draining it would silently zero the @fail=@ column that gate P3
--       reads.
--
--   (B) DEAD KEYS LEAVE THE RESIDENCY ROTATION. 'pollTexPendReady' probes at most
--       'texPendPollCap' (32) keys per cadence frame. The readyclose fix arm carried
--       102-135 pending UUIDs of which 104-125 were terminally FAILED, so the live,
--       genuinely-streaming minority was polled once per ~4 cadence frames (~64
--       frames) — far outside the K=16 coverage window. The census shows the residue
--       directly: @resid=25@ at f=2400 (stale pending entries the poll had not got
--       round to; the field's own doc says "expected ~0"). A terminally-dead UUID can
--       never become resident, so spending cap on it is pure starvation. Filtering
--       them out of the residency batch (they are carried by (A) instead) puts the
--       live set back under the cap. FALSIFIABLE PREDICTION: census @resid@ -> ~0 on
--       the fix arm while @fail@ stays high.
--
--   (C) ONE SNAPSHOT, SHARED. The poll publishes its snapshot to 'g_failSnapRef' and
--       'computeReadyAvatars' READS it instead of taking its own. This is not a
--       micro-optimisation (though it does halve the FFI): it makes the carrier
--       ORDER-EXACT. With two independent snapshots the fold could observe a failure
--       the poll had not yet fanned — same frame (the poll runs at OpenGirl.hs:13246,
--       the fold later in 'runDrawLoopBody') or on an upload-forced due frame that
--       carries no poll at all — and that flip would be a coverage MISS by
--       construction. Sharing makes "the fold can see it" imply "the poll already
--       fanned it". Cost: the fold's view of the failed set is at most one cadence
--       stale (<=15 frames, ~0.25s) against a 600-frame grace clock.
--
-- Off-flag: no snapshot, no fan, no batch filter, and the fold falls back to its own
-- per-due-frame FFI -> byte-identical to readyclose df339df0.
{-# NOINLINE readyFailFanEnabled #-}
readyFailFanEnabled :: Bool
readyFailFanEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READYCLOSE_FAILFAN"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | (frame of the snapshot, engine terminal-FAILED set at that frame). Written by
-- 'pollTexPendReady' on each cadence frame, read by 'computeReadyAvatars' (see (C)).
-- Frame -1 = never polled -> the fold takes its own FFI snapshot.
{-# NOINLINE g_failSnapRef #-}
g_failSnapRef :: IORef (Int, Set.Set LLUUID)
g_failSnapRef = unsafePerformIO (newIORef (-1, Set.empty))

-- | [FAILFAN] cumulative witness: (edges = UUIDs that entered the failed set,
-- fans = those that had held roots waiting on them, roots = root LIDs fanned).
-- If @fans@ reads 0 on a leg the carrier is inert and any READY-COV movement came
-- from somewhere else — the attribution falsifier, not merely the effect one.
{-# NOINLINE g_failFanRef #-}
g_failFanRef :: IORef (Int, Int, Int)
g_failFanRef = unsafePerformIO (newIORef (0, 0, 0))

-- ---------------------------------------------------------------------------
-- READYCLOSE follow-up #3 — the revealMiss POSITIVE CONTROL (NEGCTL poison).
-- ---------------------------------------------------------------------------

-- | Deliberately corrupt the incremental readiness reuse verdict so the drift
-- direction-split counters MUST fire (OPENGIRL_READYCLOSE_NEGCTL=2; default 0=OFF).
--
-- This is throwaway diagnostic scaffolding and is therefore the one legitimate
-- default-OFF class per CLAUDE.md. It exists because "revealMiss = 0" is worthless
-- unless revealMiss CAN be non-zero — the exact trap the rawfix leg fell into when
-- it pre-registered the counter against a binary that did not contain it.
--
-- MECHANISM (perturb the OUTPUT, not a tiebreak the data never ties on — the R2
-- lesson banked 2026-08-03): relax the reuse gate's @rrcReady@ conjunct so HELD
-- entries are reuse-eligible, then INVERT the reused verdict. On the next 'fullMode'
-- rescan the recorded reuse verdict necessarily disagrees with the truth, so:
--   * a root whose truth is READY  -> reuse said HELD  -> ⛔ rsRevealMiss fires
--   * a root whose truth is HELD   -> reuse said READY ->    rsStaleShow  fires
--
-- WHICH BUCKET FIRES DEPENDS ON THE POPULATION, and that is the point. At Blue Moon
-- Bay pre-fix ~97% of roots are permanently HELD, so a poison leg on the CONTROL arm
-- can only fire staleShow — which still proves the counter path is live, but cannot
-- witness revealMiss. revealMiss needs READY roots to invert, so its positive control
-- must run on a FIX arm. That asymmetry is itself a prediction: if the fix does not
-- create ready roots, the revealMiss control cannot fire either.
--
-- The poison corrupts real reuse verdicts, so a poison leg is a DIAGNOSTIC leg only
-- and its frame-time / visual output are not comparable to anything.
{-# NOINLINE readyCloseNegctl #-}
readyCloseNegctl :: Int
readyCloseNegctl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READYCLOSE_NEGCTL"
  pure $! case v of { Just "2" -> 2; _ -> 0 }

-- | Poison armed? False on every shipping leg (the flag is opt-in and diagnostic),
-- so every conjunct that mentions it folds to a constant and the reuse gate is
-- byte-identical to pre-READYCLOSE.
negctlPoison :: Bool
negctlPoison = readyCloseNegctl == 2

-- | Scene-feed LEG-1 readiness texture-event COVERAGE diagnostic
-- (OPENGIRL_READYTEX_DIAG, default OFF — opt-in). When ON, every held->ready raw
-- up-flip observed in the readiness pass is checked against whether any of the
-- root's part LIDs OR its own root LID (the baked-tex UUID signal) appeared in
-- 'dlfReadyDirtyLids' within the last 'readyTexCovK' frames; hits/misses/pct print
-- as [READYTEX-COVERAGE] every 600 frames. This is the leg-2 gate oracle (a MISS =
-- a reveal the relaxed F1 rule would leave invisibly held until the 128-frame net).
-- Zero added cost when OFF (the entire block is gated). Does NOT touch the driftN gate.
{-# NOINLINE readyTexDiagEnabled #-}
readyTexDiagEnabled :: Bool
readyTexDiagEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READYTEX_DIAG"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | Coverage-window size K for [READYTEX-COVERAGE] (OPENGIRL_READYTEX_K, default
-- 16 ~= 2x the mod-8 recompute cadence so a signal delivered on a non-due frame is
-- still credited when the next due frame observes the flip).
{-# NOINLINE readyTexCovK #-}
readyTexCovK :: Int
readyTexCovK = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READYTEX_K"
  pure $! case v >>= readMaybe of
    Just n | n >= 1 -> n
    _               -> 16

-- | Tombstone retention T for the [READY-COV] / [READYTEX-COVERAGE] reappear-classifier
-- (OPENGIRL_READY_TOMBSTONE_K, default 256). A reason entry pruned when its root leaves
-- the grouped set (frustum\/TP cull) is moved to a tombstone kept for T frames instead
-- of dropped, so a root that REAPPEARS ready within T frames is classified by its
-- pre-cull reason (mesh\/tex\/partset = 'tombMiss') or, if it was READY at prune time
-- (mask 0), recognised as a 'reentry' (NOT a coverage miss).
--
-- DEFAULT WIDENED 4*K=64 -> 256 (2026-07-09): the tombstone must span the POST-TP
-- reappear latency, not the mod-8 recompute cadence. A cross-region TP culls an avatar
-- and streams it back HUNDREDS of frames later; at T=64 its tombstone had already
-- expired by the time the reappear-ready flip fired, so the reappear fell through to
-- 'multi' (the documented post-TP multi=12 prune-reappear blind spot). 256 keeps the
-- pruned reason alive across that span so the reappear classifies by its real pre-cull
-- reason instead. Bounded by #roots x T (a few hundred entries at 256), DIAG-only.
-- Legacy env name OPENGIRL_READYTEX_TOMB still honoured as an alias (fallback when the
-- new name is unset). Read ONLY inside the 'readyTexDiagEnabled' block; driftN untouched.
{-# NOINLINE readyTexTombT #-}
readyTexTombT :: Int
readyTexTombT = unsafePerformIO $ do
  vNew <- lookupEnv "OPENGIRL_READY_TOMBSTONE_K"   -- primary (2026-07-09 name)
  vOld <- lookupEnv "OPENGIRL_READYTEX_TOMB"       -- legacy alias
  let pick s = case s >>= readMaybe of { Just n | n >= 1 -> Just n; _ -> Nothing }
  pure $! case pick vNew of { Just n -> n; Nothing -> maybe 256 id (pick vOld) }

-- | S3 worker-side Phase-A readiness grouping (OPENGIRL_READY_PIPE, default ON —
-- opt-out; =0\/false restores render-side grouping BYTE-IDENTICALLY). When ON and the
-- frame's SDB bundle carries pre-grouped roots ('dlfReadyGroupsPre' = Just), the
-- incremental readiness path SKIPS the local 'findAvatarParent' grouping fold and reads
-- the worker's groups; the frame-fresh 'rgDirty' bit is ALWAYS derived render-side (it is
-- frame-local, never worker-precomputed). A 'Nothing' bundle (frame 0, epoch clear, DBUF
-- off) falls back to the local fold — byte-identical. Hygiene increment (Phase-A is a
-- sub-0.5ms due-gated lane at the crowd-facing regime); moves a pure fold off critical
-- path onto the already-idle resolve worker. See _SCENEFEED_F_XOR_S3_VERDICT_2026-07-10.md §3.
{-# NOINLINE readyPipeEnabled #-}
readyPipeEnabled :: Bool
readyPipeEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_PIPE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | R9 body-aware readiness (default ON). An avatar root is not drawable body
-- geometry, and a loaded non-rigged attachment cannot prove that body geometry
-- exists. When enabled, every visible avatar root participates in readiness and
-- only a resident rigged mesh can establish body presence. The explicit OFF arm
-- restores the pre-fix grouping/promotion/grace behavior for the locked NEGCTL.
{-# NOINLINE avatarBodyRequired #-}
avatarBodyRequired :: Bool
avatarBodyRequired = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_AVATAR_BODY_REQUIRED"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | S3 shadow oracle (OPENGIRL_READY_PIPE_SHADOW=1, default OFF — throwaway diagnostic
-- scaffolding, DELETE after the leg). When ON, every due frame that carries worker
-- pre-groups ALSO computes a fresh local grouping over the same visible set and compares
-- key-sets / per-root sig / part-LID sets, accumulating into 'g_readyPipeShadowRef' and
-- printing [READY-PIPE-SHADOW] frames/rootMism/sigMism/partMism every 600 frames. All
-- mismatches must be 0 (byte-identical grouping). Costs the local fold only when ON.
{-# NOINLINE readyPipeShadowEnabled #-}
readyPipeShadowEnabled :: Bool
readyPipeShadowEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_PIPE_SHADOW"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | [READY-PIPE-CLOSURE] NEGCTL for the shadow oracle (item 88; OPENGIRL_READY_PIPE_SHADOW_NEGCTL=1,
-- default OFF, diagnostic only). Drops the smallest worker root before the comparison so
-- a working oracle must print rootMism > 0. Delete with the shadow oracle after the leg.
{-# NOINLINE readyPipeShadowNegctl #-}
readyPipeShadowNegctl :: Bool
readyPipeShadowNegctl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_PIPE_SHADOW_NEGCTL"
  pure $! v == Just "1"

-- | (frames, rootMism, sigMism, partMism) accumulator for the READY-PIPE-SHADOW oracle.
{-# NOINLINE g_readyPipeShadowRef #-}
g_readyPipeShadowRef :: IORef (Int, Int, Int, Int)
g_readyPipeShadowRef = unsafePerformIO (newIORef (0, 0, 0, 0))

-- | ★ BATCHHYD (OPENGIRL_BATCHHYD, default ON; =0 opts out for the same-binary A/B).
--
-- Readiness under SLIM hydrated a rigged part's baked texture-id list with ONE
-- 'sceneAvatarBakedTexIds' FFI per part: allocaBytes 2633 + a 1-element id array
-- + scene_get_objects_batch (scene shared_lock + one 2633-byte memcpy) + marshal,
-- for at most 16 ids. [READY-PRICE] (slice-1, TestVenue rapid-frustum) measured ~1,900
-- such calls per due firing, ~5.6 ms — the dominant readiness acquisition cost,
-- concentrated on arrival/reveal (spike) frames. The engine entry point was
-- ALREADY batch-capable; it was being called with a 1-element array.
--
-- This rung collects, once per due frame, every part lid the frame will recompute
-- (parts of the roots 'rootDecision' says are NOT reused; SLIM parts only, i.e.
-- soTextureIDs == []), issues the batch ('sceneAvatarBakedTexIdsBatch', chunked,
-- one lock-hold per chunk) and 'partTexturesReady' then looks its ids up in the
-- resulting IntMap. A lookup MISS — a lid not resident at batch time (removal
-- race), the 1/16 [READYCACHE-AUDIT] re-poll of REUSED roots, or the legacy
-- OPENGIRL_READY_INCR=0 fold — falls through to the ORIGINAL per-part call,
-- unchanged. The pre-pass deliberately does NOT repeat the fold's
-- peekMesh/mbGetIsRigged residency filter: parts whose mesh is not yet resident
-- are fetched too (one extra 2633-byte memcpy each under the shared lock, no
-- per-call overhead). The '[BATCHHYD]' line exposes that over-fetch as req − hits.
{-# NOINLINE batchHydEnabled #-}
batchHydEnabled :: Bool
batchHydEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_BATCHHYD"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | Records per engine call (OPENGIRL_BATCHHYD_CHUNK, default 256 -> a ~674 KB
-- out-buffer allocated once per due frame and reused across chunks). Bounds the
-- alloca and the per-lock memcpy the UDP writer waits behind; ~1,900 parts -> 8
-- calls instead of 1,900.
{-# NOINLINE batchHydChunk #-}
batchHydChunk :: Int
batchHydChunk = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_BATCHHYD_CHUNK"
  pure $! case v >>= readMaybe of { Just n | n >= 1 -> n; _ -> 256 }

-- | ★ BATCHHYD BYTE-IDENTITY ORACLE (OPENGIRL_BATCHHYD_ORACLE=1 to arm; default OFF).
--
-- For EVERY part served from the batch map, re-issue the ORIGINAL per-part
-- 'sceneAvatarBakedTexIds' and compare the two id lists with EPS=0 — same length,
-- same UUIDs, same order ('==' on [LLUUID]). The first 8 mismatches print the lid
-- and both lists in full; the window line '[BATCHHYD] ... oracle=N mism=M' prints
-- every 64 due firings and M MUST read 0 on the gate leg.
--
-- ⚠ The oracle RE-PAYS the per-part lane the rung deletes (alloca + FFI + 45
-- 'packCStringLen' per part), so it is a GATE-LEG instrument, not a feature.
-- READY-DEDUP (2026-09-06) flipped it to OPT-IN: as shipped by rung 1 it
-- defaulted ON, so every A/B leg had to set =0 and the shipped default was worse
-- than the measured base — the class 811f9d54 ("rung oracles default-OFF … would
-- erase the measured perf win at ship default") already corrected for
-- feedBuild/collect/palskin. The rung FEATURE ('batchHydEnabled') stays default-ON.
-- A nonzero M can only come from (a) a distribution/marshal bug — deterministic,
-- repeats every firing — or (b) a UDP appearance write landing between the batch
-- and the re-read (the per-part path already tolerated intra-frame staleness
-- across its 1,900 separate snapshots). The logged pair discriminates: (b) shows a
-- different but plausible list. With READY-DEDUP on, 'fresh' is read with the
-- DISTINCT per-part sibling so batched-vs-fresh is compared at the same
-- representation.
{-# NOINLINE batchHydOracleEnabled #-}
batchHydOracleEnabled :: Bool
batchHydOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_BATCHHYD_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | ★ READY-DEDUP rung (2026-09-06; OPENGIRL_READY_DEDUP, default ON; =0 off).
--
-- The readiness fold walked 45 texture ids per rigged part through
-- 'resolveBakedTexFromAvatar' + the 'texUploaded' memo, and the hydration packed
-- 45 pinned ByteStrings per part first — but the 45 are a DECODE ARTEFACT: the TE
-- wire decoder fills all 45 lanes with the field default and overwrites only the
-- exception faces, so a mesh part (≤ 8 faces) carries ≤ 8 distinct ids, typically
-- 1–4. With the flag on, every list the fold walks is the in-order FIRST-OCCURRENCE
-- distinct list — the batch pre-pass reads records with
-- 'peekAvatarTexIdsDistinctN', the per-part fallback with
-- 'sceneAvatarBakedTexIdsDistinctN', and the non-slim branch applies 'nub' to
-- 'soTextureIDs'. The walk itself ('walkTexIds') is unchanged: same visits in
-- the same order, stop at the first failure.
--
-- BYTE-IDENTITY (the design's §3.1 theorem): within one firing 'texUploaded' is a
-- pure function of the id (residency changes are render-thread-only and the memo
-- makes that explicit) and 'resolveB' depends only on (root, id). (1) The verdict
-- is "every id passes", a property of the id SET — unchanged by dedup. (2) The
-- first failing raw index k has k as its own first occurrence (an earlier copy
-- would have failed earlier), so u_k survives dedup and everything before it in
-- the distinct list is some passing u_j, j<k: the SAME id fails first, the SAME
-- (bakedU -> rootLID) 'dlbTexPendingRef' record is written, the SAME reveal frame
-- follows. (3) Both walks memo-insert exactly the distinct resolved ids of
-- {u_j : j ≤ k} — duplicates insert nothing — so the 'rendererLookupTexture' call
-- set, the engine's lookup counters / LRU stamps and the exempt counters are
-- identical. What changes: visit count, pinned-copy count, allocation, time.
--
-- PIN: FREE on hs-render — a change of representation at the read, no worker, no
-- forkIO, no lock, no engine change; the PIN_SEQ(ready-commit) chain is unchanged
-- by (2). Rung 2 (worker relocation) stays PARKED; this makes the fold cheap
-- where it is.
{-# NOINLINE readyDedupEnabled #-}
readyDedupEnabled :: Bool
readyDedupEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_DEDUP"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | READY-DEDUP BYTE-IDENTITY ORACLE (OPENGIRL_READY_DEDUP_ORACLE=1 to arm;
-- default OFF — gate legs only; it re-pays the full 45-id walk per part).
--
-- For every part walked with the distinct list, fetch the RAW list (slim →
-- the undeduped per-part 'sceneAvatarBakedTexIds'; non-slim → 'soTextureIDs'),
-- run the SAME walk over it, and compare with EPS=0: verdict, first-failing raw
-- id, and @nub raw == walkedList@. Any inequality is a mismatch; the window line
-- '[READY-DEDUP] … oracle=N mism=M' MUST read M=0 on the gate leg. The first 8
-- mismatches print lid, root, both lists, both first-fails and a REPEAT flag
-- (the same lid mismatched on the previous firing ⇒ deterministic ⇒ a
-- dedup/marshal bug, not a race). The re-walk is memo-hits by theorem (3) and its
-- pend insert is idempotent ('Map.insertWith IntSet.union' on the same key), so
-- the oracle cannot perturb the verdict it checks. Also counts the emitted
-- null / baked-sentinel ids for the census (cost lives on the oracle leg only).
{-# NOINLINE readyDedupOracleEnabled #-}
readyDedupOracleEnabled :: Bool
readyDedupOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_DEDUP_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | READY-DEDUP NEGATIVE CONTROL (OPENGIRL_READY_DEDUP_NEGCTL=1, gate-leg-only,
-- default OFF; the 'palPrepWorkerNegCtlEnabled' idiom). For parts with
-- @soLocalID .&. 63 == 0@ the FIRST id of the walked list is replaced by a fixed
-- garbage uuid, so the dedup walk fails there while the oracle's raw walk does
-- not: mism ≥ 1 per ~64 parts MUST appear, proving the comparator is live (a
-- mism=0 with negctl on = the oracle is a tautology). Perturbs the verdict of the
-- garbled parts — never ship on.
{-# NOINLINE readyDedupNegctlEnabled #-}
readyDedupNegctlEnabled :: Bool
readyDedupNegctlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_DEDUP_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | The NEGCTL's substitute id: fixed, non-null, not a baked sentinel (first
-- byte 0xDE is none of the 11 sentinel first bytes), not a client-side default.
readyDedupGarbageUUID :: LLUUID
readyDedupGarbageUUID = LLUUID (BS.pack
  [0xDE,0xAD,0xBE,0xEF, 0x0B,0xAD, 0x4B,0xAD, 0x8B,0xAD, 0x0B,0xAD,0xC0,0xFF,0xEE,0x00])

-- | '[READY-DEDUP]' window accumulator — the rung's CENSUS (answers "how many
-- ids does the walk see per part" directly on the perf arm) plus the oracle
-- tallies. Bang fields: no thunk chain across the ~2,000 per-firing increments.
data ReadyDedupStats = ReadyDedupStats
  { rdFirings   :: !Int   -- ^ due frames on which the incremental fold ran
  , rdParts     :: !Int   -- ^ rigged, mesh-resident parts walked
  , rdSlots     :: !Int   -- ^ raw texIdCount slots those parts' lists were read from
  , rdDistinct  :: !Int   -- ^ ids emitted after dedup = ids the walk could visit
  , rdNullD     :: !Int   -- ^ emitted null ids (oracle leg only)
  , rdSentD     :: !Int   -- ^ emitted baked-sentinel ids (oracle leg only)
  , rdOrChecked :: !Int   -- ^ oracle compares performed
  , rdOrMism    :: !Int   -- ^ oracle compares that differed (MUST be 0 without NEGCTL)
  , rdNegctl    :: !Int   -- ^ parts whose first id the NEGCTL garbled
  , rdCurMism   :: !IntSet.IntSet  -- ^ part lids that mismatched THIS firing
  , rdPrevMism  :: !IntSet.IntSet  -- ^ … on the PREVIOUS firing (the REPEAT witness)
  }

{-# NOINLINE g_readyDedupRef #-}
g_readyDedupRef :: IORef ReadyDedupStats
g_readyDedupRef = unsafePerformIO
  (newIORef (ReadyDedupStats 0 0 0 0 0 0 0 0 0 IntSet.empty IntSet.empty))

-- ===========================================================================
-- ★ READY-MEMOHASH rung (2026-09-06; OPENGIRL_READY_MEMOHASH, default ON, =0 off)
-- ===========================================================================
--
-- WHY. Rung-4's W1 pricing found the readiness producer REDUCTION-bound, not
-- acquisition-bound: rpReduceMs 4.20 of rpTotalMs 7.68 per firing (cross-checked
-- against the clean 'dlRdyFold ~4.5ms/firing'). The W2 structural probe then
-- found that that "reduction" is NOT separable pure compute — it IS the
-- per-texture-visit memo probe in 'texUploaded', hit ~4,915×/firing and mostly
-- HITS. Parallelising it was shelved (the probe is also what FILLS the memo, so
-- splitting it costs a double lookup or breaks the FFI call set). The remaining
-- lever is ALGORITHMIC, and it is the 'scSnap' shape — 10-13ms → 0.255ms by
-- changing the data structure, not the language or the thread.
--
-- WHAT. The memo was @Map LLUUID Bool@: a size-balanced tree, so every probe is
-- ~log2(distinct) pointer chases and each level compares two 16-byte
-- 'ByteString's (a foreign memcmp per level). This replaces it with a
-- HASH-INDEXED memo, @IntMap [(LLUUID, Bool)]@: one 64-bit mix of the UUID's own
-- bytes, one patricia-trie probe on a machine 'Int' (branch-and-mask, no
-- memcmp), then an EXACT-MATCH scan of a bucket that is essentially always one
-- element long. 'containers' only — no new package dependency (see the note at
-- the end of this comment for why not 'unordered-containers').
--
-- BYTE-IDENTITY (the rung's theorem). The memo is a pure @LLUUID -> Bool@ table
-- with insert-once semantics; nothing in 'texUploaded' depends on how the table
-- is REPRESENTED, only on (a) the membership question and (b) the stored verdict.
--
--   1. MEMBERSHIP is unchanged. @Map.lookup@ decides membership by
--      @compare a b == EQ@; the bucket scan decides it by @a == b@. For 'LLUUID'
--      both reduce to 'ByteString' byte equality (the 'Ord' instance is defined
--      as 'compare' on the same bytes), so the two structures answer "is this
--      uuid present" identically for every uuid and every insertion history.
--   2. VERDICT is unchanged. Both structures store the SAME 'Bool' produced by
--      the SAME unchanged residency / dead-exempt / client-default cascade, and
--      neither is ever overwritten (a uuid is inserted exactly once per firing,
--      on its miss).
--   3. The 'rendererLookupTexture' CALL SET is therefore unchanged — the FFI
--      fires exactly on the not-a-member branch, and (1) says that branch is
--      taken for exactly the same visits, in exactly the same walk order. The
--      engine's per-texture lookup counters / LRU stamps and this fold's
--      'exemptCntRef' pair see an identical call sequence.
--   4. COLLISIONS CANNOT CORRUPT. Two distinct UUIDs that mix to the same 'Int'
--      land in the SAME bucket and are then separated by full 16-byte equality.
--      A collision can only lengthen a scan; it can never return another uuid's
--      verdict, and it can never suppress a miss. (This is why the bucket holds
--      the key, not just the verdict — a bare @IntMap Bool@ WOULD be able to
--      return the wrong answer, and is not what this rung ships.)
--   5. INSERT TIMING is unchanged: the insert still happens after the FFI + the
--      exempt cascade and before the value is returned, so an intra-firing
--      re-entry (the READY-DEDUP oracle's re-walk, the READYCACHE audit's
--      re-poll) sees the same warmed state it sees today.
--
-- PIN: FREE on hs-render — a change of representation behind an existing
-- render-thread-local IORef. No worker, no forkIO, no lock, no engine change,
-- no new thunk domain (PIN_SOLE_FORCER is not engaged); the
-- PIN_SEQ(ready-commit) chain is untouched by (3).
--
-- WHY NOT 'unordered-containers' + 'hashable'. A @HashMap LLUUID Bool@ would be
-- the idiomatic answer, but it costs two new package dependencies plus a
-- 'Hashable LLUUID' orphan-or-upstream instance, and buys little over this: HAMT
-- probing is also a handful of masked branches, and its collision handling is
-- the same exact-key scan written by someone else. 'containers' is already a
-- direct dependency and 'Data.IntMap.Strict' is already imported by this very
-- module. NO cabal change was made.

-- | The rung's feature flag. DEFAULT ON per the project's ship-default-on rule
-- (and the file's own precedent — 'readyDedupEnabled' / 'batchHydEnabled' are
-- opt-OUT features while their ORACLES are opt-in).
--
-- ⚠ A/B ARMS FOR THE GATE LEG, because the polarity matters:
--     B (baseline, 'Map' memo) = @OPENGIRL_READY_MEMOHASH=0@
--     P (this rung, hash memo) = unset, or @=1@
-- The '[READY-MEMOHASH]' window line prints @mode=hash@ / @mode=map@ so a bench
-- log self-identifies which arm actually ran — a mis-set A/B cannot go unnoticed.
--
-- With the flag OFF the hash memo is never read and (absent the oracle) never
-- written, so the off-arm keeps today's exact reads, writes and allocations.
{-# NOINLINE readyMemoHashEnabled #-}
readyMemoHashEnabled :: Bool
readyMemoHashEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_MEMOHASH"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | READY-MEMOHASH BYTE-IDENTITY ORACLE (OPENGIRL_READY_MEMOHASH_ORACLE=1 to
-- arm; default OFF — gate legs only, per the rung-oracle rule that burned
-- BATCHHYD_ORACLE).
--
-- Armed, BOTH structures are maintained on every miss (the hash memo and a
-- SHADOW @Map LLUUID Bool@), and after every non-null 'texUploaded' call — hit
-- and miss alike — the two are probed for the same uuid and compared with EPS=0
-- on @Maybe Bool@: membership AND verdict. Any inequality is a mismatch; the
-- window line '[READY-MEMOHASH] … oracle=N mism=M' MUST read M=0 on the gate
-- leg. The first 8 mismatches print the uuid, both answers and the mixed key.
--
-- The comparison is side-effect-free (two 'readIORef's and pure probes), so the
-- oracle cannot perturb the verdict it checks. It runs on BOTH arms: on the P
-- arm it validates the hash memo against the tree, on the B arm it validates the
-- shadow hash memo against the live tree — either way a structural divergence is
-- caught. Cost: it re-pays the 'Map' lane the rung deletes, so it is an
-- instrument, never a feature.
{-# NOINLINE readyMemoHashOracleEnabled #-}
readyMemoHashOracleEnabled :: Bool
readyMemoHashOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_MEMOHASH_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | READY-MEMOHASH NEGATIVE CONTROL (OPENGIRL_READY_MEMOHASH_NEGCTL=1,
-- gate-leg-only, default OFF; the 'readyDedupNegctlEnabled' idiom).
--
-- On insert, every uuid whose mixed key satisfies @h .&. 7 == 0@ (~1 in 8 of the
-- distinct ids a firing memoizes) has its verdict stored NEGATED into the HASH
-- memo only — the shadow 'Map' still receives the true verdict. Every subsequent
-- probe of such a uuid therefore disagrees, and with ~4,915 visits over a few
-- hundred distinct ids the hit traffic guarantees mism ≫ 0. An oracle that
-- reports mism=0 with this armed is a TAUTOLOGY, not evidence.
--
-- On the P arm this genuinely corrupts those readiness verdicts (avatars may
-- hold or reveal wrongly) — never ship on. On the B arm the live answers come
-- from the tree, so only the oracle sees the poison.
{-# NOINLINE readyMemoHashNegctlEnabled #-}
readyMemoHashNegctlEnabled :: Bool
readyMemoHashNegctlEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_READY_MEMOHASH_NEGCTL"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- | The memo's hash: the UUID's own 16 bytes folded to a machine 'Int'.
--
-- Two little-endian 64-bit halves XORed, then the SplitMix64 (Stafford variant
-- 13) finalizer for full avalanche, then truncated to 'Int' ('IntMap' handles
-- negative keys correctly — it branches on the sign bit before the prefix mask).
--
-- Reads use 'BS.index', NOT 'BSU.unsafeIndex': bounds-checked, so a malformed
-- short 'LLUUID' raises rather than reading off the end of a pinned buffer — the
-- same choice 'getCRC32' documents, and the reason it is safe to call this on
-- ids that arrived from the wire. That same rewrite measured the identical
-- 16-'BS.index' shape at ~18ns/hash (0.11ms per 6000, @_ready_sig_bench@), which
-- is the cost model this rung is priced against.
--
-- Why not reuse 'uuidToMeshHash': it is a 32-bit WRAPPING SUM of the four LE u32
-- chunks — linear, so ids that differ by a permutation of their chunks collide
-- exactly, and it deliberately folds 0 to 1. Harmless here (clause 4 above makes
-- collisions correctness-neutral) but it buys nothing over a real mixer, and the
-- mesh-pick hash has an engine-side contract this memo must not be coupled to.
texMemoHash :: LLUUID -> Int
texMemoHash (LLUUID bs) =
  let b :: Int -> Word64
      b i = fromIntegral (BS.index bs i)
      le64 i = b i
           .|. (b (i+1) `shiftL` 8)
           .|. (b (i+2) `shiftL` 16)
           .|. (b (i+3) `shiftL` 24)
           .|. (b (i+4) `shiftL` 32)
           .|. (b (i+5) `shiftL` 40)
           .|. (b (i+6) `shiftL` 48)
           .|. (b (i+7) `shiftL` 56)
      !x0 = le64 0 `xor` le64 8
      !x1 = (x0 `xor` (x0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
      !x2 = (x1 `xor` (x1 `shiftR` 27)) * 0x94d049bb133111eb
      !x3 = x2 `xor` (x2 `shiftR` 31)
  in fromIntegral x3
{-# INLINE texMemoHash #-}

-- | Exact-match scan of one hash bucket. Strict, hand-rolled rather than
-- 'Prelude.lookup' so the walk allocates nothing but the returned 'Maybe' and
-- GHC can see the 'LLUUID' equality. Clause 4 of the theorem lives here: the KEY
-- is compared, so a colliding uuid is rejected rather than answered.
texMemoBucketFind :: LLUUID -> [(LLUUID, Bool)] -> Maybe Bool
texMemoBucketFind !_ [] = Nothing
texMemoBucketFind !u ((k, v) : rest)
  | k == u    = Just v
  | otherwise = texMemoBucketFind u rest

-- | '[READY-MEMOHASH]' window accumulator. Firing-scoped counters only — the
-- per-visit tallies would cost an 'IORef' write on the ~4,915-visit hot path the
-- rung exists to make cheap, so the collision witness is a SNAPSHOT of the live
-- memo taken once per printed window instead.
data ReadyMemoHashStats = ReadyMemoHashStats
  { rmFirings  :: !Int   -- ^ due frames on which the readiness fold ran
  , rmChecked  :: !Int   -- ^ oracle compares performed
  , rmMism     :: !Int   -- ^ oracle compares that differed (MUST be 0 without NEGCTL)
  , rmNegctl   :: !Int   -- ^ verdicts the NEGCTL poisoned on insert
  , rmBuckets  :: !Int   -- ^ snapshot: occupied hash buckets at window close
  , rmEntries  :: !Int   -- ^ snapshot: total (uuid, verdict) entries = distinct ids
  , rmMaxChain :: !Int   -- ^ snapshot: longest bucket (1 = zero collisions)
  }

{-# NOINLINE g_readyMemoHashRef #-}
g_readyMemoHashRef :: IORef ReadyMemoHashStats
g_readyMemoHashRef = unsafePerformIO (newIORef (ReadyMemoHashStats 0 0 0 0 0 0 0))

-- | '[BATCHHYD]' window accumulator. Bang fields: no thunk chain across the
-- ~1,900 per-firing increments.
data BatchHydStats = BatchHydStats
  { bhFirings   :: !Int   -- ^ due frames on which the pre-pass ran
  , bhReq       :: !Int   -- ^ part lids requested from the batch (after dedupe)
  , bhGot       :: !Int   -- ^ records the engine returned (resident at batch time)
  , bhHits      :: !Int   -- ^ 'partTexturesReady' lookups served from the map
  , bhMiss      :: !Int   -- ^ lookups that fell through to the per-part call
  , bhOrChecked :: !Int   -- ^ oracle compares performed
  , bhOrMism    :: !Int   -- ^ oracle compares that differed (MUST be 0)
  }

{-# NOINLINE g_batchHydRef #-}
g_batchHydRef :: IORef BatchHydStats
g_batchHydRef = unsafePerformIO (newIORef (BatchHydStats 0 0 0 0 0 0 0))

-- | EPS=0 compare of a batch-served id list against a fresh per-part read of the
-- same lid. Counts every compare; prints the first 8 mismatches in full.
batchHydOracleCompare :: Word32 -> [LLUUID] -> [LLUUID] -> IO ()
batchHydOracleCompare lid batched fresh = do
  s <- readIORef g_batchHydRef
  let same = batched == fresh
      s'   = s { bhOrChecked = bhOrChecked s + 1
               , bhOrMism    = bhOrMism s + (if same then 0 else 1) }
  writeIORef g_batchHydRef $! s'
  unless same $ when (bhOrMism s < 8) $ do
    putStrLn $ "[BATCHHYD-ORACLE] MISMATCH lid=" ++ show lid
      ++ " batched(" ++ show (length batched) ++ ")=" ++ show (map uuidToString batched)
      ++ " fresh(" ++ show (length fresh) ++ ")=" ++ show (map uuidToString fresh)
    hFlush stdout

-- | Per-avatar-ROOT cached raw readiness (pre-grace). A due frame recomputes the
-- expensive peekMesh\/mbGetIsRigged\/texture FFI only for roots whose readiness
-- inputs changed; a clean, still-READY root reuses 'rrcReady'. 'rrcUUID' guards
-- LID reuse across TP; 'rrcSig' folds the visible part-set membership AND the
-- avatar root's baked\/appearance textures (F3) so a re-bake at an unchanged
-- part-set still invalidates the entry.
data RootReadyCache = RootReadyCache
  { rrcUUID    :: !LLUUID   -- ^ root fullID at last compute (LID-reuse guard)
  , rrcSig     :: !Word64   -- ^ membership + baked-texture signature
  , rrcReady   :: !Bool     -- ^ raw pre-grace body-ready result
  , rrcHasBody :: !Bool }   -- ^ at least one resident rigged mesh exists

-- | Phase-A grouping accumulator: one entry per avatar root with visible parts.
-- Bang fields keep the merge (dirty ||, sig xor, count +) thunk-free.
data ReadyGroup = ReadyGroup
  { rgRoot  :: !SceneObject               -- ^ avatar-root object (uuid + baked textures)
  , rgParts :: ![(SceneObject, LLUUID)]   -- ^ (part, meshID) pairs for the Phase-B fold
  , rgDirty :: !Bool                      -- ^ any part LID in the readiness-dirty union
  , rgMesh  :: !Word64                    -- ^ XOR of part mesh-hashes (membership)
  , rgCount :: !Int }                     -- ^ part count (sig hedge vs XOR cancellation)

-- | [DLB-READY] telemetry accumulator (flushed every 120 frames under the
-- existing [AvatarGate] diag gate; touched ONLY on the incremental path so the
-- flag-off path stays byte-identical).
data ReadyStats = ReadyStats
  { rsIncrN   :: !Int   -- ^ incremental-mode due frames
  , rsFullN   :: !Int   -- ^ full-rescan due frames (upload \/ cold \/ safety-net)
  , rsChecked :: !Int   -- ^ roots recomputed (FFI ran)
  , rsReused  :: !Int   -- ^ roots served from cache (no FFI)
  , rsFlips   :: !Int   -- ^ roots whose raw verdict changed vs cache
  , rsDrift   :: !Int   -- ^ safety-net roots where reuse≠full (self-healed)
    -- READYCLOSE port (2026-08-03): split 'rsDrift' by DIRECTION. The undivided
    -- counter cannot distinguish the SAFE staleness class from the UNSAFE one, and
    -- this branch changes what "ready" MEANS (the dead-asset exemption), so the
    -- direction is the whole correctness question. rsDrift == rsRevealMiss +
    -- rsStaleShow by construction.
    --
    -- Ported from rawroot-2026-08-03 @30836b36 (the DIRSPLIT lineage), which was
    -- NEVER merged into rawfix-2026-08-03 — so the rawfix leg script pre-registered
    -- "G2 revealMiss = 0" against a field that is not in the rawfix binary, the
    -- verdict regex matched zero samples, and the gate reported PASS on an
    -- instrument that could not fail. Only the two counters + the NEGCTL poison are
    -- ported here; the DIRSPLIT reuse-gate restructure (measured a no-op, 626e7358)
    -- is deliberately NOT brought along.
  , rsRevealMiss :: !Int -- ^ ⛔ THE MISS CLASS: reuse would have said HELD where the
                         --   full recompute says READY — an avatar left invisibly held
                         --   until the 128-frame safety net. Expect 0; non-zero = the
                         --   incremental cache is missing a reveal signal.
  , rsStaleShow  :: !Int -- ^ reuse says READY where full says HELD. The ACCEPTED
                         --   stale-TRUE class (readiness is a visual-cohesion gate;
                         --   the engine's own residency guards prevent drawing a freed
                         --   buffer). Reported, not gated.
  , rsPoisonN    :: !Int -- ^ due frames that ran with the NEGCTL poison armed (0 on
                         --   every shipping leg; the anti-vacuity witness).
    -- READYCLOSE #2 witness. Distinct UUID-satisfactions granted by the dead-asset
    -- exemption rather than real GPU residency, per due frame, summed over the
    -- window. If these read 0 the exemption is inert and ANY readiness improvement
    -- on the leg came from somewhere else — the falsifier for follow-up #2's
    -- attribution, not merely for its effect.
  , rsExFail  :: !Int   -- ^ satisfied via the engine terminal-FAILED set
  , rsExDflt  :: !Int   -- ^ satisfied via IMG_WHITE / IMG_DEFAULT_OBJECT
  }

emptyReadyStats :: ReadyStats
emptyReadyStats = ReadyStats 0 0 0 0 0 0 0 0 0 0 0

-- | [READYTEX-COVERAGE] accumulator for the scene-feed LEG-1 coverage diagnostic
-- (OPENGIRL_READYTEX_DIAG). 'rtcSeen' maps a root localID to the last frame any of
-- its part LIDs or its own root LID was in the readiness-dirty union (pruned to the
-- K-frame window each due frame, so it stays bounded). 'rtcHits'/'rtcMisses' count
-- held->ready up-flips that did / did not receive such a signal within K frames;
-- reset every 600-frame print. Touched ONLY when the diag flag is on.
--
-- MISS-REASON CLASSIFIER (leg-2 targeting): every MISS is attributed to the
-- readiness input that flipped it up, so the dominant class names the event feed
-- leg-2 must add. The rtcMiss* fields accumulate the per-reason miss split over the
-- same 600-frame window (reset on print). Detection: on a miss, the root's verdict
-- is now True (all inputs true), so the component(s) recorded FALSE at its last held
-- computation (dlbReadyReasonRef) ARE the component(s) that flipped up.
--   mesh  = a part became GPU-resident        (peekMesh Nothing -> Just)
--   tex   = a rigged part's baked texture uploaded (texUploaded False -> True)
--   part  = the membership / baked-appearance signature changed (a struct event)
--   rig   = the rigged flag flipped (reserved; ~0 -- stable once resident, see note)
--   grace = grace/stick (0 by construction -- coverage watches the RAW pre-grace verdict)
--   multi = >1 component, or no recorded held reason AND no fresh tombstone (the 'other'
--           bucket, folded)
--
-- TOMBSTONE REAPPEAR-CLASSIFIER (OPENGIRL_READY_TOMBSTONE_K, default 256; legacy alias
-- OPENGIRL_READYTEX_TOMB): the reason map prunes a
-- root when it leaves the grouped set (frustum\/TP cull). A root that then REAPPEARS
-- ready has no LIVE reason -> it USED to fall to 'multi' even when the feed signalled
-- correctly. The tombstone retains the pruned reason for T frames so the reappear is
-- attributed to its real pre-cull blocker ('rtcTombMiss', still counted in the miss
-- buckets by reason) -- or, when the root was READY at prune time (mask 0), recognised
-- as a 'rtcReentry' event that is NOT a coverage miss (the root left and returned ready)
-- and is EXCLUDED from the miss denominator.
data ReadyTexCov = ReadyTexCov
  { rtcSeen      :: !(Map Word32 Int)  -- ^ rootLID -> last dirty-signal frame
  , rtcHits      :: !Int               -- ^ up-flips with a dirty signal within K frames
  , rtcMisses    :: !Int               -- ^ up-flips with NO signal (invisible-avatar risk); excl. reentry
  , rtcMissMesh  :: !Int               -- ^ misses whose held blocker was mesh-residency
  , rtcMissRig   :: !Int               -- ^ misses attributed to a rigged-flag flip (~0)
  , rtcMissTex   :: !Int               -- ^ misses whose held blocker was baked-texture upload
  , rtcMissPart  :: !Int               -- ^ misses whose part-set / baked-appearance sig changed
  , rtcMissGrace :: !Int               -- ^ misses attributed to grace/stick (0 by construction)
  , rtcMissMulti :: !Int               -- ^ misses with >1 blocker or no reason AND no fresh tombstone
  , rtcReentry   :: !Int               -- ^ reappears of a root pruned-while-READY (NOT a miss)
  , rtcTombMiss  :: !Int }             -- ^ misses classified via a fresh tombstone (subset of misses)

emptyReadyTexCov :: ReadyTexCov
emptyReadyTexCov = ReadyTexCov Map.empty 0 0 0 0 0 0 0 0 0 0

-- Wispy-foliage validation (yeuph 2026-06-21): force these specific world-mesh
-- foliage objects (labeled "shrub"/"ivy"/"pine" via the annotation tool — all
-- legacy-textured pcode-9 meshes) to render alpha-BLEND in the forward transparent
-- pass. The forward pass skips SSAO (which darkens the hard-cutout silhouette into
-- the black border) AND blends the soft edges = wispy. This is a TARGETED proof of
-- the approach keyed on soFullID; the general fix routes ANY alpha-channel-textured
-- world mesh face the same way (needs an engine "texture-has-alpha" signal — TODO).
g_wispyFoliageObjs :: [LLUUID]
g_wispyFoliageObjs =
  [ u | Just u <- map uuidFromString
          [ "7cd37bd8-be02-b399-1289-96acccffe29f"   -- shrub (purple flowers)
          , "3b2ebb20-4968-e7e0-84b3-9d36b048eb26" ] ]  -- ivy / pine

{-# NOINLINE g_skinRecCapRef #-}
g_skinRecCapRef :: IORef (Map.Map Word64 (Word32, SkinnedDrawCommand))
g_skinRecCapRef = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE g_pidGapReported #-}
-- STEP-7 #6 ISOLATION residual-gap diag: objLIDs already reported as pre-pass-
-- missed, so the [PIDMINT-GAP] print names each DISTINCT missed object ONCE —
-- distinguishes a BOUNDED persistent gap (same LIDs) from an UNBOUNDED transient
-- one (new LIDs every frame = a 1-frame enter-lag, self-healed by retention).
g_pidGapReported :: IORef (Set.Set Word32)
g_pidGapReported = unsafePerformIO (newIORef Set.empty)

-- Armed for the current shadow frame (set by runDrawLoopBody when the shadow cap
-- is active). When False every A2 capture+register call is a single-bool no-op,
-- so flag-off is byte-identical.
{-# NOINLINE g_skinShadowArmed #-}
g_skinShadowArmed :: IORef Bool
g_skinShadowArmed = unsafePerformIO (newIORef False)

-- | Skin-input PRODUCTION arm. Set TRUE every frame by runDrawLoopBody so the
-- rigged + eye/lash emits REGISTER their per-emit skin inputs to C++ on EVERY
-- frame — the engine's skinned draw build (engine_build_skinned_draws_add_to_graph)
-- consumes them. DISTINCT from the oracle arm (g_skinShadowArmed): the production
-- arm registers inputs but does NOT do the SDC readback capture (a2CaptureSDC stays
-- oracle-only). Always armed now that the C++ skinned build is unconditional.
{-# NOINLINE g_skinProdArmed #-}
g_skinProdArmed :: IORef Bool
g_skinProdArmed = unsafePerformIO (newIORef False)

-- | CENSUS-V2 (2026-07-27): ELEMENT COUNTS of this module's PRIVATE
-- process-lifetime maps, for the @[RETAINER-CENSUS]@ line in
-- "Viewer.Frame.PerfTrace".
--
-- WHY IT EXISTS. The v1 census named 'g_nonRiggedClassRef' as a genuine suspect
-- — no TP clear, no prune — and then had to REJECT it as unreachable, because it
-- is module-private and the instrument was not permitted to widen this module's
-- exports. That rejection is now the reason this function exists: exporting ONE
-- read-only counter reader is the minimum-surface way to reach the suspect, and
-- it widens nothing (no ref, no type, no internal escapes — just three @Int@s).
-- The alternative, threading three IORefs out through 'DrawLoopBodyCtx', would
-- move ownership of render-loop scratch state to satisfy an instrument, which is
-- exactly what the census's design note forbids.
--
-- 'INLINE' per the CLAUDE.md module rule: every function exported from an
-- extracted @Viewer.Frame.*@ module carries the pragma (GHC binary-layout
-- sensitivity — the TP-breakage class).
--
-- WHAT EACH ROW MEANS (mutation-site audit, 2026-07-27):
--
--   nonRigClass  'g_nonRiggedClassRef' :: Map Word32 LLUUID. PRODUCTION (not
--                shadow-gated). One entry per object LID ever classified
--                non-rigged. There is no per-key delete, no departed-avatar
--                prune, and — unlike every other draw-side cache — NO TP CLEAR:
--                it is absent from the Phase-2 clear list entirely. LIDs are
--                REUSED across regions, so after a TP this map both retains the
--                old region's entries forever AND can answer for a new region's
--                object with a stale key. Named a suspect by the v1 audit and
--                unreachable until now. PRIME SUSPECT.
--   pidGapRep    'g_pidGapReported' :: Set Word32. Diagnostic "already reported
--                this LID" set. Strictly insert-only, never cleared anywhere,
--                including across TP. Small per entry (a Word32), so it cannot
--                itself be GB-scale — it is carried as a CHEAP UNBOUNDED-LID
--                WITNESS: it counts distinct LIDs the session has ever seen on
--                the gap path, which bounds from below how many stale LID keys
--                any OTHER lid-keyed map could be holding.
--   foliageMat   'foliageMatRef' :: Map TextureHandle MaterialHandle. Insert-only
--                per foliage texture handle, and absent from the TP clear list
--                that wipes its siblings ('tcMatCacheRef', 'tcUuidMatCacheRef',
--                'tcUvMatCacheRef', 'tcMeshLashMatRef' all
--                go through 'queueMatCacheDestroy' at Phase 2 — this one does
--                not). So after a TP it holds handles the engine has already
--                destroyed. Bytes here are small; it is carried because "sibling
--                caches are cleared and this one is not" is precisely the
--                generation-retention shape under investigation.
--
-- REJECTED from this census, with reasons, so the next reader does not re-derive
-- them: 'g_matKeyCapRef', 'g_nrHoverCapRef', 'g_skinRecCapRef', 'g_matKeyEmitRef'
-- are all NON-PRODUCTION oracle capture buffers — gated on OPENGIRL_DRAWBUILD_SHADOW
-- / OPENGIRL_NRDRAW_SHADOW and cleared per shadow frame by OpenGirl, so in the
-- shipped configuration they are permanently empty and would contribute four
-- guaranteed zeros (see the doc note in "Viewer.Frame.PerfTrace": a zero from a
-- witness that cannot demonstrate motion is not an absence). 'treeMeshCacheRef' and
-- 'grassMeshCacheRef' are keyed by the wire species BYTE, so both are bounded by
-- 256 entries by construction and cannot be a GB-scale ratchet. 'hdDumpSeenRef' is
-- diag-gated scaffolding on the same footing as the shadow captures.
{-# INLINE drawLoopBodyCensus #-}
drawLoopBodyCensus :: IO [(String, Int)]
drawLoopBodyCensus = do
  nrc <- Map.size <$> readIORef g_nonRiggedClassRef
  pgr <- Set.size <$> readIORef g_pidGapReported
  fol <- Map.size <$> readIORef foliageMatRef
  pure [ ("nonRigClass", nrc)
       , ("pidGapRep",   pgr)
       , ("foliageMat",  fol)
       ]

-- eodSkinSubmitEnabled (OPENGIRL_EOD_SKINSUBMIT) + eodSkinRetainEnabled
-- (OPENGIRL_EOD_SKINRETAIN) flags REMOVED 2026-06-28 (Ship-of-Theseus draw-loop
-- deletion, part 2): the C++ skinned build (engine_build_skinned_draws_add_to_graph)
-- is now UNCONDITIONAL and the Haskell skinned emit (rendererSceneAddSkinnedWithPalette)
-- is gone. No opt-out — the engine owns the skinned avatar draws. The cache-hit fast
-- path is preserved (the add-to-graph runs only on cache-MISS frames, retained
-- otherwise), so the ~220 FPS cache-hit behavior is unchanged.

-- NRRETAIN + eodSubmitSkipEmit flags REMOVED 2026-06-28 (Ship-of-Theseus draw-loop
-- deletion): the C++ non-rigged build (engine_build_nonrigged_draws_add_to_graph) is
-- now UNCONDITIONAL and the Haskell non-rigged emit (dispatchStatic/Sculpt/Volumetric)
-- is gone. No opt-out — the engine owns the non-rigged draws.

-- BLINK fix: frames to keep emitting a once-complete avatar after a transient
-- part-not-ready blip (VRAM churn / momentary mesh demotion). Default 30 (~0.5s
-- at 60fps). Opt-out via OPENGIRL_BLINK_HOLD=0. Down-edge hysteresis only.
{-# NOINLINE blinkHoldFrames #-}
blinkHoldFrames :: Int
blinkHoldFrames = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_BLINK_HOLD"
  pure $ case mv >>= readMaybe of
    Just n | n >= 0 -> n
    _               -> 30

-- | A1 step-3 CANONICAL material key. Mirrors the C++ canonicalMaterialKey
-- (draw_builder.cpp) byte-for-byte: FNV-1a over the resolved params, each f32 as 4
-- little-endian bytes folded ONE BYTE AT A TIME. NOT the production varKey. Field
-- order (scaleS,scaleT,offsetS,offsetT,rotation / R,G,B,A / fullbright-bit,glow /
-- AM / KHR×5) is the shared reference both sides use.
canonicalMaterialKey
  :: LLUUID                                  -- resolved texture UUID
  -> Maybe LLTextureEntry                    -- planar-effective TE
  -> Bool -> Bool -> Bool -> Bool            -- needsUV needsColor needsFBGlow alphaMask
  -> Maybe (Float,Float,Float,Float,Float)   -- KHR xform (raw glTF order)
  -> Word64
canonicalMaterialKey texU mte needsUV needsColor needsFBGlow alphaMask mXf =
  let prime = 1099511628211 :: Word64
      fB h b = (h `xor` fromIntegral (b :: Word8)) * prime
      fF h f = let w = castFloatToWord32 f
               in fB (fB (fB (fB h (fromIntegral (w .&. 0xFF)))
                              (fromIntegral ((w `shiftR` 8) .&. 0xFF)))
                          (fromIntegral ((w `shiftR` 16) .&. 0xFF)))
                     (fromIntegral ((w `shiftR` 24) .&. 0xFF))
      h0 = 14695981039346656037 :: Word64
      hU = foldl fB h0 (BS.unpack (uuidBytes texU))
      hUV = if needsUV then case mte of
              Just t -> fF (fF (fF (fF (fF hU (teScaleS t)) (teScaleT t)) (teOffsetS t)) (teOffsetT t)) (teRotation t)
              Nothing -> hU
            else hU
      hCol = if needsColor then case mte of
               Just t -> fF (fF (fF (fF hUV (teColorR t)) (teColorG t)) (teColorB t)) (teColorA t)
               Nothing -> hUV
             else hUV
      hFB = if needsFBGlow then case mte of
              Just t -> fF (fB hCol (if teGetFullbright t then 1 else 0)) (teGlow t)
              Nothing -> hCol
            else hCol
      hAM = if alphaMask then fB (fB hFB 0x41) 0x4D else hFB
  in case mXf of
       Just (a,b,c,d,e) -> fF (fF (fF (fF (fF hAM a) b) c) d) e
       Nothing          -> hAM

{-# NOINLINE hdBodySeenRef #-}
hdBodySeenRef :: IORef Int
hdBodySeenRef = unsafePerformIO (newIORef 0)

{-# NOINLINE hdBodyEmitRef #-}
hdBodyEmitRef :: IORef Int
hdBodyEmitRef = unsafePerformIO (newIORef 0)

-- [HeadDump] one-shot per-part topology dump (2026-06-06 missing-face diag):
-- for each rigged part (nJ>=70) seen once, logs class + per-submesh idxCount +
-- per-face TE alpha + per-face invisible verdict, so the face-skin submesh's
-- geometry/alpha/visibility is directly observable. Capped at 60 parts.
{-# NOINLINE hdDumpSeenRef #-}
hdDumpSeenRef :: IORef (Map Word32 ())
hdDumpSeenRef = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE hdRiggedSeenRef #-}
hdRiggedSeenRef :: IORef Int
hdRiggedSeenRef = unsafePerformIO (newIORef 0)

-- [DCDIAG] dispatch-attrition counters (2026-06-10, Mission-0 empty-scene
-- forensics): per-frame split of WHERE per-object dispatches die between the
-- visible list and an engine draw. The 2026-06-09 emptying session showed dc
-- collapsing 3744→27 at successive rebuilds while `visible` held ~4300 and
-- lookupSTM stayed low — these counters discriminate mesh-not-resident vs
-- untextured-gate vs avatar-gate attrition in ONE launch. Read+reset once per
-- frame by OpenGirl's [DCDIAG] emit (rebuild frames only); bumps are one
-- strict IORef increment per object — negligible against the dispatch body.
{-# NOINLINE dcdAttemptedRef #-}
dcdAttemptedRef :: IORef Int
dcdAttemptedRef = unsafePerformIO (newIORef 0)

{-# NOINLINE dcdNoMeshRef #-}
dcdNoMeshRef :: IORef Int
dcdNoMeshRef = unsafePerformIO (newIORef 0)

-- | C4-regression fix (2026-06-18): the resolved!=drawn detector. Counts a
-- visible object that HAS a mesh (soMeshID=Just) but whose handle did NOT resolve
-- to a drawable HOT tier (meshBufs=Nothing) — the exact class the C4 HOT-only draw
-- silently drops from the frame (a WARM mesh resolves to Nothing). The previous
-- regression was MISSED because verification trusted the resolved counter
-- (resolved==objRaw) which does NOT mean drawn. This is incremented in the
-- per-object loop on EVERY frame (rebuild + skip), so it samples the FULL visible
-- set — NOT the biased skip-lane subset the kept-touch pass sees. Read+reset on a
-- mod-gated cadence by OpenGirl's [VIS] block.
{-# NOINLINE visibleButWarmSkippedRef #-}
visibleButWarmSkippedRef :: IORef Int
visibleButWarmSkippedRef = unsafePerformIO (newIORef 0)

-- | Read-and-zero the resolved!=drawn (visibleButWarmSkipped) counter. Called on a
-- mod-gated cadence from OpenGirl's [VIS]/[DCDIAG] emit. NOT per-frame I/O.
-- | [DRAWSET] discriminator (lane B, 2026-09-24): read WITHOUT resetting, for a per-frame delta series.
{-# INLINE peekVisibleButWarmSkipped #-}
peekVisibleButWarmSkipped :: IO Int
peekVisibleButWarmSkipped = readIORef visibleButWarmSkippedRef

{-# INLINE readResetVisibleButWarmSkipped #-}
readResetVisibleButWarmSkipped :: IO Int
readResetVisibleButWarmSkipped =
  atomicModifyIORef' visibleButWarmSkippedRef (\n -> (0, n))

{-# NOINLINE dcdUntexRef #-}
dcdUntexRef :: IORef Int
dcdUntexRef = unsafePerformIO (newIORef 0)

{-# NOINLINE dcdGatedRef #-}
dcdGatedRef :: IORef Int
dcdGatedRef = unsafePerformIO (newIORef 0)

{-# NOINLINE dcdStaticRef #-}
dcdStaticRef :: IORef Int
dcdStaticRef = unsafePerformIO (newIORef 0)

{-# NOINLINE dcdRiggedRef #-}
dcdRiggedRef :: IORef Int
dcdRiggedRef = unsafePerformIO (newIORef 0)

-- | Read-and-zero the [DCDIAG] dispatch-attrition counters. Called once per
-- frame from OpenGirl's post-loop emit; returns
-- (attempted, noMesh, untextured, avatarGated, staticDispatched, riggedDispatched).
{-# INLINE readResetDcDiag #-}
readResetDcDiag :: IO (Int, Int, Int, Int, Int, Int)
readResetDcDiag = do
  a  <- atomicModifyIORef' dcdAttemptedRef (\n -> (0, n))
  nm <- atomicModifyIORef' dcdNoMeshRef    (\n -> (0, n))
  ut <- atomicModifyIORef' dcdUntexRef     (\n -> (0, n))
  g  <- atomicModifyIORef' dcdGatedRef     (\n -> (0, n))
  st <- atomicModifyIORef' dcdStaticRef    (\n -> (0, n))
  rg <- atomicModifyIORef' dcdRiggedRef    (\n -> (0, n))
  pure (a, nm, ut, g, st, rg)

-- [OcclDraw] occlusion-cull draw-application counters (2026-06-06): does the
-- worker's filtered (exposed-only) index buffer actually reach the GPU? applied
-- = the filtered buffer was drawn (lookup hit AND resident LOD matched the one
-- it was culled against, eic==mic). guardReject = lookup hit but the resident
-- LOD had swapped since compute (eic/=mic) so we fell back to the full draw.
-- applied>0 ⇒ culls are live on real geometry; applied==0 while filteredBodies>0
-- ⇒ the eic==mic guard (or a localID key mismatch) is eating every cull.
{-# NOINLINE occlAppliedRef #-}
occlAppliedRef :: IORef Int
occlAppliedRef = unsafePerformIO (newIORef 0)

{-# NOINLINE occlGuardRejRef #-}
occlGuardRejRef :: IORef Int
occlGuardRejRef = unsafePerformIO (newIORef 0)

{-# NOINLINE occlBodyDumpRef #-}
occlBodyDumpRef :: IORef Int
occlBodyDumpRef = unsafePerformIO (newIORef 0)

-- Gate the occlusion draw-side diagnostics ([OcclDraw]/[OcclKey]) on the same
-- env flag as the worker-side funnel so default runs stay silent.
{-# NOINLINE occlDrawDiag #-}
occlDrawDiag :: Bool
occlDrawDiag = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_OCCLUSION_DIAG"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

-- ---------------------------------------------------------------------------
-- DrawLoopBodyCtx — stable across-frame state
-- ---------------------------------------------------------------------------

-- | Bundle of stable across-frame state used by 'runDrawLoopBody'.
-- Allocated once in 'main' (see 'newDrawLoopBodyCtx'); never freed during
-- the program's lifetime.
--
-- All 'Ptr' / 'IORef' / 'Handle' fields are /borrowed/ — the caller
-- (@app\/OpenGirl.hs@ main) retains ownership. 'DrawLoopBodyCtx' performs
-- no allocation or freeing of its own.
data DrawLoopBodyCtx = DrawLoopBodyCtx
  { -- | Wave 1 dependency: bone palette + numBones + frame-anim cache
    -- (read for the eye/eyelash branch via @PE.computeDistortedRest@).
    dlbPaletteEngineCtx :: !PaletteEngineCtx
    -- | Mesh cache handle used by 'lookupMeshWithSnapshot' \/ 'peekMesh'
    -- \/ 'touchMesh' \/ 'selectLODBuffers' \/ 'mbGetIsRigged' \/
    -- 'mbGetSkinJointCount'.
  , dlbMeshCache        :: !MeshCache

    -- == Diagnostic counters (per-frame zero-reset before this body runs).
  , dlbDiagDcTotalRef        :: !(IORef Int)  -- ^ objects entering loop
  , dlbDiagDcAvatarRef       :: !(IORef Int)  -- ^ pcode-avatar skips
  , dlbDiagDcRiggedRef       :: !(IORef Int)  -- ^ rigged-mesh branch
  , dlbDiagDcStaticRef       :: !(IORef Int)  -- ^ static-mesh branch
  , dlbDiagDcSculptRef       :: !(IORef Int)  -- ^ sculpt branch
  , dlbDiagDcVolRef          :: !(IORef Int)  -- ^ volumetric branch

    -- == Per-frame mutable state that lives /across/ frames.
  , dlbAvatarDistortionsRef  :: !(IORef (Map LLUUID AvatarDistortions))
  , dlbVisibleThisFrameRef   :: !(IORef (Set.Set LLUUID))
  , dlbMeshHiddenCountRef    :: !(IORef Int)
  , dlbSculptCountRef        :: !(IORef Int)
  , dlbParamCountRef         :: !(IORef Int)
  , dlbVolCacheRef           :: !(IORef (Map VolumeParams
                                            (BufferHandle, BufferHandle, Word32, [FaceRange])))
  , dlbVolFailRef            :: !(IORef Int)
  , dlbVolGenCountRef        :: !(IORef Int)

    -- == Scene-graph per-iteration state (Phase 3+4).
  , dlbCurSgSdcStartRef      :: !(IORef Int)
  , dlbCurSgPaletteIdRef     :: !(IORef Word32)
  , dlbCurSgAvatarLIDRef     :: !(IORef Word32)
  , dlbSgPaletteIdCacheRef   :: !(IORef (Map (MeshBuffersH, LLUUID) Word32))
  , dlbSgPopulatedRef        :: !(IORef Bool)
  , dlbSgLastGenRef          :: !(IORef Word64)
    -- All-objects-load arc (2026-06-11): lids currently drawn with a STAND-IN
    -- (volume budget-exhausted unit fallback / sculpt decode pending). Under
    -- 2C-v2 a kept object is never re-dispatched, so a stand-in recorded into
    -- the retained shadow would otherwise persist FOREVER once the scene
    -- settles (the floating-pictures / missing-prim-walls class — pictures
    -- loaded, their cut-prim walls froze as unit boxes or empty blocks).
    -- OpenGirl unions this set into the 2C delta each frame, forcing
    -- re-dispatch until the real geometry serves (the serving dispatch
    -- removes the lid). TP-cleared with the other 2C state.
  , dlbVolPendingRef         :: !(IORef IntSet.IntSet)
    -- == Crowd-pressure rigged LOD (60-FPS arc L4, 2026-06-11): per-avatar
    -- distance-bias multiplier for selectLODBuffers on RIGGED meshes. The
    -- settled max-crowd profile read gbufSkinned = 78.7 of an 84.6ms frame —
    -- vertex-bound on full-LOD mesh bodies. Nearest-K avatars keep bias 1.0
    -- (full quality); deeper crowd ranks get 2.0/4.0 (their synth-decimated
    -- LOD tiers kick in as if 2-4x farther). OpenGirl rebuilds the map every
    -- 30 frames (rank hysteresis) and delta-forces re-dispatch of avatars
    -- whose bias CHANGED (retained draws keep recorded geometry otherwise).
  , dlbAvatarLodBiasRef      :: !(IORef (Map LLUUID Float))
    -- == GPU skin split on the RETAINED path (60-FPS arc, 2026-06-11; yeuph's
    -- original palette-on-GPU design). Under split, scene-graph skinned draws
    -- register ONE engine palette per AVATAR (the restW palette — pose only);
    -- each record carries the per-mesh invBind ptr and the shader multiplies
    -- restW × invBind on the GPU. The pre-pass then refreshes ONE palette per
    -- avatar per frame (~53 pushes) instead of baking+pushing every
    -- (mesh,avatar) entry (measured 11,886/frame ≈ 163ms at a 53-av club).
    -- avatarUUID → engine palette id for the avatar's restW palette.
  , dlbSgAvatarPidRef        :: !(IORef (Map LLUUID Word32))
    -- #6 re-home: last restW ptr registered per avatar. The pid-mint pre-pass
    -- does a buffer-aware re-point (rendererPaletteUpdate) when this changes —
    -- e.g. after an appearance-change restW realloc — so the engine's palette
    -- copy tracks the live restW. Keyed avatarUUID. Populated only under the
    -- skin pre-pass gate; entries dropped on avatar departure.
  , dlbAvatarRestWPtrRef     :: !(IORef (Map LLUUID (Ptr Float)))
    -- #6 re-home: persisted readyMap (root localID → ready) captured once/frame
    -- from the SINGLE computeReadyAvatars call in runDrawLoopBody, so the
    -- pid-mint pre-pass can feed a TRUTHFUL gated flag WITHOUT a second
    -- computeReadyAvatars call (that would double-advance the grace clock).
  , dlbReadyMapRef           :: !(IORef (Map Word32 Bool))
    -- [OFFDUE-CARRY] FIX-1 (2026-11-25): part LIDs that dlfReadyCarryLids marked on a NOT-due
    -- readiness frame, held for the next due frame (which merges them into the dirty set and
    -- clears this). PIN_SEQ(readiness-carry), hs-render only: append (not due) -> merge + clear
    -- (due). Also cleared on TP (tcReadyCarryRef; OpenGirl old-region). The ungated path keeps it.
    -- Data: rdholdA2 (BoxName TestVenue hold) - 21 of 21 HOLD down flips were OFFDUE, mask tex.
  , dlbReadyCarryRef         :: !(IORef IntSet.IntSet)
    -- R9 body-aware readiness witness: root localID -> whether at least one
    -- resident rigged mesh was confirmed on the last readiness compute. Kept
    -- separate from effective readiness so a cloud can be correctly attributed
    -- to absent input rather than a renderer drop.
  , dlbReadyBodyRef          :: !(IORef (Map Word32 Bool))
    -- Incremental readiness (OPENGIRL_READY_INCR, default ON): per-avatar-ROOT
    -- cached raw verdict, keyed by root localID. A due frame reuses a clean,
    -- still-ready entry and skips the per-part FFI/STM; recomputes otherwise.
    -- Allocated inside 'newDrawLoopBodyCtx' (not borrowed), pruned to alive roots.
  , dlbReadyRootCacheRef     :: !(IORef (Map Word32 RootReadyCache))
    -- Incremental-readiness [DLB-READY] telemetry accumulator, flushed every 120
    -- frames alongside [AvatarGate]. Touched only on the incremental path.
  , dlbReadyStatsRef         :: !(IORef ReadyStats)
    -- drawLoop lever #4 (OPENGIRL_READY_SIG_GATE): (prevSig, prevHadHeld) from the
    -- last due frame that RAN the readiness fold. prevSig = 'computeReadyInputSig'
    -- over that frame's fold inputs; prevHadHeld = the compute saw ≥1 RAW-not-ready
    -- (pre-grace) visible avatar root = the up-flip carve-out. The caller SKIPS the
    -- fold on the next due frame iff the fresh sig matches AND prevHadHeld is False.
    -- Allocated (not borrowed); touched ONLY when the gate flag is on → off-flag
    -- byte-identical.
    --
    -- DLBTAIL RUNG A: the tuple carries a THIRD field, 'prevSigValid'. Before this
    -- rung the sig was recomputed on every fire, so (prevSig, prevReady) were always
    -- the same run's. With the cheap-conjuncts-first order a fire can now happen
    -- WITHOUT a fresh sig (the sig was never demanded), which would desync prevSig
    -- from the carried map — comparing a fresh sig against one describing an OLDER
    -- run than the map being reused is unsound. An un-sigged fire therefore writes
    -- validity False, and the next sig computation re-arms it. Strictly MORE
    -- conservative than the pre-rung gate (it can only refuse a skip, never take one
    -- the old code refused) and self-healing in one due frame.
  , dlbReadySigRef           :: !(IORef (Word64, Bool, Bool))
    -- drawLoop lever #4: hadHeld feed written by 'computeReadyAvatars' at the end of
    -- each run (any visible root RAW not-ready this compute), read by the caller to
    -- refresh dlbReadySigRef. Written only under the gate/negctl flag → off-flag inert.
  , dlbReadyHeldRef          :: !(IORef Bool)
    -- drawLoop lever #4 [READY-SIG] counters (skip, fire, cmp, mism), flushed with
    -- the mod-120 [AvatarGate] block. skip/fire = liveness + the skipRate falsifier
    -- (skipRate must be HIGH at settle); cmp/mism = the forced-oracle safety assert
    -- (mism MUST be 0). Touched ONLY when the gate flag is on.
  , dlbReadySigStatsRef      :: !(IORef (Int, Int, Int, Int))
    -- ★ DLBTAIL RUNG A [READY-SKIP-WHY]: (full, held, cold, rearm, sig, skip). Once per DUE
    -- frame, names the FIRST conjunct that refused the skip, in cheap-first order —
    -- the instrument that tells a MIS-ORDERED gate ('full'/'held'/'cold' dominant)
    -- apart from an OVER-SENSITIVE signature ('sig' dominant). 'skip=0, fire=240'
    -- alone cannot distinguish those two, and they have opposite fixes. Four Bool
    -- tests + one Int bump on 1 frame in 16; it is the rung's own acceptance
    -- evidence, so it ships default-on rather than behind a diag flag.
  , dlbReadySkipWhyRef       :: !(IORef (Int, Int, Int, Int, Int, Int))
    -- Scene-feed LEG-1 [READYTEX-COVERAGE] diagnostic accumulator (OPENGIRL_READYTEX_DIAG).
    -- Allocated inside 'newDrawLoopBodyCtx' (not borrowed), like dlbReadyStatsRef.
    -- Touched ONLY when the diag flag is on -> zero cost off-path.
  , dlbReadyTexCovRef        :: !(IORef ReadyTexCov)
    -- Scene-feed LEG-1 miss-reason classifier state (OPENGIRL_READYTEX_DIAG): the
    -- reason mask + membership sig recorded at each root's LAST HELD computation,
    -- keyed by root localID (bit 1 = mesh-residency blocker, bit 2 = baked-tex
    -- blocker). On a coverage MISS the recorded false-component(s) name the input
    -- that flipped the root up. Allocated (not borrowed); touched ONLY when the diag
    -- flag is on -> zero cost off-path; pruned to this frame's grouped roots.
  , dlbReadyReasonRef        :: !(IORef (Map Word32 (Word8, Word64)))
    -- Scene-feed LEG-1 [READYTEX-COVERAGE] tombstone map (OPENGIRL_READYTEX_DIAG):
    -- rootLID -> (reasonMask, sig, prunedAtFrame). A reason-map entry pruned when its
    -- root leaves the grouped set is moved HERE (not dropped) for T frames, so a
    -- reappear-while-ready up-flip is attributed to its pre-cull blocker (tombMiss) or
    -- recognised as a reentry (mask 0 = was ready at prune). Allocated (not borrowed);
    -- touched ONLY when the diag flag is on -> off-flag byte-identical; driftN untouched.
  , dlbReadyTombRef          :: !(IORef (Map Word32 (Word8, Word64, Int)))
    -- Scene-feed LEG-2 baked-tex pending map (OPENGIRL_READY_TEXPEND, default ON):
    -- baked/appearance UUID -> the set of avatar-root LIDs currently HELD on that
    -- texture (recorded on the 'partTexturesReady' FAIL branch). 'pollTexPendReady'
    -- (OpenGirl drain site) checks each UUID's residency and, on RESIDENT, fans its
    -- rootLIDs into dlfReadyDirtyLids + drops the entry; the readiness pass prunes
    -- rootLIDs whose avatar departed the grouped set (same lifecycle as the reason
    -- map). Allocated (not borrowed); touched ONLY when the flag is on -> off-flag
    -- byte-identical.
  , dlbTexPendingRef         :: !(IORef (Map LLUUID IntSet.IntSet))
    -- Scene-feed LEG-2B mesh-residency pending map (OPENGIRL_READY_TEXPEND — the
    -- SAME flag as dlbTexPendingRef; one pending-feed feature, two classes tex+mesh):
    -- mesh UUID -> the set of avatar-root LIDs currently HELD because that part's
    -- MESH is not yet GPU-resident (recorded on the 'foldPartsReady' peekMesh==Nothing
    -- branch). 'pollMeshPendReady' (OpenGirl drain site) checks each UUID's residency
    -- via 'peekMesh' (the SAME probe the verdict uses) and, on RESIDENT, fans its
    -- rootLIDs into dlfReadyDirtyLids + drops the entry; the readiness pass prunes
    -- rootLIDs whose avatar departed the grouped set, alongside dlbTexPendingRef.
    -- Allocated (not borrowed); touched ONLY when the flag is on -> off-flag
    -- byte-identical.
  , dlbMeshPendingRef        :: !(IORef (Map LLUUID IntSet.IntSet))

    -- == Stage 2C per-object kept signal (dispatcher → loop body). Set True by a
    -- non-skinned dispatcher when it SKIP-emitted a committed+unchanged object
    -- (UpdateTransform only); reset to False at the top of each loop iteration.
    -- Allocated inside 'newDrawLoopBodyCtx' (not borrowed), like dlbAvatarGraceRef.
  , dlb2CKeptRef             :: !(IORef Bool)

    -- == Per-object draw-loop profiling accumulators (env OPENGIRL_DRAWLOOP_PROFILE,
    -- default OFF — diagnostic only). Accumulate QPC counts (NOT ms) across a
    -- 120-frame window; logged + reset every 120 frames. ZERO cost when the flag
    -- is off (every read/accumulate is guarded by 'dlfDrawLoopProfile'). Allocated
    -- inside 'newDrawLoopBodyCtx' (not borrowed), like dlb2CKeptRef.
  , dlbProfDispatchRef       :: !(IORef Int64)  -- ^ counts in dispatch (avatar/dispatchPrim call)
  , dlbProfSgAddRef          :: !(IORef Int64)  -- ^ counts in the per-object SG-add block
  , dlbProfTelemRef          :: !(IORef Int64)  -- ^ counts in the retained-telemetry block
  , dlbProfSelLODRef         :: !(IORef Int64)  -- ^ counts in selectLODBuffers (subset of dispatch)
    -- Perf-arc attribution buckets (2026-07-03), same flag + window:
  , dlbProfTopRef            :: !(IORef Int64)  -- ^ top-of-loop common work (before dispatch)
  , dlbProfReadyRef          :: !(IORef Int64)  -- ^ computeReadyAvatars pre-pass (once/frame)
  , dlbProfReadyGroupRef     :: !(IORef Int64)  -- ^ SPEC⑤ Phase-A grouping (incr only; legacy=0)
  , dlbProfReadyComputeRef   :: !(IORef Int64)  -- ^ SPEC⑤ per-part FFI/STM recompute (money bucket)
  , dlbProfReadyGraceRef     :: !(IORef Int64)  -- ^ SPEC⑤ grace/stick hysteresis pass
  , dlbProfMeshLookRef       :: !(IORef Int64)  -- ^ lookupMeshWithSnapshot (subset of dispatch)
  , dlbProfStubRef           :: !(IORef Int64)  -- ^ loop-delete rigged stub (subset of dispatch)

    -- == OVOID diagnostic counters.
  , dlbOvoidMeshTotalRef     :: !(IORef Int)
  , dlbOvoidMeshAwaitRef     :: !(IORef Int)
  , dlbOvoidMeshPeekJustRef  :: !(IORef Int)

    -- == Draw-cache state (read on cache-hit, written on cache-miss).
  , dlbDrawCacheCountRef     :: !(IORef Int)
  , dlbDrawCacheSkinnedRef   :: !(IORef Int)
  , dlbDrawCacheVisFPRef     :: !(IORef Word64)
  , dlbAngVelDcMapRef        :: !(IORef (Map Word32 [Int]))

    -- == STAGE 2 avatar load-gating (env OPENGIRL_AVATAR_LOAD_GATE). Cross-frame
    -- grace clock: avatar-root UUID -> first frame it was observed not-ready in
    -- the current not-ready streak. Lets a permanently-broken asset stop hiding
    -- an avatar after a grace window. Keyed by UUID (NOT localID) so a TP that
    -- reuses an old localID can't make a fresh avatar appear instantly-expired.
    -- Allocated inside 'newDrawLoopBodyCtx' (not borrowed); rebuilt each gated
    -- frame from only the currently-not-ready roots, so it stays bounded.
  , dlbAvatarGraceRef        :: !(IORef (Map LLUUID Int))
  -- BLINK fix: per-root frame# of the LAST fully-ready observation. A root that
  -- was complete keeps emitting for blinkHoldFrames after a transient part-drop
  -- (VRAM churn) instead of blinking out. Down-edge hysteresis ONLY — never
  -- releases an avatar that was not already proven complete (Hard Rule 1 safe).
  , dlbAvatarReadyStickRef   :: !(IORef (Map LLUUID Int))
  -- FULL-LOAD CLOUD SIGNAL (owner full-load bench fix, 2026-09-07): per-root
  -- "FULLY loaded" verdict = the grace pass's ready/stick outcome MINUS the grace
  -- fallback. 'readyMap' flips a grace-EXPIRED (still-untextured, mesh-resident)
  -- root to True so its body draws — a permanently-broken asset must not hide an
  -- avatar forever. This map retains the strict delivered-asset audit, including
  -- unresolved assets that cannot become drawable. The P0 cloud leaf also checks
  -- admitted/resident/committed body state before keeping a cloud. Same keyset as readyMap
  -- (both built by the grace pass's 'stepG' fold over 'rootReady'); it differs ONLY
  -- on grace-expired-but-not-ready roots. Written by 'computeReadyAvatars' grace
  -- pass, read by the cloud-placeholder leaf. Allocated inside 'newDrawLoopBodyCtx'
  -- (not borrowed), like dlbAvatarReadyStickRef.
  , dlbAvatarLoadedRef       :: !(IORef (Map Word32 Bool))

    -- == Crash-diagnostic state. Written by 'pokeDrawCrash' callback +
    -- 'pokePhase' callback. NEVER REMOVE.
  , dlbDrawCrashRef          :: !(IORef String)
  , dlbCrashPhasePtr         :: !(Ptr Int)

    -- == Stable buffer handles + material handles allocated once.
  , dlbPrimMat               :: !MaterialHandle

    -- == 'primMeshCache' lookup table (procedurally generated meshes by
    -- 'MeshType'). Built once in main from cube\/cylinder\/sphere\/
    -- prism\/torus buffer-handles; threaded here as a pure function.
  , dlbPrimMeshCache         :: !(MeshType -> (BufferHandle, BufferHandle, Word32, [FaceRange]))

    -- == 'allFacesSameTexture' helper (pure function, threaded as
    -- callback because it's defined in 'main' locally).
  , dlbAllFacesSameTexture   :: !([LLUUID] -> Int -> Bool)

    -- == 'pokePhase' \/ 'pokeDrawCrash' callbacks (defined in main,
    -- thread through). Carry crashPhasePtr + the crash_phase.bin view + drawCrashRef
    -- write sequencing.
  , dlbPokePhase             :: !(Int -> IO ())
  , dlbPokeDrawCrash         :: !(String -> Word32 -> String -> Int -> Int -> Int -> IO ())

    -- == 'perfLogH' (for [FREEZE-LOOP] line).
  , dlbPerfLogH              :: !Handle

    -- == QPC frequency (for ms conversion).
  , dlbFreq                  :: !Int64

    -- == OVOID diagnostic flag (OPENGIRL_OVOID_DIAG=1).
  , dlbOvoidDiagOn           :: !Bool
  }

-- | Construct a fresh 'DrawLoopBodyCtx'. All inputs are /borrowed/.
--
-- Wire order matches the corresponding allocations in @app\/OpenGirl.hs@
-- main.
newDrawLoopBodyCtx
  :: PaletteEngineCtx
  -> MeshCache
  -> IORef Int  -- diagDcTotal
  -> IORef Int  -- diagDcAvatar
  -> IORef Int  -- diagDcRigged
  -> IORef Int  -- diagDcStatic
  -> IORef Int  -- diagDcSculpt
  -> IORef Int  -- diagDcVol
  -> IORef (Map LLUUID AvatarDistortions)
  -> IORef (Set.Set LLUUID)  -- visibleThisFrame
  -> IORef Int  -- meshHiddenCount
  -> IORef Int  -- sculptCount
  -> IORef Int  -- paramCount
  -> IORef (Map VolumeParams (BufferHandle, BufferHandle, Word32, [FaceRange]))
  -> IORef Int  -- volFail
  -> IORef Int  -- volGenCount
  -> IORef Int  -- curSgSdcStart
  -> IORef Word32  -- curSgPaletteId
  -> IORef Word32  -- curSgAvatarLID
  -> IORef (Map (MeshBuffersH, LLUUID) Word32)
  -> IORef Bool    -- sgPopulated
  -> IORef Word64  -- sgLastGen
  -> IORef Int  -- ovoidMeshTotal
  -> IORef Int  -- ovoidMeshAwait
  -> IORef Int  -- ovoidMeshPeekJust
  -> IORef Int  -- drawCacheCount
  -> IORef Int  -- drawCacheSkinned
  -> IORef Word64  -- drawCacheVisFP
  -> IORef (Map Word32 [Int])  -- angVelDcMap
  -> IORef String  -- drawCrash
  -> Ptr Int       -- crashPhase
  -> MaterialHandle  -- primMat
  -> (MeshType -> (BufferHandle, BufferHandle, Word32, [FaceRange]))
  -> ([LLUUID] -> Int -> Bool)
  -> (Int -> IO ())
  -> (String -> Word32 -> String -> Int -> Int -> Int -> IO ())
  -> Handle  -- perfLogH
  -> Int64   -- freq
  -> Bool    -- ovoidDiagOn
  -> IO DrawLoopBodyCtx
newDrawLoopBodyCtx
  peCtx mc
  ddT ddA ddR ddSt ddSc ddV
  adRef vtfRef mhcRef scRef pcRef
  vcRef vfRef vgcRef
  csSdcRef csPalRef csAvRef sgPalRef sgPopRef sgLastGenRef
  otRef oaRef opRef
  dccRef dscRef dvfRef avMapRef
  dcrRef cpPtr
  pm pmCache afst
  pp pdc plH freq ovoidOn = do
    avatarGraceRef <- newIORef Map.empty   -- STAGE 2: cross-frame grace clock (not borrowed)
    avatarReadyStickRef <- newIORef Map.empty  -- BLINK fix: per-root last-fully-ready frame#
    avatarLoadedRef <- newIORef Map.empty   -- FULL-LOAD CLOUD: per-root fully-loaded (grace-fallback excluded)
    twoCKeptRef <- newIORef False           -- STAGE 2C: per-object kept signal (not borrowed)
    volPendingRef <- newIORef IntSet.empty  -- all-objects-load: stand-in lids pending real geometry
    avatarLodBiasRef <- newIORef Map.empty  -- crowd-pressure rigged LOD: avatar uuid -> dist bias
    sgAvatarPidRef <- newIORef Map.empty    -- split-retained: avatar uuid -> engine restW palette id
    avatarRestWPtrRef <- newIORef Map.empty -- #6 re-home: avatar uuid -> last registered restW ptr
    readyMapRef <- newIORef Map.empty       -- #6 re-home: persisted readyMap (root lid -> ready)
    readyCarryRef <- newIORef IntSet.empty  -- [OFFDUE-CARRY] FIX-1: off-due dirty part LIDs
    readyRootCacheRef <- newIORef Map.empty -- READY_INCR: per-root cached raw verdict (not borrowed)
    readyStatsRef <- newIORef emptyReadyStats  -- READY_INCR: [DLB-READY] telemetry accumulator
    -- lever #4: (prevSig, prevHadHeld, prevSigValid). hadHeld=True forces the first-frame
    -- run; valid=False because no sig has described a run yet (RUNG A).
    readySigRef      <- newIORef (0, True, False)
    readyHeldRef     <- newIORef False      -- lever #4: computeReadyAvatars hadHeld feed
    readySigStatsRef <- newIORef (0, 0, 0, 0)  -- lever #4: [READY-SIG] (skip,fire,cmp,mism)
    readySkipWhyRef  <- newIORef (0, 0, 0, 0, 0, 0)  -- RUNG A: [READY-SKIP-WHY] (full,held,cold,rearm,sig,skip)
    readyTexCovRef <- newIORef emptyReadyTexCov  -- LEG-1: [READYTEX-COVERAGE] accumulator (not borrowed)
    readyReasonRef <- newIORef Map.empty  -- LEG-1: miss-reason classifier last-held (mask,sig) map (not borrowed)
    readyBodyRef <- newIORef Map.empty    -- R9: last confirmed-rigged-body witness per visible root
    readyTombRef  <- newIORef Map.empty  -- LEG-1: reappear-classifier tombstones (mask,sig,prunedFrame) (not borrowed)
    texPendingRef  <- newIORef Map.empty  -- LEG-2: baked-tex UUID -> held-root-LID set (not borrowed)
    meshPendingRef <- newIORef Map.empty  -- LEG-2B: mesh UUID -> held-root-LID set, same flag (not borrowed)
    profDispatchRef <- newIORef 0           -- DRAWPROF: dispatch counts (not borrowed)
    profSgAddRef    <- newIORef 0           -- DRAWPROF: SG-add counts (not borrowed)
    profTelemRef    <- newIORef 0           -- DRAWPROF: telemetry counts (not borrowed)
    profSelLODRef   <- newIORef 0           -- DRAWPROF: selectLODBuffers counts (not borrowed)
    profTopRef      <- newIORef 0           -- DRAWPROF: top-of-loop common counts
    profReadyRef    <- newIORef 0           -- DRAWPROF: computeReadyAvatars counts
    profReadyGroupRef   <- newIORef 0       -- SPEC⑤: readiness Phase-A grouping counts
    profReadyComputeRef <- newIORef 0       -- SPEC⑤: readiness per-part recompute counts
    profReadyGraceRef   <- newIORef 0       -- SPEC⑤: readiness grace/stick counts
    profMeshLookRef <- newIORef 0           -- DRAWPROF: lookupMeshWithSnapshot counts
    profStubRef     <- newIORef 0           -- DRAWPROF: loop-delete rigged-stub counts
    pure $ DrawLoopBodyCtx
      { dlbPaletteEngineCtx = peCtx
      , dlbMeshCache        = mc
      , dlbDiagDcTotalRef   = ddT
      , dlbDiagDcAvatarRef  = ddA
      , dlbDiagDcRiggedRef  = ddR
      , dlbDiagDcStaticRef  = ddSt
      , dlbDiagDcSculptRef  = ddSc
      , dlbDiagDcVolRef     = ddV
      , dlbAvatarDistortionsRef = adRef
      , dlbVisibleThisFrameRef  = vtfRef
      , dlbMeshHiddenCountRef   = mhcRef
      , dlbSculptCountRef       = scRef
      , dlbParamCountRef        = pcRef
      , dlbVolCacheRef          = vcRef
      , dlbVolFailRef           = vfRef
      , dlbVolGenCountRef       = vgcRef
      , dlbCurSgSdcStartRef     = csSdcRef
      , dlbCurSgPaletteIdRef    = csPalRef
      , dlbCurSgAvatarLIDRef    = csAvRef
      , dlbSgPaletteIdCacheRef  = sgPalRef
      , dlbSgPopulatedRef       = sgPopRef
      , dlbSgLastGenRef         = sgLastGenRef
      , dlb2CKeptRef            = twoCKeptRef
      , dlbVolPendingRef        = volPendingRef
      , dlbAvatarLodBiasRef     = avatarLodBiasRef
      , dlbSgAvatarPidRef       = sgAvatarPidRef
      , dlbAvatarRestWPtrRef    = avatarRestWPtrRef
      , dlbReadyMapRef          = readyMapRef
      , dlbReadyCarryRef        = readyCarryRef
      , dlbReadyRootCacheRef    = readyRootCacheRef
      , dlbReadyStatsRef        = readyStatsRef
      , dlbReadySigRef          = readySigRef
      , dlbReadyHeldRef         = readyHeldRef
      , dlbReadySigStatsRef     = readySigStatsRef
      , dlbReadySkipWhyRef      = readySkipWhyRef
      , dlbReadyTexCovRef       = readyTexCovRef
      , dlbReadyReasonRef       = readyReasonRef
      , dlbReadyBodyRef         = readyBodyRef
      , dlbReadyTombRef         = readyTombRef
      , dlbTexPendingRef        = texPendingRef
      , dlbMeshPendingRef       = meshPendingRef
      , dlbProfDispatchRef      = profDispatchRef
      , dlbProfSgAddRef         = profSgAddRef
      , dlbProfTelemRef         = profTelemRef
      , dlbProfSelLODRef        = profSelLODRef
      , dlbProfTopRef           = profTopRef
      , dlbProfReadyRef         = profReadyRef
      , dlbProfReadyGroupRef    = profReadyGroupRef
      , dlbProfReadyComputeRef  = profReadyComputeRef
      , dlbProfReadyGraceRef    = profReadyGraceRef
      , dlbProfMeshLookRef      = profMeshLookRef
      , dlbProfStubRef          = profStubRef
      , dlbOvoidMeshTotalRef    = otRef
      , dlbOvoidMeshAwaitRef    = oaRef
      , dlbOvoidMeshPeekJustRef = opRef
      , dlbDrawCacheCountRef    = dccRef
      , dlbDrawCacheSkinnedRef  = dscRef
      , dlbDrawCacheVisFPRef    = dvfRef
      , dlbAngVelDcMapRef       = avMapRef
      , dlbAvatarGraceRef       = avatarGraceRef
      , dlbAvatarReadyStickRef  = avatarReadyStickRef
      , dlbAvatarLoadedRef      = avatarLoadedRef
      , dlbDrawCrashRef         = dcrRef
      , dlbCrashPhasePtr        = cpPtr
      , dlbPrimMat              = pm
      , dlbPrimMeshCache        = pmCache
      , dlbAllFacesSameTexture  = afst
      , dlbPokePhase            = pp
      , dlbPokeDrawCrash        = pdc
      , dlbPerfLogH             = plH
      , dlbFreq                 = freq
      , dlbOvoidDiagOn          = ovoidOn
      }
{-# INLINE newDrawLoopBodyCtx #-}

-- ---------------------------------------------------------------------------
-- DrawLoopFrameInputs — per-frame data threaded through the iterator
-- ---------------------------------------------------------------------------

-- | Per-frame inputs to 'runDrawLoopBody'. Built fresh each frame in
-- @app\/OpenGirl.hs@ from the visible-objects list + scene snapshots +
-- per-frame allocated bump pointers + the per-frame 'DrawEmitCtx'.
data DrawLoopFrameInputs = DrawLoopFrameInputs
  { -- | The per-frame 'DrawEmitCtx' built from peCtx + bump arrays +
    -- bump index pointers + per-frame angVelRecsRef + drawCrashRef.
    -- All emits route through this.
    dlfDrawEmitCtx        :: !DrawEmitCtx
    -- | The visible-objects list to iterate. Each element is
    -- @(SceneObject, modelMatrix, worldCenter, worldRadius)@.
  , dlfDrawLoopList       :: ![(SceneObject, (Float, Float, Float), Float)]
    -- | The avatars present this frame (for eye/eyelash sub-loop).
  , dlfAvatars            :: ![SceneObject]
    -- | The full visible list (post-frustum, used for [FREEZE-LOOP]
    -- diagnostic).
  , dlfVisible            :: ![(SceneObject, (Float, Float, Float), Float)]

    -- == Per-frame ptrs (allocated once per frame in main).
  , dlfDcIdxPtr           :: !(Ptr Int)
  , dlfSdcIdxPtr          :: !(Ptr Int)

    -- == Per-frame IORefs (allocated fresh each frame in main).
  , dlfUvMatRef           :: !(IORef (Map BS.ByteString MaterialHandle))
  , dlfUuidMatRef         :: !(IORef (Map BS.ByteString MaterialHandle))
  , dlfMatRef             :: !(IORef (Map TextureHandle MaterialHandle))
  , dlfPaletteTimeRef     :: !(IORef Int64)
  , dlfAngVelRecsRef      :: !(IORef [(Word32, Int)])

    -- == Per-frame snapshots.
  , dlfMeshSnapshot       :: !(Map LLUUID MeshBuffersH)
  , dlfGltfMatSnapshot    :: !(Map LLUUID GLTFMatEntry)
  , dlfFaceDataSnapshot   :: !(Map LLUUID ([LLUUID], [LLTextureEntry]))
  , dlfSculptSnap         :: !(Map (LLUUID, Word8) SculptBuffers)
  , dlfBakedMeshSizes     :: !(Map Int Int)

    -- == Per-frame scene maps.
  , dlfObjectsRaw         :: !(Map Word32 SceneObject)
  , dlfObjectsAngVel      :: !(Map Word32 SceneObject)
    -- SPEC#2: shared curGen-keyed LID→avatar-root snapshot (post-backfill; keys =
    -- every 'visible' LID). Read via 'lookupParent' at sites #1/#3/#4 instead of a
    -- per-site findAvatarParent walk. 'dlfParentIndexOn'=False ⇒ legacy per-site walk.
  , dlfParentIndex        :: !(Map Word32 (Maybe SceneObject))
  , dlfParentIndexOn      :: !Bool

    -- == Per-frame flags + scalars.
  , dlfFrameCount         :: !Int
  , dlfDrawCacheHit       :: !Bool
  , dlfSgWalking          :: !Bool
    -- | Stage 2B-step-2 (retained-draw): this frame took the STILL-camera
    -- pure-kept SKIP path (engine retains last rebuild's draws; only transforms
    -- updated; 'dlfDrawLoopList' is []). Treated like 'dlfSgWalking' for the
    -- count tally + the [HeadDiag] skip guard — the loop did NOT emit, so the
    -- bump-index peek would read 0 and collapse the cached count.
  , dlfRetainStill        :: !Bool
    -- | Stage 2C per-object incremental dispatch active this frame (env
    -- OPENGIRL_RETAINED_2C=1, also requires OPENGIRL_RETAINED_DRAW=1). When set,
    -- the per-object loop SKIPS the emit of each committed + fingerprint-unchanged
    -- non-skinned object (issuing 'rendererSceneUpdateTransform' instead) and
    -- Add/Removes only the delta; skinned objects stay engine-resident from the
    -- last full rebuild (held-avatar lane). 'dlfDrawLoopList' = 'visible' (the loop
    -- runs). Default OFF ⇒ binary byte-identical.
  , dlfRetained2C         :: !Bool
    -- | Stage 2C-v2 membership-diff incremental DISPATCHER active this frame
    -- (env OPENGIRL_RETAINED_2CV2=1). A DIFFERENT mechanism than 'dlfRetained2C':
    -- instead of a per-object fingerprint held-skip, the call site in
    -- @app\/OpenGirl.hs@ feeds 'dlfDrawLoopList' the frustum-ENTERED DELTA only
    -- (objects present this frame but not last frame); kept objects are NOT in
    -- the list so the engine retains their committed draws. Frustum-departed
    -- objects are Removed at the call site. Here it only affects three pre-pass
    -- decisions: readyMap/cloud are sourced from 'dlfVisible' (the full set) so a
    -- delta list does not starve the avatar gate; the mesh-head set is
    -- carried-forward (not wiped) so kept mesh-head avatars persist; and the
    -- count tally reads the cached committed total (the loop emitted only the
    -- delta). Default OFF ⇒ binary byte-identical.
  , dlfRetained2Cv2       :: !Bool
  , dlfSgMode             :: !Bool
  , dlfAvatarMoving       :: !Bool
    -- | Scene-graph Add gate for THIS frame — the ONE authority over whether
    -- the per-object loop commits its emits into the engine retained scene
    -- (rendererSceneAddMulti / AddSkinnedWithPalette / eye-lash adds). Computed
    -- at the call site (single choke point — do NOT re-derive from
    -- 'dlfAvatarMoving' here): stationary frames True (classic behavior);
    -- moving frames True only when the emitted set is safe to commit — a 2C-v2
    -- delta frame (engine addMulti REPLACES per-LID, so re-adds cannot
    -- double-draw) or an sgRebuilding frame (SceneClear ran first). Moving
    -- full-dispatch frames WITHOUT SceneClear (2C-v2 off) stay False: adding
    -- all visible without removing departed would accrete stale objects.
  , dlfSgAddEnabled       :: !Bool
  , dlfDiagOn             :: !Bool
  , dlfTpDiagFire         :: !Bool
  , dlfSettleNow          :: !Bool
  , dlfPrevGpuUploads     :: !Word32
  , dlfActualCamEng       :: !(Float, Float, Float)
  , dlfCurGen             :: !Word64
  , dlfVisFP              :: !Word64
  , dlfTPreLoop           :: !Int64

    -- == COMMIT-1 draw-loop incremental parity harness (read-only shadow
    -- validator, env OPENGIRL_DRAWLOOP_PARITY=1, default OFF — throwaway
    -- diagnostic scaffold). When 'dlfParityOn', the per-object SG-emit block
    -- PEEKS the already-emitted DrawCommand/SkinnedDrawCommand bytes (no
    -- behavior change) so 'runParityCheck' can simulate the future COMMIT-2
    -- incremental dispatch and HALT on any divergence + log 'keptEligible'
    -- (the real Stage-2 cheap-update-path ceiling). 'dlfParityCtx' carries the
    -- carried-forward shadow maps (allocated once in main). When OFF the
    -- harness's inner Maybe accumulators are Nothing → every capture is a cheap
    -- no-op and no engine calls are added. See Viewer.Frame.DrawLoopParity +
    -- memory/project_drawloop_commit1_spec_2026-05-30.md.
  , dlfParityCtx          :: !ParityCtx
  , dlfParityOn           :: !Bool

    -- == Stage-2 retained-draw incremental dispatcher (CPU-FPS arc). Stage 2A
    -- is TELEMETRY ONLY: when 'dlfRetainedOn' (env OPENGIRL_RETAINED_DRAW=1,
    -- default OFF), the per-object loop classifies each visible non-skinned
    -- object New/Changed/Departed/Kept against the carried shadow in
    -- 'dlfRetainedCtx' (reusing the proven 'objectMaterialFingerprint' + the
    -- emitted-buffer hash = the parity predicate) and logs the per-frame
    -- |New|+|Changed| budget on a walk/turn — the acceptance-critical number.
    -- NO FFI, NO skip-emit: the sgRebuilding full-rebuild still runs verbatim,
    -- so this is strictly additive + reversible. 'dlfPrevVisibleUploads' is the
    -- Stage-1 classified upload count (vs the raw 'dlfPrevGpuUploads'), so the
    -- telemetry can report the cheap-path count under both gates. See
    -- Viewer.Frame.RetainedDraw + the SPEC memo.
  , dlfRetainedCtx        :: !RetainedDrawCtx
  , dlfRetainedOn         :: !Bool
  , dlfPrevVisibleUploads :: !Word32

    -- == Incremental readiness (OPENGIRL_READY_INCR, default ON). The union of
    -- per-LID readiness-change signals already computed above the draw-loop call
    -- (uploadAffectedLids ∪ structuralDirtyLids ∪ evictDelta ∪ nrReadyLids ∪
    -- v2Delta ∪ volPendingLIDs). Built GATED at the call site
    -- (@if readyIncrEnabled then IntSet.unions [..] else IntSet.empty@) so the
    -- strict field forces to the cheap empty set with the flag off (F2 — no added
    -- work off-path). 'computeReadyAvatars' recomputes any root with a part LID in
    -- this set; a root with none may reuse its cached verdict.
    --
    -- ★ RUNG B: boxed in 'Lazily' so the record's WHNF match forces the BOX and not the
    -- union. Same expression, same value, forced by the consumers that read it — which
    -- run on due frames only, 1-in-16. See 'Lazily' for the measurement that picked this
    -- mechanism over "make it strict" and over "make it incremental".
  , dlfReadyDirtyLids     :: !(Lazily IntSet.IntSet)
    -- [OFFDUE-CARRY] FIX-1 (2026-11-25): the union of evictDelta, nrReadyLids and pendReadyLids,
    -- three of the seven dirty-union sources, each already forced every frame by OpenGirl's
    -- drawCacheFireMask. STRICT; empty on a cache-HIT frame; empty when readyIncrEnabled is off.
    -- On a not-due frame the readiness block appends it to dlbReadyCarryRef.
  , dlfReadyCarryLids     :: !IntSet.IntSet
    -- | OPENGIRL_READY_INCR (== 'readyIncrEnabled'); False ⇒ legacy full-scan.
  , dlfReadyIncr          :: !Bool
    -- | S3 (OPENGIRL_READY_PIPE): the SDB worker's precomputed Phase-A readiness
    -- grouping for THIS frame's bundle (rootLID -> 'ReadyGroupPre'), or 'Nothing' when
    -- no bundle drove the frame (frame 0 / epoch clear / DBUF off). When present AND
    -- 'readyPipeEnabled', 'computeReadyAvatars' reads it instead of re-folding the local
    -- grouping; the per-frame 'rgDirty' bit is derived fresh from 'dlfReadyDirtyLids'.
    -- 'Nothing' or flag-off ⇒ the local grouping runs (byte-identical).
  , dlfReadyGroupsPre     :: !(Maybe (Map Word32 ReadyGroupPre))

    -- == Per-object draw-loop profiling (env OPENGIRL_DRAWLOOP_PROFILE, default
    -- OFF — diagnostic only, NO behaviour change). When set, the per-object loop
    -- wraps the dispatch / SG-add / retained-telemetry / selectLODBuffers phases
    -- with QPC timers (accumulated into the dlbProf*Ref accumulators) and logs the
    -- per-120-frame split via a [DRAWPROF] line. When OFF every QPC read +
    -- accumulate is short-circuited (pure 0 / guarded 'when'), so the default
    -- build pays ZERO added cost.
  , dlfDrawLoopProfile    :: !Bool

    -- == Self-avatar identity + predicted body state.
  , dlfMyAgentID          :: !LLUUID
  , dlfOwnPredPos         :: !(Float, Float, Float)
  , dlfOwnBodyRot         :: !(Rot SL)
    -- [ROOTLIFT] This frame's root lift per avatar, metres ('Viewer.Avatar.RootLift'); absent = 0.
  , dlfAvatarRootDz       :: !(Map LLUUID Float)

    -- == Step 2 (don't-show-untextured gate, env OPENGIRL_HIDE_UNTEXTURED).
    -- When dlfHideUntextured, skip EMITTING a draw for an object until EVERY real
    -- texture it references is actually GPU-resident ('rendererLookupTexture' /=
    -- INVALID — the SAME strong post-upload signal the avatar gate uses) — avoids
    -- the gray/black-mesh look during load. dlfFailedTex = UUIDs that terminally
    -- FAILED (CEFailed): the failed-exemption so a 403/broken texture never hides
    -- the object forever (it shows untextured once the download gives up). NOTE the
    -- prior implementation keyed on snapshotResolvedTextures (CEUploaded = "cache
    -- finished downloading"), which fires BEFORE the engine GPU upload — the 1bf2b9b
    -- too-early trap — so non-avatar objects drew gray pre-upload. The mesh is still
    -- touched (kept protected); the existing prevGpuUploads draw-cache invalidation
    -- re-emits the object the frame its texture uploads.
  , dlfHideUntextured     :: !Bool
  , dlfFailedTex          :: !(Set.Set LLUUID)

    -- == STAGE 2 (avatar load-gating, env OPENGIRL_AVATAR_LOAD_GATE, default OFF).
    -- HOLD-FOR-ALL: when 'dlfGateRigged', an avatar's rigged body/clothing draws
    -- (and its avatar-parented static/sculpt/eye draws) are SKIPPED until EVERY
    -- one of that avatar's mesh parts is GPU-resident AND fully textured — so a
    -- TPing avatar never flashes a naked/partial body while clothes load. The
    -- self avatar is never gated. A grace window ('dlfCloudGraceFrames') bounds
    -- worst-case hiding so a broken asset can't hide an avatar forever. v1 HIDES
    -- held avatars (no cloud placeholder yet — strictly better than the
    -- untextured-blink; the cloud billboard is a follow-up increment). Re-emit is
    -- automatic: any new GPU upload invalidates the draw cache → the loop re-runs
    -- → readiness is re-evaluated → the frame the last part uploads, the avatar
    -- appears. touchMesh still runs for held parts (they stay protected + keep
    -- loading). Readiness uses 'rendererLookupTexture' (the post-UPLOAD signal),
    -- NOT CEUploaded (the too-early trap).
  , dlfGateRigged         :: !Bool
  , dlfCloudGraceFrames   :: !Int

    -- == ARC A1 (self = block zero, env OPENGIRL_SELF_BLOCK_ZERO, default OFF).
    -- When True, the self avatar is NO LONGER exempt from the load-gate: it is held
    -- (cloud/no-draw) until ALL its parts are GPU-resident + textured, exactly like
    -- any other avatar — so the user never sees their OWN avatar render bare/partial
    -- (the block-residency model's block 0). When False (default), self is exempt
    -- (legacy behaviour: self always draws, even partial). The grace window still
    -- bounds worst-case hiding. Self already loads first (distance-sorted downloads),
    -- so the held window is short.
  , dlfSelfBlockZero      :: !Bool

    -- == Avatar-clothing OCCLUSION CULLING (env OPENGIRL_OCCLUSION_CULL).
    -- Per body-part localID (= 'objLID' in the dispatcher): a FILTERED index buffer
    -- holding only the EXPOSED triangles, its per-submesh (firstIndex, indexCount)
    -- ranges (same submesh order), and the resident index count it was built against.
    -- When a body part is in this map, its rigged draw uses the filtered buffer (the
    -- per-triangle cull — drawn over the SAME resident vertex buffer 'mvb') instead of
    -- the full index buffer — but ONLY while the resident index count still matches
    -- (a reconciler LOD-swap since compute → fall back to the normal draw, never
    -- garbage geometry). Built per worn-set change by 'Viewer.Occlusion.AvatarOcclusion'.
    -- EMPTY when the feature is off → 'Map.lookup' misses → a pure no-op.
  , dlfOcclusionFiltered  :: !(Map Word32 (BufferHandle, [(Int, Int)], Word32))

    -- == EOD Path A1 per-slot DIFF oracle capture (OPENGIRL_DRAWBUILD_SHADOW).
    -- NON-PRODUCTION, additive. 'Nothing' (the default) ⇒ ZERO cost (one Maybe
    -- match per object, no read/insert). 'Just ref' on the mod-31 shadow frame
    -- ⇒ for each STATIC-MESH object (non-avatar, registered NON-rigged mesh) the
    -- non-skinned SG-add block reads back the just-emitted DrawCommand records
    -- from 'deDcArray' over [sgStartDcIdx, sgEndDcIdx) and inserts them keyed by
    -- @objLID*256 + slot@ (slot = idx - sgStartDcIdx, matching the C++ shadow
    -- key + DrawLoopBody.hs:1121). The OpenGirl.hs shadow site then diffs this
    -- map vs the C++ readback ('engine_drawbuild_a1_get') per slot. Excludes
    -- prims/sculpts/rigged/avatars so the D1-D3 material lanes don't pollute the
    -- diff. Read-only on the production draw (peeks already-poked bytes).
  , dlfDrawbuildShadowCap :: !(Maybe (IORef (Map Word64 DrawCommand)))

    -- == Scene-graph rebuild flag (drives the sgRebuilding logic that
    -- runs BEFORE 'runDrawLoopBody' but whose result is passed in).
    -- (Kept here because the actual 'rendererSceneClear' + 'writeIORef
    -- sgPopulatedRef False' happen at the call site; this field is
    -- /not/ read inside 'runDrawLoopBody' — it is reserved for future
    -- coupling if the call-site logic moves in.)

    -- == FPS mouselook self-avatar hide (F4). When True, the LOCAL avatar (the
    -- user's own body, attachments, and system eyes) is NOT emitted, so it never
    -- blocks the first-person view. Identified by root/parent UUID == dlfMyAgentID
    -- (the SAME self test the position/rotation overrides use). Only the SELF
    -- avatar is affected; other people's avatars render normally. Default False
    -- (mouselook off) => byte-identical to the pre-feature emit.
  , dlfHideSelfAvatar     :: !Bool
  }

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Run the outer draw-loop body. Iterates the visible-objects list,
-- emits draws per object via the Wave-2 'DrawEmit' helpers + the three
-- Wave-2-deferred helpers absorbed into the rigged/volumetric
-- dispatchers, runs the eye/eyelash sub-loop per avatar, then tallies
-- + caches draw counts.
--
-- Returns @(drawCount, skinnedDrawCount, tPostLoop)@. The original inline
-- body at @app\/OpenGirl.hs:6210@ returned the count pair but left
-- @tPostLoop@ in main's scope for the spike-detection log line. Post-Wave-5
-- @tPostLoop@ is captured inside this function (just after the main loop,
-- before the eye/lash sub-loop), so we expose it so main's diagnostic log
-- at app/OpenGirl.hs:6934-6935 still works.
runDrawLoopBody
  :: DrawLoopBodyCtx
  -> DrawLoopFrameInputs
  -> IO (Int, Int, Int64, Int, Int)  -- M13: + final (dcIdx, sdcIdx) captured pre-free
runDrawLoopBody dlbCtx@DrawLoopBodyCtx{..} dlfInp@DrawLoopFrameInputs{..} = do
  -- [DLBBRK] whole-function bracket -- FIRST statement, so it covers the same span the
  -- PerfTrace dlbLoopMs column covers (modulo the FFI call boundary).
  dlbBrkT0 <- queryPerformanceCounter
  -- A2 Stage-b slice-1: arm the skinned-draw oracle for this frame IFF the
  -- (A1) shadow cap is active (OpenGirl gates that on the mod-31 shadow frame).
  -- Clears the per-frame SDC capture map. Off-frame => g_skinShadowArmed False =>
  -- every A2 capture+register call is a single-bool no-op (byte-identical).
  case dlfDrawbuildShadowCap of
    Just _  -> do writeIORef g_skinShadowArmed True
                  writeIORef g_skinRecCapRef Map.empty
    Nothing -> writeIORef g_skinShadowArmed False
  -- Skinned C++ build (engine_build_skinned_draws_add_to_graph) is UNCONDITIONAL:
  -- on EVERY frame begin a fresh skin-input cycle + arm the production register so
  -- the rigged + eye/lash emits register their inputs, which the engine's skinned
  -- build consumes. On a cache-HIT frame the emit helpers run nothing (drawLoopList
  -- empty), so add-to-graph adds nothing and the committed skinned lists are retained.
  writeIORef g_skinProdArmed True
  engineSkinInputBegin
  -- STAGE 2 avatar load-gating pre-pass: one scan to decide which avatar roots
  -- are fully loaded (HOLD-FOR-ALL). Empty (zero cost) when the gate is OFF; the
  -- per-object / eye gates short-circuit on 'dlfGateRigged' so an empty map is a
  -- pure no-op. Computed BEFORE the per-object loop because a forward part can
  -- gate an earlier-drawn part of the same avatar.
  -- The 'not (null dlfDrawLoopList)' guard is load-bearing: on draw-cache-hit /
  -- sgWalking frames dlfDrawLoopList is [] (app/OpenGirl.hs), and running the
  -- pre-pass on an empty list would WIPE the cross-frame grace clock — defeating
  -- the grace window in exactly the quiescent-scene case it exists for (a broken
  -- asset produces no uploads → ~30/31 frames are cache hits). Skipping the
  -- pre-pass leaves the grace clock intact; the gate sites are no-ops on those
  -- frames anyway (empty draw list + empty avatar sub-loop), so an empty readyMap
  -- is harmless.
  -- Stage 2C-v2: the gate-pre-pass must SEE every on-screen avatar, not just the
  -- frustum-ENTERED delta. When 2C-v2 is active, source the "scene is populated"
  -- guard from 'dlfVisible' (the full set) so readyMap/cloud still compute when the
  -- delta is empty but avatars are on-screen. Byte-identical off (== dlfDrawLoopList).
  -- [DLBSPLIT] dlArm closes: everything above is the arm/skin-begin/mesh-head block.
  dsArmEnd <- dsNow
  dsAcc dlsArm dlbBrkT0 dsArmEnd
  let gatePrePassPopulated = if dlfRetained2Cv2 then not (null dlfVisible)
                                                else not (null dlfDrawLoopList)
  readyMap <- if dlfGateRigged && gatePrePassPopulated
                then do
                  -- Perf-arc cadence (see 'readyRecomputeN'): recompute when due
                  -- by cadence, when an in-frustum upload completed last frame
                  -- (prompt avatar-reveal during load), or when the carried map
                  -- is empty (session/TP start); otherwise reuse the persisted
                  -- last-good map. Grace/blink clocks advance only on recompute
                  -- frames — expiry checks compare absolute frame numbers, so
                  -- the cadence only quantizes WHEN a flip is observed (≤N-1
                  -- frames), never the wall-clock math itself.
                  prevReady <- readIORef dlbReadyMapRef
                  -- Phase 5 (mod-60 stagger 2026-07-03): clean odd slot — off the
                  -- even eviction floor, never coincides with texStamp@1, collect
                  -- swap@59 or prune@31. Cadence semantics unchanged (absolute-frame
                  -- hysteresis; see block comment above).
                  let uploadDue = dlfPrevVisibleUploads > 0
                                  && readyUploadCadence /= 0
                                  && (readyUploadCadence <= 1
                                      || dlfFrameCount `mod` readyUploadCadence == 0)
                      due = readyRecomputeN <= 1
                            || dlfFrameCount `mod` readyRecomputeN == 5 `mod` readyRecomputeN
                            || uploadDue
                            || Map.null prevReady
                  -- [DLBSPLIT] dlRdyGate closes: the prevReady read + the cadence
                  -- decision. 'due' is a lazy let forced by the 'if' below, so its own
                  -- (nanosecond) arithmetic lands in whichever branch forces it.
                  dsGateEnd <- dsNow
                  dsAcc dlsRdyGate dsArmEnd dsGateEnd
                  if not due
                    then do
                      -- [OFFDUE-CARRY] FIX-1: a not-due frame builds a dirty set nothing reads, so
                      -- a part marked here was not seen and its root kept its cached verdict until
                      -- the fullMode rescan (rdholdA2: 21 of 21 HOLD down flips OFFDUE). Carry the
                      -- marks already forced every frame; the next due frame merges them.
                      unless (IntSet.null dlfReadyCarryLids) $
                        modifyIORef' dlbReadyCarryRef (IntSet.union dlfReadyCarryLids)
                      pure prevReady
                    else do
                      -- [OFFDUE-CARRY] merge + clear, once per due frame, before both readers of
                      -- the dirty set (computeReadyInputSig, computeReadyAvatars) take dlfInpR.
                      carryR <- readIORef dlbReadyCarryRef
                      unless (IntSet.null carryR) $ writeIORef dlbReadyCarryRef IntSet.empty
                      let dlfInpR
                            | IntSet.null carryR = dlfInp
                            | otherwise          = dlfInp { dlfReadyDirtyLids =
                                Lazily (IntSet.union carryR (unLazily dlfReadyDirtyLids)) }
                      -- drawLoop lever #4 (OPENGIRL_READY_SIG_GATE, default ON): the
                      -- readiness fold (Phase-A grouping + Phase-B reuse bookkeeping +
                      -- grace pass) still runs on EVERY due frame even when no fold
                      -- input changed. Change-gate it on a cheap sig over the fold
                      -- inputs: when the sig matches the previous run AND that run saw
                      -- NO held roots (the up-flip carve-out) AND this is not a
                      -- fullMode/forced-oracle frame, degrade the due frame into a
                      -- not-due-equivalent (reuse the persisted map, exactly as the
                      -- 'not due' path above — same no-grace-advance semantics).
                      let runReady = do
                            tRdy0 <- if dlfDrawLoopProfile then queryPerformanceCounter else pure 0
                            rm <- computeReadyAvatars dlbCtx dlfInpR
                            when dlfDrawLoopProfile $ do
                              tRdy1 <- queryPerformanceCounter
                              modifyIORef' dlbProfReadyRef (+ (tRdy1 - tRdy0))
                            pure rm
                      -- Gate is ACTIVE under V2 (the re-land, opt-in pre-merge) OR the legacy
                      -- GATE flag (kept for A/B: V2 off + GATE=1 = the held dirty-lane sig).
                      -- V2 off AND GATE off ⇒ byte-identical every-due-frame fold.
                      if not (readySigV2Enabled || readySigGateEnabled)
                        then do
                          -- [DLBSPLIT] dlRdyFold, gate-disabled path (every due frame).
                          dsF0 <- dsNow
                          rm <- runReady
                          dsF1 <- dsNow
                          dsAcc dlsRdyFold dsF0 dsF1
                          pure rm
                        else do
                          dsS0 <- dsNow
                          prevCache <- readIORef dlbReadyRootCacheRef
                          (prevSig, prevHadHeld, prevSigValid) <- readIORef dlbReadySigRef
                          let -- Mirror computeReadyAvatars' 'fullMode' EXACTLY so a
                              -- safety-net rescan / driftN oracle / cold cache is NEVER
                              -- skipped → those frames stay byte-identical to today.
                              fullByMode = (not readyUploadNarrowEnabled && dlfPrevVisibleUploads > 0)
                                        || Map.null prevCache
                                        || (dlfFrameCount `div` 8) `mod` 16 == 0
                              forcedOracle = dlfFrameCount `mod` readySigOracleN == 0
                              -- ★ RUNG A: the three O(1) vetoes, evaluated BEFORE the
                              -- O(visible) signature they used to sit behind. See
                              -- 'readySigOrderEnabled' for why this is a value-identical
                              -- change to 'wantSkip' and a 20 ms/due-tick change to the
                              -- work actually demanded.
                              cheapOK = not fullByMode
                                     && not prevHadHeld
                                     && not (Map.null prevReady)
                              -- Compute the sig ONLY when a skip is still reachable. Note
                              -- this deliberately does NOT also require 'prevSigValid':
                              -- computing the sig is what RE-ARMS the comparison basis
                              -- after an un-sigged fire, so gating on validity here would
                              -- wedge the gate permanently shut.
                              wantSig | readySigNegctl       = False
                                      | readySigOrderEnabled = cheapOK
                                      | otherwise            = True
                          -- [DLBSPLIT] dlRdySig. 'computeReadyInputSig' folds the WHOLE
                          -- of 'dlfVisible' (parent lookup + texture-ID fold + FNV-1a
                          -- per part) — MEASURED 20.0 ms per due tick, 15.1 % of the row
                          -- (_DLBSPLIT_RESULT_2026-08-17.md §1). The bracket now spans a
                          -- walk that ACTUALLY HAPPENED: on a frame where 'cheapOK' is
                          -- False there is no walk, and this leaf reads ~0 rather than 20.
                          --
                          -- ⚠ FORCING CAVEAT (declared in the dlbsplit prereg 3.5). This
                          -- bracket is closed by a force the instrument adds. It MOVES
                          -- cost between SIBLING leaves and never into or out of the
                          -- parent — the parent (dlbBrkT0..dlbBrkT1) is stamped outside
                          -- every added force and dlPreRest is computed by subtraction
                          -- from it, so the tiling bar is the proof. Under
                          -- 'readySigNegctl' the sig is NOT consumed, so the force is
                          -- suppressed there and that arm stays byte-identical.
                          mNewSig <- if wantSig
                                       then do let s = computeReadyInputSig dlfInpR
                                               s `seq` pure (Just s)
                                       else pure Nothing
                          dsS1 <- dsNow
                          dsAcc dlsRdySig dsS0 dsS1
                          -- The sig walk's input size, for the examined-vs-acted ratio.
                          -- Bumped only when the walk happened, so 'dlsVisN' keeps
                          -- meaning "objects the sig walked" after this rung.
                          when wantSig $ dsInc dlsNVis (length dlfVisible)
                          let sigEq = case mNewSig of
                                        Just s  -> s == prevSig
                                        Nothing -> False
                              wantSkip
                                | readySigNegctl       = not fullByMode && not (Map.null prevReady)
                                | readySigOrderEnabled = cheapOK && prevSigValid && sigEq
                                -- Pre-rung order, kept verbatim for the NEGCTL arm.
                                | otherwise            = sigEq && not prevHadHeld
                                                      && not (Map.null prevReady) && not fullByMode
                          -- ★ [READY-SKIP-WHY]: name the FIRST reason the skip was
                          -- refused, cheap-first. This is the instrument that separates
                          -- "the gate is mis-ordered" from "the signature is
                          -- over-sensitive" — 'skip=0, fire=240' is consistent with BOTH
                          -- and they have opposite fixes.
                          -- T2 (2026-10-27): the counter bumps in this module bang the old
                          -- fields, so at most one thunk per field is pending between prints
                          -- (modifyIORef' alone forces only the tuple).
                          unless readySigNegctl $ modifyIORef' dlbReadySkipWhyRef $
                            \(!wf, !wh, !wc, !wr, !wg, !wk) ->
                              if fullByMode            then (wf+1, wh, wc, wr, wg, wk)
                              else if prevHadHeld      then (wf, wh+1, wc, wr, wg, wk)
                              else if Map.null prevReady then (wf, wh, wc+1, wr, wg, wk)
                              else if not prevSigValid then (wf, wh, wc, wr+1, wg, wk)
                              else if not sigEq        then (wf, wh, wc, wr, wg+1, wk)
                              else                          (wf, wh, wc, wr, wg, wk+1)
                          if wantSkip && not forcedOracle
                            then do
                              modifyIORef' dlbReadySigStatsRef $ \(!sk,!fi,!cm,!mm) -> (sk+1,fi,cm,mm)
                              -- [DLBSPLIT] dlRdyRest, skip branch: 'wantSkip'\'s own
                              -- force (fullByMode / Map.null) + the stats bump.
                              dsK1 <- dsNow
                              dsAcc dlsRdyRest dsS1 dsK1
                              pure prevReady
                            else do
                              -- [DLBSPLIT] dlRdyRest first half: 'wantSkip'\'s force, paid
                              -- before either branch is entered.
                              dsF0 <- dsNow
                              dsAcc dlsRdyRest dsS1 dsF0
                              rm <- runReady
                              dsF1 <- dsNow
                              dsAcc dlsRdyFold dsF0 dsF1
                              hadHeld <- readIORef dlbReadyHeldRef
                              -- Forced [READY-SIG] compare: meaningful ONLY on a frame
                              -- the gate WOULD have skipped (wantSkip) — assert the
                              -- freshly-run fold == the map the skip would have reused.
                              -- mism MUST be 0 (NEGCTL pins the state → churn fires it).
                              when (forcedOracle && wantSkip) $ do
                                let mism = rm /= prevReady
                                modifyIORef' dlbReadySigStatsRef $ \(!sk,!fi,!cm,!mm) ->
                                  (sk, fi, cm+1, mm + if mism then 1 else 0)
                                when mism $ do
                                  let msg = "[READY-SIG] MISM f=" ++ show dlfFrameCount
                                            ++ " gate would have SKIPPED a changed map (UNSAFE)"
                                  putStrLn msg
                                  hPutStrLn stderr msg
                                  hFlush stdout
                                  hFlush stderr
                              modifyIORef' dlbReadySigStatsRef $ \(!sk,!fi,!cm,!mm) -> (sk,fi+1,cm,mm)
                              -- NEGCTL pins the sig-state so the gate keeps skipping →
                              -- liveness; normal path refreshes it for the next frame.
                              --
                              -- ★ RUNG A: a fire that never computed a sig CANNOT write
                              -- one, and must not leave the old one in place either — the
                              -- carried map ('prevReady') has just been replaced by a
                              -- fresh run, so a stale 'prevSig' would describe an OLDER
                              -- run than the map a future skip would reuse. Writing
                              -- validity False makes the next comparison refuse rather
                              -- than compare across that gap; the next sig computation
                              -- re-arms it. Strictly one-directional: this can only
                              -- REFUSE a skip, never take one the pre-rung gate refused.
                              unless readySigNegctl $ case mNewSig of
                                Just s  -> writeIORef dlbReadySigRef (s, hadHeld, True)
                                Nothing -> writeIORef dlbReadySigRef (prevSig, hadHeld, False)
                              -- [DLBSPLIT] dlRdyRest second half: the oracle compare +
                              -- the stats/sig write-backs.
                              dsK1 <- dsNow
                              dsAcc dlsRdyRest dsF1 dsK1
                              pure rm
                else pure Map.empty
  -- [DLBSPLIT] dlRehome opens. Everything the readiness block spent is now attributed
  -- across dlRdyGate/dlRdySig/dlRdyFold/dlRdyRest; anything it spent OUTSIDE those
  -- brackets (including the whole block on a not-populated frame) lands in dlPreRest.
  dsRehome0 <- dsNow
  -- #6 re-home: persist readyMap for the pid-mint pre-pass's TRUTHFUL gated
  -- feed (root localID → ready). Guard on gatePrePassPopulated so a cache-hit
  -- frame's empty map (computeReadyAvatars skipped) does NOT wipe the last-good
  -- map — same discipline as the cloud-placeholder set. computeReadyAvatars is
  -- STILL called exactly once (:1309) → no double grace-clock advance.
  when (dlfGateRigged && gatePrePassPopulated) $
    writeIORef dlbReadyMapRef readyMap
  -- DRAW-RECORD oracle (OPENGIRL_DRAWREC_ORACLE, ADDITIVE diagnostic, default OFF):
  -- on mod-31 forced-rebuild frames ONLY (cache-hit frames have an empty Haskell
  -- draw list, so the oracle's reference set would be empty), clear the engine +
  -- Haskell per-object accumulators at frame start. The rigged/static dispatchers
  -- then feed one record per LOD-selected emitted object, and 'drawRecOracleCompare'
  -- runs the Pass-A/Pass-B compare at frame end. No-op (zero engine calls) when the
  -- flag is off OR off a mod-31 frame.
  let drawRecGate = drawRecOracleEnabled && dlfFrameCount `mod` 31 == 0
  when drawRecGate drawRecOracleReset
  -- [DLBSPLIT] dlRehome closes / dlGateTel opens.
  dsTel0 <- dsNow
  dsAcc dlsRehome dsRehome0 dsTel0
  -- ★ [READYCACHE-AUDIT]: the held-root cache's own witness. driftN watches
  -- reuse-vs-truth on fullMode frames only (~1-in-128); this watches a rotating 1/16
  -- sample on EVERY due tick, so it covers the window between rescans. 'revealMiss' is
  -- the gate (⛔ invisible avatar, MUST be 0); 'staleShow' is the accepted
  -- device-lost-safe direction; 'heldReuse' is the attribution falsifier (0 => the
  -- mechanism did nothing and the zeros beside it prove nothing).
  --
  -- ⚠ FLUSHED ON ITS OWN CADENCE, DELIBERATELY. The first bluemoon ABBA printed this
  -- inside the '[AvatarGate]' block, which additionally requires
  -- @dlfGateRigged && gatePrePassPopulated@ — true on only 3-5 frames per leg, because
  -- a draw-cache-HIT frame has no pre-pass. The accumulator kept counting and the
  -- counters were RESET at each print, so everything after the last qualifying frame was
  -- silently discarded: a 3,000-frame leg reported 15 samples. An oracle that reports a
  -- fraction of its own evidence understates its own strength, and a gate must be read
  -- at full size. Same 120-frame period, no other precondition.
  when (readyCacheEnabled && TPH.telDue 120 4 dlfFrameCount) $ do
    (auSm, auRv, auSt, auHr) <- readIORef g_readyCacheAuditRef
    putStrLn $ "[READYCACHE-AUDIT] frame=" ++ show dlfFrameCount
      ++ " heldReuse=" ++ show auHr
      ++ " sampled=" ++ show auSm
      ++ " mismatches=" ++ show (auRv + auSt)
      ++ " revealMiss=" ++ show auRv
      ++ " staleShow=" ++ show auSt
      ++ " pollCap=" ++ show texPendPollCap
      ++ (if readyCachePoison then " NEGCTL-POISON" else "")
    hFlush stdout
    writeIORef g_readyCacheAuditRef (0, 0, 0, 0)
  -- Telemetry prints whenever the gate is ON (not gated on the hardcoded-False
  -- diagOn), so a first-gate run can SEE the hold engaging — e.g. a readiness bug
  -- that held everyone would show as held≈avatars. Once per 120 cache-miss frames.
  when (dlfGateRigged && gatePrePassPopulated
        && TPH.telDue 120 5 dlfFrameCount) $ do
    let total = Map.size readyMap
        rdy   = Map.size (Map.filter id readyMap)
    putStrLn $ "[AvatarGate] frame=" ++ show dlfFrameCount
      ++ " avatars=" ++ show total ++ " ready=" ++ show rdy
      ++ " held=" ++ show (total - rdy)
      ++ " grace=" ++ show dlfCloudGraceFrames
    -- Incremental-readiness telemetry: flush the window's [DLB-READY] counters
    -- (accumulated in 'computeReadyAvatars' on the incremental path only) then
    -- reset. Guarded by 'dlfReadyIncr' so the flag-off build prints nothing —
    -- steady-state logging cost is unchanged.
    when dlfReadyIncr $ do
      st <- readIORef dlbReadyStatsRef
      putStrLn $ "[DLB-READY] frame=" ++ show dlfFrameCount
        ++ " incrN=" ++ show (rsIncrN st) ++ " fullN=" ++ show (rsFullN st)
        ++ " checkedRoots=" ++ show (rsChecked st)
        ++ " reusedRoots=" ++ show (rsReused st)
        ++ " flips=" ++ show (rsFlips st)
        ++ " driftN=" ++ show (rsDrift st)
        -- READYCLOSE #3: the direction split. revealMiss is the ⛔ class; NEGCTL
        -- names how many due frames ran poisoned (0 on every shipping leg), so a
        -- "revealMiss=0" reading can be told apart from "revealMiss cannot fire".
        ++ " revealMiss=" ++ show (rsRevealMiss st)
        ++ " staleShow=" ++ show (rsStaleShow st)
        ++ " NEGCTL=" ++ show (rsPoisonN st)
        -- READYCLOSE #2 witness: exemption grants by class (0/0 = exemption inert).
        ++ " exempt[fail/dflt]=" ++ show (rsExFail st) ++ "/" ++ show (rsExDflt st)
      writeIORef dlbReadyStatsRef emptyReadyStats
      pure ()
    -- drawLoop lever #4 [READY-SIG]: skip/fire liveness + the skipRate falsifier
    -- (HIGH at settle; ~0 = over-sensitive sig / dead gate) + the forced-oracle
    -- cmp/mism safety assert (mism MUST be 0). Printed whenever the gate is active
    -- (V2 re-land, or the legacy GATE flag for A/B).
    when (readySigV2Enabled || readySigGateEnabled) $ do
      (sk, fi, cm, mm) <- readIORef dlbReadySigStatsRef
      let tot = sk + fi
          rate = if tot == 0 then 0 else (100 * sk) `div` tot :: Int
      putStrLn $ "[READY-SIG] frame=" ++ show dlfFrameCount
        ++ " skip=" ++ show sk ++ " fire=" ++ show fi
        ++ " skipRate=" ++ show rate ++ "%"
        ++ " cmp=" ++ show cm ++ " mism=" ++ show mm
        ++ (if readySigV2Enabled then " V2" else "")
        ++ (if readySigNegctl then " NEGCTL" else "")
      writeIORef dlbReadySigStatsRef (0, 0, 0, 0)
      -- ★ RUNG A [READY-SKIP-WHY]: WHY the skip was refused, cheap-first. Printed
      -- beside [READY-SIG] because 'skipRate=0%' on its own is ambiguous between a
      -- mis-ordered gate and an over-sensitive signature, and the two have opposite
      -- fixes. 'sigWalks' is the count of frames that actually paid the O(visible)
      -- fold — pre-rung it equalled the due-frame count by construction.
      (wf, wh, wc, wr, wg, wk) <- readIORef dlbReadySkipWhyRef
      let whyTot = wf + wh + wc + wr + wg + wk
          -- Under the rung the walk happens iff a cheap veto did NOT fire, i.e. on the
          -- rearm/sig/skip frames. With the rung OFF the walk happens on EVERY due
          -- frame regardless of which conjunct refused -- that is the defect.
          sigWalks = if readySigOrderEnabled then wr + wg + wk else whyTot
      putStrLn $ "[READY-SKIP-WHY] frame=" ++ show dlfFrameCount
        ++ " due=" ++ show whyTot
        ++ " full=" ++ show wf
        ++ " held=" ++ show wh
        ++ " cold=" ++ show wc
        ++ " rearm=" ++ show wr
        ++ " sig=" ++ show wg
        ++ " skip=" ++ show wk
        ++ " sigWalks=" ++ show sigWalks
        ++ " (first refusing conjunct, cheap-first; sigWalks = due frames that paid"
        ++ " the O(visible) fold)"
        ++ (if readySigOrderEnabled then " ORDER" else " ORDER-OFF")
      writeIORef dlbReadySkipWhyRef (0, 0, 0, 0, 0, 0)
    hFlush stdout
  -- [DLBSPLIT] dlGateTel closes / dlCloud opens. dlGateTel is the mod-120 block above:
  -- three putStrLn groups + an hFlush + two Map.size folds over readyMap, on the render
  -- thread. Its sibling in the eviction pass (tel120) was measured at ~26 ms per firing
  -- (_EVICTSPLIT_RESULT_2026-08-17.md 5.2), which is why it gets its own leaf here
  -- rather than being left inside a residual.
  dsCloud0 <- dsNow
  dsAcc dlsGateTel dsTel0 dsCloud0
  -- P0: the full delivered-asset audit can remain incomplete while a body
  -- is already drawn. Cloud presentation must follow the retained BODY commands,
  -- not that audit. The engine excludes system eyes/highlight twins and records
  -- only palette/buffer/index-ready attachment commands after its frame handoff.
  -- Its retained lists already survive cache reuse and revoke proof on removal;
  -- no separate Haskell latch may outlive the drawable geometry.
  when (cloudPlaceholderEnabled && dlfGateRigged && gatePrePassPopulated) $ do
    loadedMap <- readIORef dlbAvatarLoadedRef
    cloudDrawn <- if not cloudDrawnEnabled
      then pure IntSet.empty
      else do
        (drawnIds, _) <- rendererSceneSnapshotCommittedSkinnedBodyAvatarIds
        pure (IntSet.fromList (map fromIntegral drawnIds))
    -- [MUDDY P v2] avatars in the census's CLOUD-KEEP set (still owing body geometry or an own bake; see
    -- readCloudKeepAvatarIds) keep their cloud even with a body part committed (owner: the cloud stays until they
    -- load). Only meaningful when CLOUD_DRAWN retires clouds at all.
    -- [MUDDY P v3] (Envy 12-20 decision 2; contract: a cloud until all owed geometry + own bakes' first mip) the APPLIED
    -- set now also overrides loadedMap == Just True (hole 1, `cloudHeld` below). The census's 180 s no-progress timeout
    -- (avatar_wait.cpp kKeepTimeoutMs) still drops a stuck avatar from the set, so a dead asset cannot pin a cloud. The set
    -- is READ whenever CLOUD_DRAWN is on, also with CLOUD_UNTIL_LOADED=0 (MOCK-K), only so the per-frame witness below can
    -- show what an unapplied set leaves uncovered; [CLOUD-RETIRE] keeps printing the APPLIED set.
    cloudKeepRead <- if cloudDrawnEnabled
      then readCloudKeepAvatarIds
      else pure IntSet.empty
    let keepApplied = cloudDrawnEnabled && cloudUntilLoadedEnabled
        cloudKeep = if keepApplied then cloudKeepRead else IntSet.empty
    when (dlfFrameCount `mod` 120 == 0) $
      forM_ [ av | av <- dlfAvatars
                 , IntSet.member (fromIntegral (soLocalID av)) cloudDrawn
                 , Map.lookup (soLocalID av) loadedMap == Just False ] $ \av ->
        putStrLn $ "[CLOUD-RETIRE] f=" ++ show dlfFrameCount
                ++ " uuid=" ++ maskAvatarId (uuidToString (soFullID av))
                ++ " lid=" ++ show (soLocalID av)
                ++ " parent=" ++ show (soParentID av)
                ++ " committed_body=1 audit_complete=0"
                -- [MUDDY P v2] 1 = NOT retired: the census keeps this avatar (geometry / own bake owed), so its cloud stays
                ++ " cloudKeep=" ++ (if IntSet.member (fromIntegral (soLocalID av)) cloudKeep then "1" else "0")
    let (ppx, ppy, ppz) = dlfOwnPredPos
        -- Positions are SL world coords (Z-up); the engine particle system renders in
        -- engine space (Y-up), same as the camera — so convert with slToEnginePos, the
        -- exact swap the avatar draw path uses. Without it the clouds land ~1800m below
        -- the scene and never appear.
        cloudHeld av =
          let lid  = fromIntegral (soLocalID av)
              ld   = Map.lookup (soLocalID av) loadedMap
              kept = IntSet.member lid cloudKeep
          in (ld == Just False && (IntSet.notMember lid cloudDrawn || kept))   -- [MUDDY P v2]
             || (ld == Just True && kept)                                      -- [MUDDY P v3] hole 1 closed
             -- [MUDDY P v4] part 1: kept with NO loadedMap entry. Position = this dlfAvatars row (`held` below), as for every
             -- cloud. The read set is store-filtered (engine part 2, avatar_wait.cpp), so a departed kept lid is not held.
             -- PIN_RENDER (this leaf, hs-render); no new forcing (SceneObject fields strict, SceneTypes.hs:54).
             || (ld == Nothing && kept && cloudKeepNoEntryEnabled)
        selfOk av = dlfSelfBlockZero || soFullID av /= dlfMyAgentID
        heldRows = [ av | av <- dlfAvatars
                        , dlfSelfBlockZero || soFullID av /= dlfMyAgentID
                        , cloudHeld av ]
    -- [MUDDY P v5 KILLFILTER] (Envy 12-21; cause note 9d30743d) a server kill beats EVERY cloud path. dlfAvatars keeps a
    -- killed avatar's swept row until the next collect sweep (OpenGirl.hs `Nothing -> goAv (av:accRev)`), and clause 1 of
    -- cloudHeld (loadedMap Just False, not drawn) needs no keep set, so v4's keep-read guard could not stop that cloud
    -- (POS4: 8 ghost frames). Every non-self held row is now checked against the engine store by uuid + lid; a row whose
    -- avatar is gone loses its cloud this frame. Self is never filtered. The engine witnesses each drop and checks it
    -- (avatar_wait.cpp engine_cloud_held_filter); OPENGIRL_CLOUD_KILL_FILTER=0 keeps every row (the MOCK arm).
    -- PIN_RENDER (this leaf, hs-render): one FFI crossing; the mask is forced inside filterHeldPresent; no new forcing of
    -- SceneObject fields (strict, SceneTypes.hs:42-43).
    presentMask <- filterHeldPresent [ (soFullID av, soLocalID av) | av <- heldRows, soFullID av /= dlfMyAgentID ]
    let keepPresent _ [] = []
        keepPresent ms (av:rest)
          | soFullID av == dlfMyAgentID = av : keepPresent ms rest
          | otherwise = case ms of
              (m:ms') -> if m then av : keepPresent ms' rest else keepPresent ms' rest
              []      -> av : keepPresent [] rest          -- not reached: one mask entry per non-self row
        held = [ (soFullID av, slToEnginePos (px, py, pz))
               | av <- keepPresent presentMask heldRows
               , let isSelf = soFullID av == dlfMyAgentID
               , let px = if isSelf then ppx else soPosX av
                     py = if isSelf then ppy else soPosY av
                     pz = if isSelf then ppz else soPosZ av
               ]
    syncCloudPlaceholders held
    -- [MUDDY P v3] per-frame witnesses, print-only (no decision reads them), the same self filter as `held`.
    -- PIN_RENDER: inside the cloud block on hs-render; the three refs are touched nowhere else.
    --   keepOverridden = avatars held only by the v3 override (applied set, loadedMap == Just True); frames > 0 = hole 1
    --                    was real in v2 and v3 closes it; 0 = report
    --   keptNoCloud    = avatars in the READ set with no cloud this frame = the v3 per-frame P5 (MOCK-K: read, not
    --                    applied, so the mock must show it); noEntry = the kept ones with no loadedMap entry at all
    let keptNoCloudIds = [ soLocalID av | av <- dlfAvatars, selfOk av
                                        , IntSet.member (fromIntegral (soLocalID av)) cloudKeepRead
                                        , not (cloudHeld av) ]
        !ovrNow = length [ () | av <- dlfAvatars, selfOk av
                              , IntSet.member (fromIntegral (soLocalID av)) cloudKeep
                              , Map.lookup (soLocalID av) loadedMap == Just True ]
        !kncNow = length keptNoCloudIds
        !kncNoEntry = length [ () | lid <- keptNoCloudIds, Map.notMember lid loadedMap ]
    when (ovrNow > 0) $ modifyIORef' keepOvrFramesRef (+ 1)
    when (kncNow > 0) $ modifyIORef' keptNoCloudFramesRef (+ 1)
    modifyIORef' keptNoCloudMaxRef (max kncNow)
    when (dlfFrameCount `mod` 120 == 0) $ do
      ovrF <- readIORef keepOvrFramesRef
      kncF <- readIORef keptNoCloudFramesRef
      kncMax <- readIORef keptNoCloudMaxRef
      putStrLn $ "[CLOUD-KEEP-V3] f=" ++ show dlfFrameCount
              ++ " keepRead=" ++ show (IntSet.size cloudKeepRead)
              ++ " applied=" ++ (if keepApplied then "1" else "0")
              ++ " keepOverriddenNow=" ++ show ovrNow ++ " keepOverriddenFrames=" ++ show ovrF
              ++ " keptNoCloudNow=" ++ show kncNow ++ " keptNoCloudFrames=" ++ show kncF
              ++ " keptNoCloudMax=" ++ show kncMax ++ " noEntry=" ++ show kncNoEntry
              ++ " lids=" ++ show (take 4 keptNoCloudIds)
    -- [MUDDY P v4 WITNESS] H1 / H2 / H3 (refs at kniaFramesRef), print-only; the same self filter as `held` (selfOk).
    -- PIN_RENDER (this leaf, hs-render); reads only soLocalID / soFullID (strict fields) and the map spines this leaf
    -- already reads (loadedMap; dlfObjectsRaw by Map.member = spine only, as the lookups after this leaf do).
    tArr <- getMonotonicTimeNSec
    -- [D1 clock] the engine's frame counter now (existing FFI, renderer_get_engine_frame_count = a relaxed atomic load):
    -- printed beside f= (dlfFrameCount) on [CLOUD-KEEP-V4H] and [ARRIVAL-GAP]; the engine's [CLOUD-KEEP-V4] pairs its
    -- own f= (g_bdFrame) with the same counter (engFC=), so the reader maps the two frame clocks without assuming one.
    engF <- rendererGetEngineFrameCount
    let fNow     = dlfFrameCount
        allAvSet = IntSet.fromList [ fromIntegral (soLocalID av) | av <- dlfAvatars ]
        kniaSet  = cloudKeepRead `IntSet.difference` allAvSet
        !kniaNow = IntSet.size kniaSet
        inObj :: Int -> Bool
        inObj l  = Map.member (fromIntegral l) dlfObjectsRaw
        ldChar :: Int -> Char
        ldChar l = case Map.lookup (fromIntegral l) loadedMap of
                     Nothing    -> 'N'
                     Just False -> 'F'
                     Just True  -> 'T'
        b01 :: Bool -> String
        b01 b    = if b then "1" else "0"
        csv :: [String] -> String
        csv xs   = drop 1 (concatMap (',' :) xs)
    keptSince0 <- readIORef keptSinceRef
    let keptSince1 = IntMap.union (IntMap.restrictKeys keptSince0 cloudKeepRead)
                                  (IntMap.fromSet (const fNow) cloudKeepRead)
        sinceOf l  = IntMap.findWithDefault fNow l keptSince1
    writeIORef keptSinceRef $! keptSince1
    -- H1 keptNotInAvatars: frames > 0 + max on [CLOUD-KEEP-V4H]; one [CLOUD-KEEP-KNIA] row per run open / close.
    when (kniaNow > 0) $ modifyIORef' kniaFramesRef (+ 1)
    modifyIORef' kniaMaxRef (max kniaNow)
    kniaSince0 <- readIORef kniaSinceRef
    forM_ (IntSet.toList (kniaSet `IntSet.difference` IntMap.keysSet kniaSince0)) $ \l ->
      putStrLn $ "[CLOUD-KEEP-KNIA] f=" ++ show fNow ++ " lid=" ++ show l ++ " open=1 inObjRaw=" ++ b01 (inObj l)
              ++ " ld=" ++ [ldChar l] ++ " keptSinceF=" ++ show (sinceOf l)
    forM_ (IntMap.toList (IntMap.withoutKeys kniaSince0 kniaSet)) $ \(l, k0) ->
      putStrLn $ "[CLOUD-KEEP-KNIA] f=" ++ show fNow ++ " lid=" ++ show l ++ " open=0 sinceF=" ++ show k0
              ++ " frames=" ++ show (fNow - k0)
              ++ " how=" ++ (if IntSet.member l allAvSet then "avatars" else "unkept")
    writeIORef kniaSinceRef $! IntMap.union (IntMap.restrictKeys kniaSince0 kniaSet) (IntMap.fromSet (const fNow) kniaSet)
    -- H2 (ask (c)): every frame with keptNoCloud > 0 (the MOCK arm; 0 by construction with part 1 on), each lid as
    -- lid:ld(N/F/T):inObjRaw:inAvatars:keptSinceF, the kept lids not in dlfAvatars (inAvatars=0) appended.
    when (kncNow > 0) $
      putStrLn $ "[CLOUD-KEEP-LIDS] f=" ++ show fNow ++ " knc=" ++ show kncNow ++ " knia=" ++ show kniaNow
              ++ " lids=" ++ csv ([ show l ++ ":" ++ [ldChar l] ++ ":" ++ b01 (inObj l) ++ ":1:" ++ show (sinceOf l)
                                  | l <- map fromIntegral keptNoCloudIds ]
                               ++ [ show l ++ ":" ++ [ldChar l] ++ ":" ++ b01 (inObj l) ++ ":0:" ++ show (sinceOf l)
                                  | l <- IntSet.toList kniaSet ])
    -- H3 ARRIVAL GAP (cond 4, REPORT): per new arrival (a lid entering dlfAvatars, self filter as `held`), the frames and
    -- ms from f0 to its first cloud (held) or first draw (cloudDrawn), whichever is first; one [ARRIVAL-GAP] row then.
    -- An arrival that leaves dlfAvatars first prints via=gone. initial = f0 < 120 (before the first census). The
    -- distribution is the reader's job.
    pend0 <- readIORef arrivalPendRef
    done0 <- readIORef arrivalDoneRef
    let arrRows  = [ av | av <- dlfAvatars, selfOk av ]
        arrSet   = IntSet.fromList [ fromIntegral (soLocalID av) | av <- arrRows ]
        heldSet  = IntSet.fromList [ fromIntegral (soLocalID av) | av <- arrRows, cloudHeld av ]
        done1    = done0 `IntSet.intersection` arrSet
        newArr   = IntMap.fromList [ (l, ArrivalRec (soFullID av) fNow tArr (inObj l) (-1) (-1)
                                           (IntMap.findWithDefault fNow l kniaSince0))
                                   | av <- arrRows, let l = fromIntegral (soLocalID av)
                                   , not (IntSet.member l done1), not (IntMap.member l pend0) ]
        pendUpd l r = r { arKeepF = if arKeepF r < 0 && IntSet.member l cloudKeepRead then fNow else arKeepF r
                        , arLdF   = if arLdF r < 0 && Map.member (fromIntegral l) loadedMap then fNow else arLdF r }
        pend1    = IntMap.mapWithKey pendUpd (IntMap.union pend0 newArr)
        goneArr  = IntMap.withoutKeys pend1 arrSet
        (finArr, stillArr) = IntMap.partitionWithKey
                               (\l _ -> IntSet.member l heldSet || IntSet.member l cloudDrawn)
                               (IntMap.restrictKeys pend1 arrSet)
        arrLine l r via =
          "[ARRIVAL-GAP] f=" ++ show fNow ++ " uuid=" ++ maskAvatarId (uuidToString (arId r)) ++ " lid=" ++ show l
            ++ " f0=" ++ show (arF0 r) ++ " via=" ++ via ++ " frames=" ++ show (fNow - arF0 r)
            ++ " ms=" ++ show ((tArr - arT0 r) `div` 1000000)
            ++ " initial=" ++ b01 (arF0 r < 120) ++ " inObjRawF0=" ++ b01 (arObj r)
            ++ " keepF=" ++ show (arKeepF r) ++ " ldF=" ++ show (arLdF r)
            ++ " seenF=" ++ show (arSeenF r) ++ " preFrames=" ++ show (arF0 r - arSeenF r) ++ " engF=" ++ show engF
    forM_ (IntMap.toList finArr) $ \(l, r) ->
      putStrLn $ arrLine l r (case (IntSet.member l heldSet, IntSet.member l cloudDrawn) of
                                (True, True) -> "both"
                                (True, _)    -> "cloud"
                                _            -> "draw")
    forM_ (IntMap.toList goneArr) $ \(l, r) -> putStrLn (arrLine l r "gone")
    writeIORef arrivalPendRef $! stillArr
    writeIORef arrivalDoneRef $! IntSet.union done1 (IntMap.keysSet finArr)
    let !finN  = IntMap.size finArr
        !goneN = IntMap.size goneArr
        !initN = IntMap.size (IntMap.filter (\r -> arF0 r < 120) finArr)
    modifyIORef' arrivalStatsRef (\(!a, !g, !i) -> let !a' = a + finN; !g' = g + goneN; !i' = i + initN in (a', g', i'))
    when (dlfFrameCount `mod` 120 == 0) $ do
      kF <- readIORef kniaFramesRef
      kM <- readIORef kniaMaxRef
      (aN, aG, aI) <- readIORef arrivalStatsRef
      putStrLn $ "[CLOUD-KEEP-V4H] f=" ++ show fNow ++ " engF=" ++ show engF ++ " noEntryFix=" ++ b01 cloudKeepNoEntryEnabled
              ++ " keptNotInAvatarsNow=" ++ show kniaNow ++ " keptNotInAvatarsFrames=" ++ show kF
              ++ " keptNotInAvatarsMax=" ++ show kM ++ " kniaLids=" ++ csv (map show (IntSet.toList kniaSet))
              ++ " arrivals=" ++ show aN ++ " arrivalsGone=" ++ show aG ++ " arrivalsInitial=" ++ show aI
              ++ " arrivalsPending=" ++ show (IntMap.size stillArr)
    -- Presentation loading count, with the same self filter. The strict asset
    -- audit remains independently reported by AVATAR-CLOSURE and AVWAIT.
    let !cloudN  = length held
        !totalAv = length [ () | av <- dlfAvatars
                               , dlfSelfBlockZero || soFullID av /= dlfMyAgentID ]
    recordCloudLoadState cloudN totalAv
    when (dlfFrameCount `mod` 30 == 0) $ do
      putStrLn $ "[LOADSTATE] f=" ++ show dlfFrameCount
              ++ " cloud=" ++ show cloudN
              ++ " loaded=" ++ show (max 0 (totalAv - cloudN))
              ++ " total=" ++ show totalAv
      hFlush stdout
  when (cloudDrawnEnabled && cloudPlaceholderEnabled && dlfGateRigged
        && not gatePrePassPopulated && null dlfAvatars) $ do
    syncCloudPlaceholders []
    recordCloudLoadState 0 0
  -- [DLBSPLIT] dlCloud closes. ★ This leaf is also the pre phase's LAZY-FORCE SINK:
  -- 'Map.lookup (soLocalID av) readyMap' is the first consumer of the map
  -- 'computeReadyAvatars' returned, so any unforced spine/values are paid HERE and not
  -- in dlRdyFold. That is deliberate and is the prereg's second named suspect — the map
  -- is NOT force-primed by the instrument, because forcing entries no consumer would
  -- have demanded would be a mechanism change rather than a measurement.
  dsCloud1 <- dsNow
  dsAcc dlsCloud dsCloud0 dsCloud1
  -- Stage 2B-step-1 (§3.4): clear this frame's recorded PRE-emit block map +
  -- per-frame [PREEMIT-DIFF] line budget before the loop, so a stale previous
  -- frame's block list can never be matched against this frame's emit.
  when dlfRetainedOn $ resetPreEmitFrame dlfRetainedCtx
  -- [DLBBRK] pre-phase closes / loop opens. The counters are read from state the loop
  -- already maintains (dlbDiagDcTotalRef is incremented unconditionally per object; the
  -- dc/sdc indices are the engine's own emit cursors), so the object and draw counts cost
  -- four peeks and no traversal -- 'length dlfDrawLoopList' would be an O(n) walk.
  dlbBrkT1  <- queryPerformanceCounter
  dlbBrkObj0 <- readIORef dlbDiagDcTotalRef
  dlbBrkDc0  <- peek dlfDcIdxPtr
  dlbBrkSdc0 <- peek dlfSdcIdxPtr
  -- [DLBSPLIT] dlPreRest = the pre span MINUS the eight named pre leaves. A residual
  -- leaf by construction, so the pre phase tiles EXACTLY and any unbracketed pre work
  -- is visible as a number rather than lost into the parent.
  dsSetResid dlsPreRest (dlbBrkT1 - dlbBrkT0)
             [dlsArm, dlsRdyGate, dlsRdySig, dlsRdyFold, dlsRdyRest, dlsRehome, dlsGateTel, dlsCloud]
  forM_ dlfDrawLoopList $ \entry@(so, (wcx,wcy,wcz), wr) -> do
   -- [DLBSPLIT] the five per-object stamp points are [DRAWPROF]'s own; this instrument
   -- ARMS them (dsNowP) instead of duplicating them, so an object costs five QPC reads
   -- total under either flag, not ten under both.
   tTop <- dsNowP dlfDrawLoopProfile
   modifyIORef' dlbDiagDcTotalRef (+1)
   -- Per-object crash marker.
   let objLID = soLocalID so
       objMeshStr = case soMeshID so of
         Just mid -> take 8 (uuidToString mid)
         Nothing  -> "no-mesh"
       -- objHoverHash moved to local computes in dispatchFoliage / dispatchRigged
       -- (the only live consumers post item-5); prims/static meshes no longer pay it.
       -- C7 fix (Wave A): depth cap guards against a cyclic/self soParentID
       -- chain from untrusted UDP that previously hung the render thread.
       objHasAngVel = go (64 :: Int) so
         where go 0 _ = False
               go n obj
                 | soAngVelX obj /= 0 || soAngVelY obj /= 0 || soAngVelZ obj /= 0 = True
                 | soParentID obj == 0 = False
                 | otherwise = case Map.lookup (soParentID obj) dlfObjectsRaw of
                     Just parent -> go (n - 1) parent
                     Nothing     -> False
   sgStartDcIdx <- peek dlfDcIdxPtr
   -- Stage 2C: reset the per-object kept signal before this object's dispatch.
   when dlfRetained2C $ writeIORef dlb2CKeptRef False
   do curSDC <- peek dlfSdcIdxPtr
      dlbPokeDrawCrash "OBJ" objLID objMeshStr 0 sgStartDcIdx curSDC
   -- [DRAWPROF] profiled dispatch (zero-cost when dlfDrawLoopProfile off).
   tA <- dsNowP dlfDrawLoopProfile
   when dlfDrawLoopProfile $ modifyIORef' dlbProfTopRef (+ (tA - tTop))
   dsAcc dlsObjTop tTop tA
   -- [DLBSPLIT] the dispatch branch returns its own leaf slot so the tA..tB span is
   -- bucketed by MECHANISM (dispatch vs do-nothing) rather than pooled. The two
   -- do-nothing branches -- Stage-2C retained avatars and the rigged-only skip filter --
   -- are what make the examined-vs-acted ratio computable for this row.
   (dsCls, soUsed) <-
     if soPCode so == llPcodeAvatar
       then if dlfRetained2C
              -- Stage 2C: avatars stay engine-resident from the last full rebuild
              -- (held-avatar lane). Sync the skinned-start ref so no spurious
              -- AddSkinned fires; emit nothing. Their transforms update via the
              -- sgWalking-style poke block in app/OpenGirl.hs.
              then do
                when (dlfSgMode && dlfSgAddEnabled) $
                  peek dlfSdcIdxPtr >>= writeIORef dlbCurSgSdcStartRef
                dsInc dlsNAvRet 1
                pure (dlsAvRet, so)
              else do
                dispatchAvatar
                dsInc dlsNAv 1
                pure (dlsAvDisp, so)
       -- MERGE (merge-candidate-1): dj-panel's legacy-foliage billboard branch runs FIRST
       -- (pcode 0xFF/0x5F → procedural crossed-quad, a Haskell-only feature the C++ path
       -- does not emit), routed to its own dispatchFoliage; everything else falls through
       -- to the rigged-only skip-filter + dispatchPrim.
       else if isLegacyFoliage (soPCode so)
         then do
           soHyd <- hydrateForDraw so
           dispatchFoliage soHyd (wcx,wcy,wcz) wr objLID objMeshStr objHasAngVel
           dsInc dlsNFol 1
           pure (dlsFol, soHyd)
         else do
           -- Rigged-only filter (Ship-of-Theseus draw-loop removal, 2026-06-28): a KNOWN
           -- non-rigged MESH (cached LID->meshID still matches) SKIPS dispatchPrim entirely —
           -- its emit is C++-owned (NRRETAIN) and its residency is the MeshEviction
           -- frustum-query batch touch, so lookupMeshWithSnapshot + the per-object lets are
           -- pure waste (the sg-add block below no-ops). PRIMS/SCULPTS (soMeshID=Nothing)
           -- ALWAYS run dispatchPrim: that path runs ensureVolumeCached (no-op once cached)
           -- + the prim-fallback geometry the C++ build needs for EXACT prim volume (the
           -- cobblestone fix) — skipping it = the too-low unit cube.
           skipNR <- case soMeshID so of
             Nothing  -> pure False
             Just mid -> do
               cm <- readIORef g_nonRiggedClassRef
               pure (Map.lookup objLID cm == Just mid)
           if skipNR
             then do
               dsInc dlsNSkip 1
               -- known non-rigged: skip (total already counted; sg-add no-ops)
               pure (dlsSkipNR, so)
             else do
               -- RIGLEAN (draw-loop rung 1): resolve the mesh handle FIRST -- the SAME
               -- 'lookupMeshWithSnapshot' dispatchPrim makes, handed down as 'preMb' so
               -- there is still exactly ONE cache lookup per object -- and, for a RIGGED
               -- handle under the production stub arm, take the lean stub: no
               -- hydrateForDraw, no dispatchPrim prologue. Everything else (non-rigged
               -- first sightings, non-resident meshes, prims/sculpts, fallback objects,
               -- diagnostic arms) is the legacy path below, byte-identical.
               let rigLeanArmed = rigLeanEnabled && loopDeleteEnabled && not skinOwnShadowEnabled
                                  && not dlbOvoidDiagOn && isNothing dlfDrawbuildShadowCap
               preMb <- case soMeshID so of
                 Just mid | rigLeanArmed ->
                   if dlfDrawLoopProfile
                     then do
                       tMl0 <- queryPerformanceCounter
                       mb <- lookupMeshWithSnapshot dlbMeshCache dlfMeshSnapshot mid
                       tMl1 <- queryPerformanceCounter
                       modifyIORef' dlbProfMeshLookRef (+ (tMl1 - tMl0))
                       pure (Just mb)
                     else Just <$> lookupMeshWithSnapshot dlbMeshCache dlfMeshSnapshot mid
                 _ -> pure Nothing
               leanTaken <- case (preMb, soMeshID so) of
                 (Just (Just h), Just mid) -> do
                   rigged <- mbGetIsRigged h
                   if rigged then dispatchRiggedLean so mid h objLID readyMap else pure False
                 _ -> pure False
               if leanTaken
                 then do
                   dsInc dlsNPrim 1
                   -- un-hydrated record handed back: the post-dispatch fingerprint consumers
                   -- run only when draw commands were emitted; the stub emits none.
                   pure (dlsPrim, so)
                 else do
                   -- [PRIMSKIP] class 3: a prim/sculpt visit that is a pure no-op skips
                   -- hydrateForDraw + dispatchPrim (see primSkipOracleOn). Arms as RIGLEAN's
                   -- production stub does; disarmed on the oracle frame. A MISS keeps the
                   -- legacy path (volume generation + the cobblestone fallback).
                   let primRow = isNothing (soMeshID so)
                       primOracleRow = primRow && primSkipOracleOn
                                       && dlfFrameCount `mod` primSkipOracleEvery == primSkipOraclePhase
                       primSkipArmed = primRow && loopDeleteEnabled && not skinOwnShadowEnabled
                                       && not dlbOvoidDiagOn && isNothing dlfDrawbuildShadowCap
                   vcPS <- if primRow then readIORef dlbVolCacheRef else pure Map.empty
                   -- Sculpt first: the legacy sculpt visit never forces soVolume, nor does this.
                   let !predSkip = primRow && (soIsSculpt so || Map.member (soVolume so) vcPS)
                   if primSkipArmed && predSkip && not primOracleRow
                     then do
                       -- The legacy visit's effects, legacy order: dispatchPrim's dcdAttempted,
                       -- the Nothing branch's dcdStatic + sculpt counter, then
                       -- lampProbeGen + ensureVolumeCached's HIT (dlsNWstVol + pending delete).
                       modifyIORef' dcdAttemptedRef (+1)
                       modifyIORef' dcdStaticRef (+1)
                       if soIsSculpt so
                         then dsInc dlsNWstSculpt 1
                         else do
                           lampProbeGen objLID (wcx, wcy, wcz) (soVolume so) True
                           dsInc dlsNWstVol 1
                           when volPendingRedispatchOn $
                             modifyIORef' dlbVolPendingRef (IntSet.delete (fromIntegral objLID))
                       dsInc dlsNPrim 1
                       -- un-hydrated record handed back, as the RIGLEAN stub does: no draw.
                       pure (dlsPrim, so)
                     else do
                       psPre <- if primOracleRow
                                  then primSkipSnap dlfDcIdxPtr dlfSdcIdxPtr dlbVolPendingRef (Map.size vcPS)
                                  else pure (PrimSkipSnap [] 0 0 0 0 IntSet.empty 0)
                       -- PRIMSPLIT rung 0b: bracket the per-object hydrate (dlsPrimHyd).
                       tH0 <- dsNow
                       soHyd <- hydrateForDraw so
                       tH1 <- dsNow
                       dsAcc dlsPrimHyd tH0 tH1
                       dispatchPrim soHyd (wcx,wcy,wcz) wr objLID objMeshStr objHasAngVel sgStartDcIdx readyMap preMb
                       when primOracleRow $ do
                         vcPost <- readIORef dlbVolCacheRef
                         psPost <- primSkipSnap dlfDcIdxPtr dlfSdcIdxPtr dlbVolPendingRef (Map.size vcPost)
                         primSkipCheck dlfFrameCount objLID (soIsSculpt so) predSkip psPre psPost
                       dsInc dlsNPrim 1
                       pure (dlsPrim, soHyd)
   tB <- dsNowP dlfDrawLoopProfile
   when dlfDrawLoopProfile $ modifyIORef' dlbProfDispatchRef (+ (tB - tA))
   dsAcc dsCls tA tB
   -- Scene graph Phase 3+4 add (per-object, after dispatch).
   when (dlfSgMode && dlfSgAddEnabled) $ do
     -- Non-skinned draws.
     sgEndDcIdx <- peek dlfDcIdxPtr
     let sgDcCount = sgEndDcIdx - sgStartDcIdx
     when (sgDcCount > 0) $ do
       let sgPtr = deDcArray dlfDrawEmitCtx `plusPtr` (sgStartDcIdx * 128)
       _ <- rendererSceneAddMulti objLID (castPtr sgPtr) (fromIntegral sgDcCount)
       -- COMMIT-1 parity harness (read-only): PEEK the just-emitted
       -- DrawCommand bytes [sgStartDcIdx, sgEndDcIdx) + record this object's
       -- material+tier fingerprint. No-op when OPENGIRL_DRAWLOOP_PARITY is off.
       when dlfParityOn $ do
         recordNonSkinnedEmit dlfParityCtx (castPtr (deDcArray dlfDrawEmitCtx))
                              objLID sgStartDcIdx sgEndDcIdx
         let (pcamx, pcamy, pcamz) = dlfActualCamEng
             pdx = wcx - pcamx; pdy = wcy - pcamy; pdz = wcz - pcamz
             pDistSq = pdx*pdx + pdy*pdy + pdz*pdz
             pr  = max 0.5 wr
             pr2 = pr * pr
             -- Tier band MUST match the visFP fold (app/OpenGirl.hs:4956-4960)
             -- so a band crossing flips the fingerprint exactly as the draw
             -- cache sees it (forces an AddMulti, not a stale updateTransform).
             lodTier :: Word64
             lodTier | pDistSq < pr2 *   68.89 = 0
                     | pDistSq < pr2 * 1108.89 = 1
                     | pDistSq < pr2 * 4448.89 = 2
                     | otherwise               = 3
             fp = objectMaterialFingerprint (soGLTFOverrides soUsed) (soRenderMaterials soUsed)
                                            (soTextureIDs soUsed) lodTier
         recordObjectFingerprint dlfParityCtx objLID fp
       -- [DRAWREC-A1DIFF] capture remnant — DEFUNCT (dead-marked 2026-07-10).
       -- This fills drawbuildShadowCap for the [DRAWREC-A1DIFF] / [NRDRAW-A3DIFF]
       -- per-slot diffs. Those oracles are DEAD: this capture NEVER FILLS in
       -- production because the Haskell non-rigged emit it hooked was deleted in the
       -- 07-01 loop-delete arc (known non-rigged meshes hit `skipNR -> pure ()` above,
       -- sgDcCount==0), so the diffs saw matched=0/cppOnly=all on every sample. The
       -- permanent replacement is the engine-internal [NRDRIFT] oracle
       -- (engine_nrdrift_check, engine/draw_builder.cpp; OPENGIRL_NRDRIFT_EVERY),
       -- which diffs an engine full-rebuild vs the live retained _objects set with NO
       -- Haskell-side capture. Left physically here (inert: dlfDrawbuildShadowCap is
       -- Nothing unless the opt-in OPENGIRL_DRAWBUILD_SHADOW / _NRDRAW_SHADOW flags are
       -- set) so the still-flagged [NRDRAW-A3DIFF] block is undisturbed.
       -- --- original (defunct) capture doc ---
       -- 'Nothing' (default) ⇒ no read/insert. 'Just ref' on the mod-31 shadow
       -- frame ⇒ capture EVERY non-skinned draw this object emitted whose lane the
       -- C++ shadow build ALSO covers. slot = idx - sgStartDcIdx matches the C++
       -- per-object g_a1CurSlot. Read-only on production bytes.
       case dlfDrawbuildShadowCap of
         Just capRef
           | maybe True (`Map.member` dlfMeshSnapshot) (soMeshID so)
           -> do
                -- A1 step-3: this object's canonical material keys in EMIT order
                -- (the list is prepended in getMaterialForFace'', so reverse). One
                -- key per emitted visible face == one slot by construction; pad
                -- with 0 defensively so a count drift surfaces as a matKey diff.
                matKeys <- reverse <$> readIORef g_matKeyEmitRef
                forM_ (zip [sgStartDcIdx .. sgEndDcIdx - 1] (matKeys ++ repeat 0)) $ \(idx, mk) -> do
                  dc <- peekElemOff (deDcArray dlfDrawEmitCtx) idx
                  let slot = idx - sgStartDcIdx
                      key  = fromIntegral objLID * 256 + fromIntegral slot :: Word64
                  modifyIORef' capRef (Map.insert key dc)
                  modifyIORef' g_matKeyCapRef (Map.insert key mk)
                  -- A3 stage-b NRDRAW: capture this object's picking hash per slot
                  -- (constant per object; per-slot keeps the diff 1:1 with the C++
                  -- a1HoverHash). Computed locally here (the per-object loop binding
                  -- was removed in item-6a) — zero cost in production (this whole
                  -- block is gated on the default-off drawbuild shadow capture).
                  modifyIORef' g_nrHoverCapRef (Map.insert key (uuidToMeshHash (soFullID so)))
         _ -> pure ()
       pure ()
     -- Phase 4 (skinned add) — DELETED 2026-06-28 (Ship-of-Theseus draw-loop deletion
     -- part 2): the C++ engine_build_skinned_draws_add_to_graph (called once after the
     -- loop, from OpenGirl) OWNS the scene-graph skinned add via the registered inputs,
     -- including the stale-emit-shape removeSkinnedMeshRange purge ("exploding avatar"
     -- oscillation, now C++-side). The Haskell per-object rendererSceneAddSkinnedWithPalette
     -- path + its COMMIT-1 parity peek are gone.
   -- [DRAWPROF] end SG-add phase.
   tC <- dsNowP dlfDrawLoopProfile
   when dlfDrawLoopProfile $ modifyIORef' dlbProfSgAddRef (+ (tC - tB))
   dsAcc dlsSgAdd tB tC
   -- Stage-2 retained-draw TELEMETRY (read-only; NO FFI, NO skip-emit). Runs on
   -- standing AND moving rebuild frames (NOT gated on avatarMoving, unlike the
   -- SG-add above) so the |New|+|Changed| budget is measured on a WALK/TURN —
   -- the acceptance-critical number. Non-skinned objects only (avatars are the
   -- separate whole-avatar D1 lane). The fpAug (matFp `xor` emitted-buffer hash)
   -- reuses the proven parity predicate verbatim. See Viewer.Frame.RetainedDraw.
   when (dlfRetainedOn && soPCode so /= llPcodeAvatar) $ do
     sgEndDcIdxR <- peek dlfDcIdxPtr
     let dcCountR = sgEndDcIdxR - sgStartDcIdx
     when (dcCountR > 0) $ do
       let (rcamx, rcamy, rcamz) = dlfActualCamEng
           rdx = wcx - rcamx; rdy = wcy - rcamy; rdz = wcz - rcamz
           rDistSq = rdx*rdx + rdy*rdy + rdz*rdz
           rr  = max 0.5 wr
           rr2 = rr * rr
           -- Tier band identical to the visFP fold + the parity capture above.
           rTier :: Word64
           rTier | rDistSq < rr2 *   68.89 = 0
                 | rDistSq < rr2 * 1108.89 = 1
                 | rDistSq < rr2 * 4448.89 = 2
                 | otherwise               = 3
           matFpTier = objectMaterialFingerprint (soGLTFOverrides soUsed) (soRenderMaterials soUsed)
                                                 (soTextureIDs soUsed) rTier
           matFp0    = objectMaterialFingerprint (soGLTFOverrides soUsed) (soRenderMaterials soUsed)
                                                 (soTextureIDs soUsed) 0
       bufHashR <- bufHashFromEmittedPtr (castPtr (deDcArray dlfDrawEmitCtx)) sgStartDcIdx dcCountR
       recordRetainedClassify dlfRetainedCtx objLID matFpTier matFp0 bufHashR
       -- Stage 2B-step-1 (§3.4): prove the PRE-emit block determination is
       -- byte-faithful to the emit — compare bufferHashFromLOD(pre-emit blocks)
       -- (recorded by dispatchStatic above) against this POST-emit hash. Covered
       -- kinds (static) accumulate matched/diff; uncovered kinds (rigged/sculpt/
       -- volume) accumulate skipped (honest coverage). Telemetry only.
       checkPreEmitMatch dlfRetainedCtx dlfFrameCount objLID bufHashR
   -- [DRAWPROF] end telemetry phase.
   tD <- dsNowP dlfDrawLoopProfile
   when dlfDrawLoopProfile $ modifyIORef' dlbProfTelemRef (+ (tD - tC))
   dsAcc dlsRetTel tC tD

  -- [DLBBRK] loop closes / tail opens.
  dlbBrkT2  <- queryPerformanceCounter
  dlbBrkObj1 <- readIORef dlbDiagDcTotalRef
  dlbBrkDc1  <- peek dlfDcIdxPtr
  dlbBrkSdc1 <- peek dlfSdcIdxPtr
  -- [DLBSPLIT] dlLoopRest = the loop span MINUS the seven named per-object leaves, i.e.
  -- the 'forM_' plumbing and the cost of forcing 'dlfDrawLoopList' itself. Residual by
  -- construction, like dlPreRest.
  dsSetResid dlsLoopRest (dlbBrkT2 - dlbBrkT1)
             [dlsObjTop, dlsAvDisp, dlsAvRet, dlsFol, dlsPrim, dlsSkipNR, dlsSgAdd, dlsRetTel]
  -- The loop's examined-vs-acted pair, taken from cursors the loop already maintains
  -- (four peeks, no traversal): objects iterated vs draw commands the HASKELL loop
  -- actually emitted. ⚠ ASYMMETRY, stated rather than estimated away: the engine's own
  -- C++ retained/skinned builds emit draws this pair cannot see, so 'acted' here means
  -- "acted BY THIS LOOP", not "drawn this frame".
  dsInc dlsNObj  (dlbBrkObj1 - dlbBrkObj0)
  dsInc dlsNDc   (dlbBrkDc1  - dlbBrkDc0)
  dsInc dlsNSdc  (dlbBrkSdc1 - dlbBrkSdc0)
  dsTail0 <- dsNow

  -- COMMIT-1 parity check: after the full rebuild emit, simulate the COMMIT-2
  -- incremental dispatch from the carried shadow + this-frame ground truth,
  -- run the structural + byte compare (HALT on any divergence), and log
  -- keptEligible = the real Stage-2 cheap-update-path ceiling. Gated to the
  -- SAME frames the capture ran under (settled REBUILD frames: sgMode on, not
  -- moving, dlfDrawLoopList non-empty) so the carried shadow stays
  -- frame-consistent — never on a cache-hit/walking frame (an empty emit would
  -- clobber the shadow). No-op when parity off.
  when (dlfParityOn && dlfSgMode && not dlfAvatarMoving && not (null dlfDrawLoopList)) $
    runParityCheck dlfParityCtx dlfFrameCount (dlfFrameCount `mod` 30 == 0) dlfPrevGpuUploads

  -- Stage 2C: DEPARTED Remove. After the per-object loop has classified every
  -- visible non-skinned object into the frame accumulator (rdcFrameFpNoT), the
  -- objects that were committed last full rebuild but NOT classified this frame
  -- have left the visible set — Remove them from the engine scene graph so they
  -- stop drawing. Runs BEFORE runRetainedTelemetry (which commits the new shadow
  -- via rdcCommittedLIDs := this frame's LID set). Skinned objects are NOT in
  -- this set (the loop only records soPCode /= avatar into the accumulator), so
  -- this only removes non-skinned departed objects (v1 scope). rdcFrameFpNoT and
  -- rdcFrameFpAug carry identical keysets (recordRetainedClassify writes both in
  -- lockstep), so keysSet of either equals runRetainedTelemetry's curLIDs.
  -- A3 NON-RIGGED RETAIN: under OPENGIRL_EOD_NRRETAIN the non-rigged EMIT is
  -- suppressed (eodSubmitSkipEmit), so the per-object recordRetainedClassify never
  -- ran (dcCount==0) → the frame accumulator is EMPTY → this departed-set would be
  -- the ENTIRE committed set and wrongly SceneRemove everything. The C++ retained
  -- add does its OWN per-frame departed-remove (engine_build_nonrigged_draws_add_
  -- to_graph reconciliation), so the Haskell scene-graph mutation must NOT run.
  -- A3 NON-RIGGED RETAIN (now UNCONDITIONAL, NRRETAIN draw-loop deletion 2026-06-28): the
  -- Haskell non-rigged emit is GONE, so the per-object recordRetainedClassify never runs
  -- (frame accumulator EMPTY) and this legacy Haskell departed-remove would wrongly
  -- SceneRemove the entire committed set. The C++ retained add does its OWN per-frame
  -- departed-remove (engine_build_nonrigged_draws_add_to_graph reconciliation), so the
  -- Haskell scene-graph mutation here is DELETED.

  -- Stage-2 retained-draw telemetry: classify this frame's emitted non-skinned
  -- set vs the carried shadow + log the |New|+|Changed| budget. Runs on EVERY
  -- rebuild frame (standing AND moving — the moving frames are the point),
  -- gated only on a non-empty draw list so an empty cache-hit / sgWalking emit
  -- never clobbers the shadow (same discipline as runParityCheck). No-op off.
  when (dlfRetainedOn && not (null dlfDrawLoopList)) $ do
    runRetainedTelemetry dlfRetainedCtx dlfFrameCount dlfAvatarMoving
                         dlfPrevGpuUploads dlfPrevVisibleUploads
    -- Stage 2B-step-1 (§3.4): periodic [PREEMIT-OK] summary
    -- (covered/matched/diff/skipped accumulated since the last summary). diff=0
    -- across an AUTO_ORBIT soak = §3.4 PROVEN for the covered (static) kinds.
    when (dlfFrameCount `mod` 120 == 0) $
      logPreEmitSummary dlfRetainedCtx dlfFrameCount

  -- [DLBSPLIT] dlTailTel closes: the parity check + retained telemetry + pre-emit
  -- summary. Everything after this (the [DRAWPROF] flush and the readouts) is
  -- dlTailRest, computed by subtraction below.
  dsTail1 <- dsNow
  dsAcc dlsTailTel dsTail0 dsTail1

  -- [DRAWPROF] per-object draw-loop phase split (env OPENGIRL_DRAWLOOP_PROFILE).
  -- Accumulators sum QPC counts across a 120-frame window; log the window total
  -- then reset. No-op when the flag is off (the outer 'when' short-circuits, and
  -- all the per-object accumulates were already short-circuited).
  when (dlfDrawLoopProfile && dlfFrameCount `mod` 120 == 0) $ do
    pd <- readIORef dlbProfDispatchRef
    ps <- readIORef dlbProfSgAddRef
    pt <- readIORef dlbProfTelemRef
    pl <- readIORef dlbProfSelLODRef
    pTop <- readIORef dlbProfTopRef
    pRdy <- readIORef dlbProfReadyRef
    pRdyG  <- readIORef dlbProfReadyGroupRef
    pRdyC  <- readIORef dlbProfReadyComputeRef
    pRdyGr <- readIORef dlbProfReadyGraceRef
    pMl  <- readIORef dlbProfMeshLookRef
    pStb <- readIORef dlbProfStubRef
    let toMs c = fromIntegral c / fromIntegral dlbFreq * 1000 :: Double
    putStrLn $ "[DRAWPROF] f=" ++ show dlfFrameCount
      ++ " dispatchMs=" ++ show (toMs pd)
      ++ " sgAddMs=" ++ show (toMs ps)
      ++ " telemMs=" ++ show (toMs pt)
      ++ " selLODMs=" ++ show (toMs pl)
      ++ " topMs=" ++ show (toMs pTop)
      ++ " readyMs=" ++ show (toMs pRdy)
      ++ " readyGroupMs=" ++ show (toMs pRdyG)
      ++ " readyComputeMs=" ++ show (toMs pRdyC)
      ++ " readyGraceMs=" ++ show (toMs pRdyGr)
      ++ " meshLookMs=" ++ show (toMs pMl)
      ++ " stubMs=" ++ show (toMs pStb)
      ++ " (selLOD/meshLook/stub subsets of dispatch)"
      ++ " nObj=" ++ show (length dlfDrawLoopList)
    hFlush stdout
    -- Reset AFTER logging so the printed numbers are the accumulated 120-frame
    -- window sum; the next window starts clean.
    writeIORef dlbProfDispatchRef 0
    writeIORef dlbProfSgAddRef 0
    writeIORef dlbProfTelemRef 0
    writeIORef dlbProfSelLODRef 0
    writeIORef dlbProfTopRef 0
    writeIORef dlbProfReadyRef 0
    writeIORef dlbProfReadyGroupRef 0
    writeIORef dlbProfReadyComputeRef 0
    writeIORef dlbProfReadyGraceRef 0
    writeIORef dlbProfMeshLookRef 0
    writeIORef dlbProfStubRef 0

  -- Post-loop timer + freeze diag (verbatim app/OpenGirl.hs:5976-5986).
  tPostLoop <- queryPerformanceCounter
  -- ── [DLBBRK] R7 readout: fold this frame into its residue class, print mod-120 ────────
  -- Both classes are printed on the SAME line so the hitch and its own baseline can never
  -- be compared across different windows. CUMULATIVE sums divided by the class's own frame
  -- count -- dividing a residue-5 sum by 120 would understate it 16x, which is the exact
  -- readout error the [SKINMT]/[W2] convention exists to prevent.
  do let dlbBrkR5 = readyRecomputeN > 1
                    && dlfFrameCount `mod` readyRecomputeN == 5 `mod` readyRecomputeN
         dlbBrkAdd = addDlbBrk (tPostLoop - dlbBrkT0) (dlbBrkT1 - dlbBrkT0)
                               (dlbBrkT2 - dlbBrkT1) (tPostLoop - dlbBrkT2)
                               (dlbBrkObj1 - dlbBrkObj0) (dlbBrkDc1 - dlbBrkDc0)
                               (dlbBrkSdc1 - dlbBrkSdc0)
     modifyIORef' (if dlbBrkR5 then g_dlbBrkR5Ref else g_dlbBrkOffRef) dlbBrkAdd
     when (dlfFrameCount `mod` 120 == 0) $ do
       r5  <- readIORef g_dlbBrkR5Ref
       off <- readIORef g_dlbBrkOffRef
       let ms :: Int64 -> Int -> Double
           ms c n = if n == 0 then 0 else fromIntegral c / fromIntegral dlbFreq * 1000.0
                                          / fromIntegral n
           per :: Int -> Int -> Double
           per v n = if n == 0 then 0 else fromIntegral v / fromIntegral n
           fmt tag b = tag ++ "{n=" ++ show (dbN b)
             ++ " totMs=" ++ showFFloat (Just 3) (ms (dbTot b) (dbN b)) ""
             ++ " preMs=" ++ showFFloat (Just 3) (ms (dbPre b) (dbN b)) ""
             ++ " loopMs=" ++ showFFloat (Just 3) (ms (dbLoop b) (dbN b)) ""
             ++ " tailMs=" ++ showFFloat (Just 3) (ms (dbTail b) (dbN b)) ""
             ++ " obj=" ++ showFFloat (Just 1) (per (dbObj b) (dbN b)) ""
             ++ " dc=" ++ showFFloat (Just 1) (per (dbDc b) (dbN b)) ""
             ++ " sdc=" ++ showFFloat (Just 1) (per (dbSdc b) (dbN b)) ""
             ++ "}"
       putStrLn $ "[DLBBRK] f=" ++ show dlfFrameCount ++ " readyN=" ++ show readyRecomputeN
         ++ " " ++ fmt "R5" r5 ++ " " ++ fmt "OFF" off
       hFlush stdout
  -- ── [DLBSPLIT] readout ───────────────────────────────────────────────────────────
  -- Runs AFTER tPostLoop, so nothing printed here can land inside the subject
  -- ('dlbLoopMs' = tBeforeCall..tPostLoop). The CSV columns are the analysis vehicle;
  -- these two lines are the witness and the tail attribution the prereg's bar B names.
  when dlbSplitOn $ do
    -- dlTailRest closes the tail phase by subtraction, so all three phases tile exactly
    -- and the ONLY residual against the CSV column is the call boundary (tBeforeCall ->
    -- this function's first statement), which PerfTrace publishes as dlsResidMs.
    dsSetResid dlsTailRest (tPostLoop - dlbBrkT2) [dlsTailTel]
    -- dlInpBuild: main's stamp -> this function's first statement. Zero on the first
    -- frame only (before dsMarkBeforeCall has ever run).
    -- dlInpBuild is now the REMAINDER of the call boundary after the four bisect
    -- groups, so the five together tile it exactly and a non-zero remainder names
    -- "strict fields I did not group" rather than hiding them.
    tBefore <- peekElemOff dlsSlab dlsTBefore
    if tBefore == 0
      then pokeElemOff dlsSlab dlsInpBuild 0
      else dsSetResid dlsInpBuild (dlbBrkT0 - tBefore)
                      [dlsInpLists, dlsInpSnaps, dlsInpDirty, dlsInpCtx]
    leaves <- forM [0 .. dlsLeafCount - 1] (peekElemOff dlsSlab)
    let toMsD :: Int64 -> Double
        toMsD c = fromIntegral c / fromIntegral dlbFreq * 1000.0
        -- ⚠ FIXED after reading the first main leg's own output: this was
        -- @tPostLoop - dlbBrkT0@, the FUNCTION span, while the leaf list printed beside
        -- it includes dlInpBuild, which lives OUTSIDE that span (it is
        -- @dlbBrkT0 - tBefore@). The line therefore printed things like
        -- "totMs=0.028 ... worst=dlInpBuild/4.844" -- a header its own leaves
        -- contradict. Anchored on tBefore it is exactly the CSV's dlbLoopMs, the
        -- leaves sum to it, and the [DLB-TAIL] trigger below means literally
        -- "dlbLoopMs > threshold". The CSV was never affected (dlsResidMs always
        -- measured against the right parent) -- this was the witness lying, which is
        -- the evictsplit 5.1 failure mode in a different costume.
        totMs   = toMsD (tPostLoop - (if tBefore == 0 then dlbBrkT0 else tBefore))
        (wTk, wIx) = foldl' (\acc@(bt, _) (t, ix) -> if t > bt then (t, ix) else acc)
                            (minBound, 0 :: Int) (zip leaves [0 ..])
        f3 v    = showFFloat (Just 3) v ""
        leafStr = concat [ " " ++ dlSplitLeafName (i + 1) ++ "=" ++ f3 (toMsD t)
                         | (t, i) <- zip leaves [0 ..] ]
        isR5    = readyRecomputeN > 1
                  && dlfFrameCount `mod` readyRecomputeN == 5 `mod` readyRecomputeN
        hdr tag = tag ++ " f=" ++ show dlfFrameCount
                  ++ (if isR5 then " R5" else " OFF")
                  ++ " totMs=" ++ f3 totMs
                  ++ " worst=" ++ dlSplitLeafName (wIx + 1) ++ "/" ++ f3 (toMsD wTk)
    -- TAIL ATTRIBUTION. The severity tail is WHY this row ranks #1 (p99 116 ms; the
    -- parent is dominant on 555 frames > 150 ms), and a median-only attribution would
    -- miss it entirely -- p50 is the cheap off-residue frame. Printed on EVERY frame
    -- over the threshold, but as ONE putStrLn with NO hFlush: the eviction pass's
    -- tel120 sibling was measured at ~26 ms per firing for six putStrLn + a flush
    -- (_EVICTSPLIT_RESULT_2026-08-17.md 5.2), and an instrument that costs 26 ms on
    -- exactly the frames it exists to measure is not an instrument. The periodic
    -- witness below does the flushing, once every 127 frames.
    when (totMs > dlbSplitTailMs) $ do
      nO <- peekElemOff dlsSlab dlsNObj
      putStrLn $ hdr "[DLB-TAIL]" ++ " obj=" ++ show nO ++ leafStr
    -- [RIGLEAN] window line (draw-loop rung 1): read-and-zero every 120 frames; printed
    -- only when the window handled something (skip lanes leave it empty).
    when (rigLeanEnabled && TPH.telDue 120 10 dlfFrameCount) $ do
      RigLeanCnt cl ch cd cn ck cm <-
        atomicModifyIORef' g_rigLeanCntRef (\c -> (RigLeanCnt 0 0 0 0 0 0, c))
      when (cl + ch + cd + cn > 0) $
        putStrLn $ "[RIGLEAN] f=" ++ show dlfFrameCount
          ++ " lean=" ++ show cl ++ " held=" ++ show ch ++ " fb=" ++ show cd
          ++ " noslot=" ++ show cn ++ " chk=" ++ show ck ++ " mism=" ++ show cm
    -- [PRIMSKIP-ORACLE] one line per fire, even when it checked nothing (coverage is part of
    -- the verdict: hit / sculpt / miss are the per-class checked-row counts).
    when (primSkipOracleOn && dlfFrameCount `mod` primSkipOracleEvery == primSkipOraclePhase) $ do
      PrimSkipCnt ph psc pm po pmm <-
        atomicModifyIORef' g_primSkipCntRef (\c -> (PrimSkipCnt 0 0 0 0 0, c))
      putStrLn $ "[PRIMSKIP-ORACLE] f=" ++ show dlfFrameCount
        ++ " hit=" ++ show ph ++ " sculpt=" ++ show psc ++ " miss=" ++ show pm
        ++ " other=" ++ show po ++ " mism=" ++ show pmm
        ++ " negctl=" ++ (if primSkipNegCtl then "1" else "0")
    when (dlfFrameCount `mod` dlbSplitEvery == 0) $ do
      cs <- forM [dlsNObj .. dlsNVis] (peekElemOff dlsSlab)
      let [nObj, nSkip, nAv, nAvRet, nPrim, nFol, nDc, nSdc, nVis] = cs
      putStrLn $ hdr "[DLBSPLIT]"
        ++ " obj=" ++ show nObj ++ " dc=" ++ show nDc ++ " sdc=" ++ show nSdc
        ++ " skipNR=" ++ show nSkip ++ " avRet=" ++ show nAvRet
        ++ " av=" ++ show nAv ++ " prim=" ++ show nPrim ++ " fol=" ++ show nFol
        ++ " visN=" ++ show nVis
        ++ leafStr
      hFlush stdout
  -- [BEARD-E2-CENSUS] positive control -- flush + reset on the census frame. rigged>0 with
  -- te8Face0=0 is a LIVE zero and settles E2; rigged=0 means the dispatch site was never
  -- reached and the E2 readout is VOID, not a refutation.
  when (dlfFrameCount `mod` beardE2CensusEvery == beardE2CensusWindow - 1) $ do
    (nRig, nSent, nRF, nTe8F0, nTe8Any, nEmptyTex) <- readIORef g_beardE2CensusRef
    -- bakedMeshSizes is printed with its SIZE and full key set, not just key 8: leg R1A
    -- reported "bakedMeshSizes8=Nothing" which reads as "no head bake exists", but the
    -- one-shot [MeshVis] dump on the same leg showed tex=[] on every 70-joint mesh, i.e.
    -- the map's INPUT is empty. A missing key and a dead map are different claims.
    putStrLn $ "[BEARD-E2-CENSUS] f=" ++ show dlfFrameCount
      ++ " window=" ++ show beardE2CensusWindow
      ++ " rigged=" ++ show nRig
      ++ " anySentinel=" ++ show nSent
      ++ " riggedFallthrough=" ++ show nRF
      ++ " te8Face0=" ++ show nTe8F0
      ++ " te8AnyFace=" ++ show nTe8Any
      ++ " emptyTexList=" ++ show nEmptyTex
      ++ " bakedMeshSizesN=" ++ show (Map.size dlfBakedMeshSizes)
      ++ " bakedMeshSizesKeys=" ++ show (Map.keys dlfBakedMeshSizes)
      ++ " bakedMeshSizes8=" ++ show (Map.lookup 8 dlfBakedMeshSizes)
    hFlush stdout
    writeIORef g_beardE2CensusRef (0, 0, 0, 0, 0, 0)
  let mainLoopMs = fromIntegral (tPostLoop - dlfTPreLoop) / fromIntegral dlbFreq * 1000.0 :: Float
  when (dlfDiagOn && mainLoopMs > 500.0) $ do
    putStrLn $ "[FREEZE-LOOP] F" ++ show dlfFrameCount
      ++ " mainLoop=" ++ showF mainLoopMs ++ "ms"
      ++ " visCount=" ++ show (length dlfVisible)
      ++ (if dlfDrawCacheHit then " DRAW$" else " MISS")
    hFlush stdout
    hPutStrLn dlbPerfLogH $ "[FREEZE-LOOP] F" ++ show dlfFrameCount
      ++ " mainLoop=" ++ showF mainLoopMs ++ "ms"
    hFlush dlbPerfLogH

  -- Crash-phase marker kept at its old position after the per-object loop. It used to
  -- precede the system eye/eyelash emission, which was deleted (owner 09-29: legacy
  -- system avatar parts are not rendered).
  dlbPokePhase 33

  -- [HeadDiag] ungated missing-head telemetry: snapshot + reset the module-level
  -- per-frame counters every 120 frames. ALWAYS ON (not gated on dlfDiagOn) so a
  -- live run catches vanished heads with no human + no env flag. Only the running
  -- frame's counts are reported (reset each fire) — the per-frame rigged dispatch
  -- already accumulated them this frame. Skipped on cache-hit / sgWalking frames
  -- (the dispatch didn't run, so the counters are all 0 and would read as a false
  -- "all heads missing"); on those frames the previous miss-frame's draw cache is
  -- replayed unchanged, so there is nothing new to report.
  unless (dlfDrawCacheHit || dlfSgWalking || dlfRetainStill) $
    when (TPH.telDue 120 11 dlfFrameCount) $ do
      mhSeen <- readIORef hdMeshHeadSeenRef
      mhEmit <- readIORef hdMeshHeadEmitRef
      mhHid  <- readIORef hdMeshHeadHiddenRef
      mhZero <- readIORef hdMeshHeadZeroIdxRef
      bSeen  <- readIORef hdBodySeenRef
      bEmit  <- readIORef hdBodyEmitRef
      rSeen  <- readIORef hdRiggedSeenRef
      putStrLn $ "[HeadDiag] frame=" ++ show dlfFrameCount
        ++ " meshHead(70j)=" ++ show mhEmit ++ "/" ++ show mhSeen
        ++ " hidden=" ++ show mhHid
        ++ " zeroIdx=" ++ show mhZero
        ++ " body(74j+)=" ++ show bEmit ++ "/" ++ show bSeen
        ++ " rigged=" ++ show rSeen
      hFlush stdout
  -- Reset every frame so the 120-frame report reflects ONE frame's accounting
  -- (not 120 frames accumulated). Cheap: 7 IORef writes/frame.
  writeIORef hdMeshHeadSeenRef 0
  writeIORef hdMeshHeadEmitRef 0
  writeIORef hdMeshHeadHiddenRef 0
  writeIORef hdMeshHeadZeroIdxRef 0
  writeIORef hdBodySeenRef 0
  writeIORef hdBodyEmitRef 0
  writeIORef hdRiggedSeenRef 0

  -- DRAW-RECORD oracle frame-END compare (gated identically to the frame-start
  -- reset). Reads back the engine's per-object records + runs Pass-A (key-set
  -- membership equality, HALT on mismatch) + Pass-B ({pickedLod,indexCount}
  -- EXACT-0). No-op when the flag is off OR off a mod-31 frame. Placed after the
  -- per-object loop (all records fed) and before the tally; eyes/lashes are NOT
  -- in the oracle domain (they bypass selectLODBuffers — fixed eye mesh, no LOD).
  when drawRecGate $ drawRecOracleCompare dlfFrameCount

  -- Draw-count tally + cache update.
  (drawCount, skinnedDrawCount) <- tallyAndCacheCounts dlbCtx dlfInp

  -- M13: capture the bump-index counts BEFORE freeing the ptrs and return them.
  -- The [DIAG-DC-SUM] log in app/OpenGirl.hs previously `peek`ed dcIdxPtr/sdcIdxPtr
  -- AFTER this function freed them = use-after-free read (fired on the diag path
  -- every 60 frames). Returning the captured values removes the post-free peek.
  finalDcIdx  <- peek dlfDcIdxPtr
  finalSdcIdx <- peek dlfSdcIdxPtr
  -- Free per-frame bump-index ptrs + final marker.
  free dlfDcIdxPtr
  free dlfSdcIdxPtr
  dlbPokeDrawCrash "DONE" 0 "none" 0 drawCount skinnedDrawCount
  pure (drawCount, skinnedDrawCount, tPostLoop, finalDcIdx, finalSdcIdx)
  where
    -- The per-frame DrawEmitCtx is in scope here; the emit helper-aliases
    -- mirror the original call-site bindings in app/OpenGirl.hs:5489-5509.

    -- == Stage 2C per-object kept-or-emit decision (shared by the static /
    -- sculpt / volumetric non-skinned dispatchers).
    --
    -- When 2C is OFF this is just @emitAction@ — byte-identical to the old path.
    -- When ON: compute the §3.4-PROVEN PRE-emit no-tier fingerprint from the
    -- same @preBlocks@ the emit would use (fpNow0 = matFp0 xor bufferHashFromLOD
    -- preBlocks, RAW soTextureIDs to match the committed shadow built at
    -- DrawLoopBody.hs:931). If this LID is committed (in the last full rebuild's
    -- set) AND its no-tier fingerprint is unchanged AND it is not occlusion-
    -- filtered, the engine's already-committed draw is still byte-correct: SKIP
    -- the expensive Haskell emit, maintain the telemetry shadow with the
    -- pre-emit fingerprint (passing (fpNow0, fpNow0, 0) so recordRetainedClassify
    -- stores fpNow0 in BOTH frame maps — it writes matFp xor bufHash, and
    -- fpNow0 xor 0 = fpNow0), flag dlb2CKeptRef, and issue a cheap
    -- rendererSceneUpdateTransform with this frame's model matrix (column-major,
    -- the exact poke order at app/OpenGirl.hs:5355-5365). New / Changed objects
    -- fall to @emitAction@ (emit normally) — the existing post-emit
    -- recordRetainedClassify at DrawLoopBody.hs:934 records them. Departed
    -- objects are Removed after the loop.
    do2COrEmit so mm preBlocks emitAction =
      if not dlfRetained2C
        then emitAction
        else do
          let fpNow0 = staticFpAugNoTier (soGLTFOverrides so) (soRenderMaterials so) (soTextureIDs so) preBlocks
              k      = fromIntegral (soLocalID so) :: Int
              occF   = Map.member (soLocalID so) dlfOcclusionFiltered
          committedLIDs <- readIORef (rdcCommittedLIDs dlfRetainedCtx)
          committedFp   <- readIORef (rdcCommittedFpNoT dlfRetainedCtx)
          let kept = not occF && IntSet.member k committedLIDs && IntMap.lookup k committedFp == Just fpNow0
          -- ⚠️ Stage-4 freed-buffer FIX coupling (2026-06-21, Lens-2 #1): this `kept` branch
          -- short-circuits a committed object to a no-op UpdateTransform (no re-emit). It does NOT
          -- consult evictDelta, so if the engine just ERASED this LID's committed draw via
          -- removeNonRiggedByBuffer (freed buffer), this kept-skip would re-assert a no-op transform
          -- on a now-absent object ⇒ PERMANENT VANISH with the freed-buffer oracle green. This is the
          -- ONLY true-permanent-vanish path for the non-rigged fix. It is INERT in production: this
          -- runs only under dlfRetained2C (OPENGIRL_RETAINED_DRAW=1 && OPENGIRL_RETAINED_2C=1, both
          -- default-OFF); the default lane is retained2Cv2, which re-emits evictDelta members via the
          -- drawLoopList no-avatar-exclusion term. A startup WARN fires if retained2C is opted in
          -- (OpenGirl.hs flag-read). The proper fix (deferred, out of tonight's minimal-mirror scope)
          -- is: force-emit (fall to emitAction) when `IntSet.member k evictDelta` here.
          if kept
            then do
              -- Maintain the shadow with the PRE-emit fingerprint (proven == the
              -- post-emit value), then UpdateTransform. Both frame maps get fpNow0.
              recordRetainedClassify dlfRetainedCtx (soLocalID so) fpNow0 fpNow0 0
              writeIORef dlb2CKeptRef True
              allocaBytes 64 $ \mp -> do
                let V4 (V4 a00 a01 a02 a03) (V4 a10 a11 a12 a13) (V4 a20 a21 a22 a23) (V4 a30 a31 a32 a33) = mm
                pokeElemOff mp 0 a00; pokeElemOff mp 1 a10; pokeElemOff mp 2 a20; pokeElemOff mp 3 a30
                pokeElemOff mp 4 a01; pokeElemOff mp 5 a11; pokeElemOff mp 6 a21; pokeElemOff mp 7 a31
                pokeElemOff mp 8 a02; pokeElemOff mp 9 a12; pokeElemOff mp 10 a22; pokeElemOff mp 11 a32
                pokeElemOff mp 12 a03; pokeElemOff mp 13 a13; pokeElemOff mp 14 a23; pokeElemOff mp 15 a33
                rendererSceneUpdateTransform (soLocalID so) mp
            else emitAction   -- New/Changed: emit normally (post-emit classify at :934 records it)

    -- == Avatar dispatcher.
    -- Avatar PCode-9 proxies skip rendering — skinned meshes handle the
    -- actual visual draws.
    dispatchAvatar = do
      modifyIORef' dlbDiagDcAvatarRef (+1)
      pure ()

    -- == Planar-texgen stage 1 (2026-06-11 blurry-cobblestone): TOP CAP faces
    -- of LINE-path prims. SL maps planar UVs by world METERS along the face
    -- tangents (×2), then the normal scale-about-center xform applies — on a
    -- cap whose generated UVs span 0..1 across the face (Volume.hs cap verts),
    -- planar therefore reduces to an effective repeat of 2·extent·scale per
    -- axis. Without this a planar floor face (e.g. scale 0.1 on a 51m megaprim)
    -- was read as "magnify 1/10th of the texture across the face" instead of
    -- "~10 world repeats" — the blurry-smear floor. Sides/edge faces need the
    -- parked stage-2 per-face UV rework first (their U spans a profile
    -- FRACTION, not 0..1) and pass through unchanged, as do closed-path prims
    -- (no caps) and non-planar faces.
    planarEffectiveTE so fi te
      | teGetTexGen te == 1                       -- TEX_GEN_PLANAR (probe: g1)
      , fi == 0                                   -- top cap = face 0 (LINE path)
      , Nothing <- soMeshID so                    -- PLAIN PRIMS ONLY: mesh faces
      , not (soIsSculpt so)                       -- carry their own UVs — LL planar
                                                  -- projects over mesh geometry,
                                                  -- not the box-cap 0..1 layout
                                                  -- this formula assumes
      , (vpPathCurve (soVolume so) .&. 0x7F) == 0x10  -- LINE path ⇒ caps exist
      = te { teScaleS = 2 * soScaleX so * teScaleS te
           , teScaleT = 2 * soScaleY so * teScaleT te }
      | otherwise = te

    -- == Legacy tree/grass dispatcher: emit one crossed-quad billboard textured
    -- with the species' grid texture (alpha-mask cutout). Species index lives in
    -- soState (Data[0] for trees, State byte for grass). Skips emit until the
    -- texture has streamed in. soPos = world position for root prims (common case).
    dispatchFoliage so wc wr objLID objMeshStr objHasAngVel = do
      -- Haskell-only foliage emit needs the picking hash locally (the C++ build
      -- does not emit foliage); same formula as the engine's uuidToMeshHashCpp.
      let objHoverHash = uuidToMeshHash (soFullID so)
          isTree = soPCode so == llPcodeLegacyTree
          sp = soState so
          (texUUID, cacheRef, genMesh, objRadius) =
            if isTree
              then let t = treeSpecies sp
                   in (tsTextureID t, treeMeshCacheRef, generateTreeMesh t, max 4.0 (tsHeight t * 0.6))
              else let g = grassSpecies sp
                   in (grTextureID g, grassMeshCacheRef, generateGrassMesh g, max 1.0 (grHeight g))
      -- Per-species 3D mesh: generate + upload once, then instance per object.
      (vb, ib, ic) <- do
        c <- readIORef cacheRef
        case Map.lookup sp c of
          Just b  -> pure b
          Nothing -> do
            let (verts, idxs) = genMesh
            vbh <- createVertexBuffer verts
            ibh <- createIndexBuffer idxs
            let b = (vbh, ibh, fromIntegral (length idxs))
            modifyIORef' cacheRef (Map.insert sp b)
            pure b
      texH <- BS.useAsCString (uuidBytes texUUID) $ \p -> rendererLookupTexture (castPtr p)
      when (texH /= INVALID_TEXTURE && ic > 0) $ do
        mat <- do
          c <- readIORef foliageMatRef
          case Map.lookup texH c of
            Just m  -> pure m
            Nothing -> do
              -- Foliage soft-blend (yeuph 2026-06-21): straight-alpha BLEND in the
              -- forward transparent pass instead of the deferred gbuffer hard-MASK
              -- cutout. Blend (not Mask) gives soft wispy leaf edges (the full alpha
              -- ramp blends, no discard); the forward pass skips SSAO, which was
              -- darkening the hard-cutout silhouette into a black border. cutoff is
              -- unused in Blend mode. Paired with the engine RGB-dilation so bilinear
              -- edges sample leaf colour, not black.
              m <- createTexturedMaterialWithColorA texH (1,1,1,1) Nothing AlphaModeBlend 0.0
              rememberMaterial foliageMatRef texH m
              pure m
        let poArgs = PerObjectArgs
              { poObjLID         = objLID
              , poObjMeshStr     = objMeshStr
              , poObjHoverHash   = objHoverHash
              , poObjHasAngVel   = objHasAngVel
              , poObjModelMatrix = buildFoliageModelMatrix (soPos so) 1.0 1.0
              , poObjWorldCenter = wc
              , poObjWorldRadius = max wr objRadius
              }
            poFns = PerObjectFns
              { poFaceInvisible      = const False
              , poLayerForFace       = const RenderTransparent
              , poGetMaterialForFace = const (pure mat)
              , poPokeDrawCrash      = dlbPokeDrawCrash
              }
        -- [POOLFULL] no material (the pool is full): not drawn, asked again in the next frame, as without its texture.
        when (mat /= INVALID_MATERIAL) $ DE.emitSingleDraw dlfDrawEmitCtx poArgs poFns vb ib ic

    -- == RIGLEAN rigged stub (draw-loop rung 1, _RIGLEAN_DESIGN_2026-09-04.md §1.3):
    -- the rigged arm of dispatchPrim WITHOUT the hydrate and WITHOUT the prologue.
    -- Every side effect of the legacy rigged path, in the legacy order; the only
    -- derived fact -- the sentinel test over the texIDs dispatchPrim would use -- comes
    -- from 'rigLeanClassify' plus the legacy face-data fallback selection. Always
    -- returns True (the caller counts the object as dispatched).
    dispatchRiggedLean so mid h objLID readyMap = do
      let maybeAvatar = findAvatarParent dlfObjectsRaw so
          -- SKELETON OWNER (lane-PET H1): an animesh owner WORN BY SELF hides with self
          -- (its wearer = the root's parent avatar). Readiness below stays the owner's own row.
          selfHidden = dlfHideSelfAvatar && case maybeAvatar of
            Just av | soPCode av == llPcodeAvatar -> soFullID av == dlfMyAgentID
                    | otherwise -> case Map.lookup (soParentID av) dlfObjectsRaw of
                        Just w -> soPCode w == llPcodeAvatar && soFullID w == dlfMyAgentID
                        Nothing -> False
            Nothing -> False
          avatarGated = selfHidden || (dlfGateRigged && case maybeAvatar of
            Just av -> (dlfSelfBlockZero || soFullID av /= dlfMyAgentID)
                    && Map.lookup (soLocalID av) readyMap == Just False
            Nothing -> False)
          held = avatarGated || dlfRetained2C
          sdcSync = when (dlfSgMode && dlfSgAddEnabled) $
                      peek dlfSdcIdxPtr >>= writeIORef dlbCurSgSdcStartRef
      do
          -- dispatchPrim prologue effect: [DCDIAG] attempted.
          modifyIORef' dcdAttemptedRef (+1)
          -- Just-h pre-branch block, rigged arm (dlsPrimPre).
          tP0 <- dsNow
          touchMesh dlbMeshCache mid
          modifyIORef' dlbVisibleThisFrameRef (Set.insert mid)
          modifyIORef' g_nonRiggedClassRef (Map.delete objLID)
          tP1 <- dsNow
          dsAcc dlsPrimPre tP0 tP1
          if held
            then do
              modifyIORef' dcdGatedRef (+1)
              dsInc dlsNWstHeldRig 1
              sdcSync
              modifyIORef' g_rigLeanCntRef (\c -> c { rlHeld = rlHeld c + 1 })
            else do
              tStub0 <- dsNowP dlfDrawLoopProfile
              modifyIORef' dcdRiggedRef (+1)
              dsInc dlsNRigStub 1
              -- [HEADDIAG-DUE] (lane-HOT 2026-11-22): the classification below has NO production
              -- consumer. It feeds only the [HeadDiag] counters (printed on telDue 120 11, reset every
              -- frame, so one frame's values), rlFb, and the RIGLEAN oracle. Run it only on the frames
              -- that read it: the printed lines stay byte-identical; ~577 rigged visits/loop-frame skip it.
              let classifyDue = TPH.telDue 120 11 dlfFrameCount
                                || (rigLeanOracleEvery > 0 && dlfFrameCount `mod` rigLeanOracleEvery == 0)
              when classifyDue $ do
                nJointsSkin <- fromIntegral <$> mbGetSkinJointCount h
                -- The lean read (dlsPrimLeanRd): one slot fetch + the two legacy predicates.
                tR0 <- dsNow
                (needsFb, rawNonSent) <- rigLeanClassify so
                tR1 <- dsNow
                dsAcc dlsPrimLeanRd tR0 tR1
                -- Legacy fallback selection, reproduced: when the predicate fires, the
                -- mesh-asset face-data snapshot entry replaces the raw texIDs iff it has a
                -- non-empty texIDs list; otherwise the raw list stands.
                let !isNonSent
                      | needsFb = case Map.lookup mid dlfFaceDataSnapshot of
                          Just (cT, _) | not (null cT) -> not (any isBakedSentinel cT)
                          _ -> rawNonSent
                      | otherwise = rawNonSent
                when needsFb $ modifyIORef' g_rigLeanCntRef (\c -> c { rlFb = rlFb c + 1 })
                -- 'classifyMesh' reads its texIDs argument through 'isNonSentinelTexIDs'
                -- only; a two-valued witness list reproduces that input exactly and leaves
                -- the classifier untouched (CLAUDE.md). The oracle below compares the full
                -- classification against the real-list result.
                let !meshClass = classifyMesh (if isNonSent then [] else [imgUseBakedHead]) nJointsSkin
                    isHeadPart = mcIsMeshHeadPart meshClass
                modifyIORef' hdRiggedSeenRef (+1)
                when isHeadPart $ modifyIORef' hdMeshHeadSeenRef (+1)
                when (mcIsBodyDetail meshClass) $ modifyIORef' hdBodySeenRef (+1)
                -- [RIGLEAN-ORACLE] same-input parity: the legacy derivation into shadow.
                when (rigLeanOracleEvery > 0 && dlfFrameCount `mod` rigLeanOracleEvery == 0) $ do
                  soHyd <- hydrateForDraw so
                  let rawT = soTextureIDs soHyd
                      rawF = soFaceData soHyd
                      refNeedsFb = any isNull rawT
                                   || (not (null rawF) && all (\te -> teColorA te < 0.01) rawF)
                      refTexIDs0 = case soMeshID soHyd of
                        Just m
                          | refNeedsFb
                          , Just (cT, _) <- Map.lookup m dlfFaceDataSnapshot
                          , not (null cT)
                          -> cT
                        _ -> rawT
                      -- NEGCTL: invert the REFERENCE's sentinel-ness.
                      refTexIDs = if rigLeanNegCtl
                                    then (if DL.isNonSentinelTexIDs refTexIDs0 then [imgUseBakedHead] else [])
                                    else refTexIDs0
                      !refClass = classifyMesh refTexIDs nJointsSkin
                      ok = refClass == meshClass
                  modifyIORef' g_rigLeanCntRef
                    (\c -> c { rlChk = rlChk c + 1, rlMism = rlMism c + (if ok then 0 else 1) })
                  unless ok $ do
                    rows <- atomicModifyIORef' g_rigLeanMismRowsRef (\i -> (i + 1, i + 1))
                    when (rows <= 8) $ hPutStrLn stderr $
                      "[RIGLEAN-ORACLE] MISMATCH f=" ++ show dlfFrameCount
                      ++ " lid=" ++ show objLID ++ " mesh=" ++ uuidToString mid
                      ++ " nJoints=" ++ show nJointsSkin
                      ++ " leanNonSent=" ++ show isNonSent ++ " rawNonSent=" ++ show rawNonSent
                      ++ " refNonSent=" ++ show (mcIsNonSentinel refClass)
                      ++ " leanFb=" ++ show needsFb ++ " refFb=" ++ show refNeedsFb
                      ++ " nRawTex=" ++ show (length rawT) ++ " nRawFaces=" ++ show (length rawF)
              sdcSync
              tStub1 <- dsNowP dlfDrawLoopProfile
              dsAcc dlsPrimStub tStub0 tStub1
              when dlfDrawLoopProfile $ modifyIORef' dlbProfStubRef (+ (tStub1 - tStub0))
              modifyIORef' g_rigLeanCntRef (\c -> c { rlLean = rlLean c + 1 })
          pure True

    -- == Normal-prim dispatcher: meshBufs lookup then branch.
    dispatchPrim so (wcx,wcy,wcz) wr objLID objMeshStr objHasAngVel _sgStartDcIdx readyMap preMb = do
      -- A1 step-3 material-key oracle: reset the per-object emit-order key list
      -- (gated on the shadow capture so flag-off is byte-identical). Each emitted
      -- visible face appends one canonical key in getMaterialForFace''; the capture
      -- block zips the list (reversed) against the object's emitted slots.
      case dlfDrawbuildShadowCap of { Just _ -> writeIORef g_matKeyEmitRef []; Nothing -> pure () }
      -- M44b: the caller already routed this prim through hydrateForDraw, so
      -- T/F/R/G below all share one complete packed-slot provenance.
      let rawTexIDs = soTextureIDs so
          rawTexFaces = soFaceData so
          needsFaceDataFallback tids fds =
            any isNull tids
            || (not (null fds) && all (\te -> teColorA te < 0.01) fds)
          (texIDs, texFaces) = case soMeshID so of
            Just mid
              | needsFaceDataFallback rawTexIDs rawTexFaces
              , Just (cTexIDs, cFaces) <- Map.lookup mid dlfFaceDataSnapshot
              , not (null cTexIDs)
                -> (cTexIDs, cFaces)
            _ -> (rawTexIDs, rawTexFaces)
          defaultTex = case texIDs of { (u:_) -> u; [] -> nullUUID }
          dist = let (dx,dy,dz) = (wcx,wcy,wcz) `vSub` dlfActualCamEng
                 in sqrt (dx*dx + dy*dy + dz*dz)
          useLOD = dist > 64.0

      let renderMats = soRenderMaterials so
          gltfOverrides = soGLTFOverrides so

      let getMaterialForFace'' resolve forceOpaque alphaMask clothingBlendEligible fi = do
            -- gltfXf: the PBR material's KHR_texture_transform (45°-diamond
            -- fix 2026-06-11) — when present it REPLACES TE uv handling for
            -- this face (SL PBR semantics; TE color still tints).
            --
            -- gltfAlpha: the PBR material's declared alpha mode/cutoff
            -- (gme{AlphaMode,AlphaCutoff}). Foliage soft-blend fix
            -- (2026-06-21): we previously PARSED but DISCARDED this — every
            -- world mesh face shipped AlphaModeOpaque → deferred G-buffer hard
            -- <0.01 cutout (no feathering). Now we honor BLEND (→ forward
            -- transparent pass, soft) and MASK (→ feathered cutoff-discard) —
            -- but ONLY for non-avatar WORLD objects (see isWorldObjAlpha): an
            -- avatar attachment / clothing face stays Opaque exactly as before
            -- (the sheer-occlusion sort hazard). Avatar attachments resolve a
            -- non-Nothing findAvatarParent → isWorldObjAlpha = False.
            let isWorldObjAlpha = case lookupParent dlfParentIndexOn dlfParentIndex dlfObjectsRaw so of
                                    Just _  -> False  -- avatar attachment/clothing: stay opaque
                                    Nothing -> True   -- world-placed mesh
            (gltfTex, gltfXf, gltfAlpha) <- case Map.lookup (fromIntegral fi) gltfOverrides of
              -- [OVR-FALL] interim (Envy ruling 11-08): the override swaps the base texture only;
              -- a ready render material (non-null base) still supplies xform + alpha. Twin of
              -- draw_builder.cpp getFaceTextureUUID branch 1.
              Just texUUID ->
                case Map.lookup (fromIntegral fi) renderMats >>= (\m -> Map.lookup m dlfGltfMatSnapshot) of
                  Just e | ovrFallthroughEnabled && not (isNull (gmeBaseColorTex e)) ->
                    pure (Just texUUID, gmeBaseColorXform e, resolveGltfAlpha e)
                  _ -> pure (Just texUUID, Nothing, (AlphaModeOpaque, 0.5))
              Nothing -> case Map.lookup (fromIntegral fi) renderMats of
                Just matUUID ->
                  case Map.lookup matUUID dlfGltfMatSnapshot of
                    Just e | not (isNull (gmeBaseColorTex e)) ->
                      pure (Just (gmeBaseColorTex e), gmeBaseColorXform e, resolveGltfAlpha e)
                    _ -> pure (Nothing, Nothing, (AlphaModeOpaque, 0.5))
                Nothing -> pure (Nothing, Nothing, (AlphaModeOpaque, 0.5))
            -- World-mesh-only alpha mode: opaque for avatar/clothing faces, and
            -- opaque whenever forceOpaque is requested (HUD-toggle paths).
            -- Clothing sheer-alpha: an avatar-clothing face (clothingBlendEligible,
            -- flag-gated) with a deliberately-sheer TE alpha (0.01..1.0) renders
            -- alpha-blend, in LOCKSTEP with the occlusion sheer-exclusion (both keyed
            -- on the SAME TE-alpha signal). Overrides the clothing opaque shortcut.
            let faceTEAlpha = if fi < length texFaces then teColorA (texFaces !! fi) else 1.0
                faceClothingBlend = clothingBlendEligible
                                    && faceTEAlpha >= 0.01 && faceTEAlpha < 1.0
            let (faceAlphaMode, faceAlphaCutoff)
                  | soFullID so `elem` g_wispyFoliageObjs = (AlphaModeBlend, 0.0)
                  | faceClothingBlend                  = (AlphaModeBlend, 0.5)
                  | forceOpaque || not isWorldObjAlpha = (AlphaModeOpaque, 0.5)
                  | otherwise                          = gltfAlpha
                faceIsBlend = faceAlphaMode == AlphaModeBlend
                faceIsAlphaMode = faceAlphaMode /= AlphaModeOpaque
            let rawUUID = case gltfTex of
                  Just gltfU -> gltfU
                  Nothing -> if fi < length texIDs
                             then texIDs !! fi
                             else defaultTex
                texUUID = case gltfTex of
                  Just _ -> rawUUID
                  Nothing -> resolve rawUUID
                wasBakedResolved = texUUID /= rawUUID
                -- Planar texgen: fold world-extent repeats into an EFFECTIVE
                -- TE before any UV decision — the adjusted scale flows into
                -- needsUV, the uvMat cache key (teUVKey) AND material creation,
                -- so same-texture planar faces on different-sized prims get
                -- distinct materials.
                te = if fi < length texFaces
                     then Just (planarEffectiveTE so fi (texFaces !! fi))
                     else Nothing
                -- Texture identity and face mapping are independent: resolving
                -- a bake sentinel must preserve this face's TE transform.
                needsUV = maybe False hasNonDefaultUV te
                needsColor = if forceOpaque
                  then maybe False (\t -> teColorR t /= 1.0 || teColorG t /= 1.0 || teColorB t /= 1.0) te
                  else maybe False hasNonDefaultColor te
                needsFBGlow = maybe False hasFullbrightOrGlow te
                faceColorRaw = maybe (1,1,1,1) (\t ->
                  -- clothing-blend faces keep their real TE alpha (NOT forced 1.0).
                  -- [TINT-LINEAR] sRGB-authored tint -> linear (alpha untouched).
                  let a = if forceOpaque && not faceClothingBlend then 1.0 else teColorA t
                  in linearizeTint (teColorR t, teColorG t, teColorB t, a)) te
            -- STEP-7 #5: the canonical material KEY (content hash of the resolved params),
            -- bound here + RETURNED (with the handle) so the engine self-build (OPENGIRL_SKINMAT)
            -- can diff its own per-face resolution against HS's. Same expr the A1 oracle appended.
            let !matKey = canonicalMaterialKey texUUID te needsUV needsColor needsFBGlow alphaMask gltfXf
            -- A1 step-3 oracle: append THIS face's canonical material key in emit
            -- order (gated on the shadow capture). Once per emitted visible face == one C++ slot.
            case dlfDrawbuildShadowCap of
              Just _  -> modifyIORef' g_matKeyEmitRef (matKey :)
              Nothing -> pure ()
            faceColor <- GoldHighlight.applyGoldTint (soFullID so) faceColorRaw
            mh' <- if not (isNull texUUID)
              then do
                let uuidKey = uuidBytes texUUID
                if needsUV || needsColor || needsFBGlow || gltfXf /= Nothing
                  then do
                    let varKey = uuidKey
                          <> (if needsUV then teUVKey (maybe undefined id te) else BS.empty)
                          <> (if needsColor then teColorKey (maybe undefined id te) else BS.empty)
                          <> (if needsFBGlow then maybe BS.empty teFBGlowKey te else BS.empty)
                          <> (if alphaMask then "AM" else BS.empty)
                          -- Foliage soft-blend: a non-opaque WORLD-mesh alpha
                          -- mode must NOT collide with the same texture used
                          -- opaque elsewhere — discriminate the cache key.
                          <> (if faceIsAlphaMode
                                then BS8.pack ("WA" ++ show (alphaModeToWord32 faceAlphaMode))
                                else BS.empty)
                          <> (case gltfXf of
                                Just k  -> BS8.pack ("KX" ++ show k)
                                Nothing -> BS.empty)
                    uvc <- readIORef dlfUvMatRef
                    case Map.lookup varKey uvc of
                      Just mh -> pure mh
                      Nothing -> do
                        texH <- BS.useAsCString uuidKey $ \uuidPtr ->
                          rendererLookupTexture (castPtr uuidPtr)
                        if texH == INVALID_TEXTURE
                          then pure dlbPrimMat
                          else do
                            mh <- case gltfXf of
                              -- PBR KHR transform replaces TE uv handling
                              -- (45°-diamond fix; khrToCenterXform = the
                              -- documented glTF→shader pivot conversion).
                              Just k
                                | faceIsAlphaMode -> createTexturedMaterialWithColorXformA
                                                       texH faceColor (khrToCenterXform k)
                                                       faceAlphaMode faceAlphaCutoff
                                | otherwise -> createTexturedMaterialWithColorXform
                                                 texH faceColor (khrToCenterXform k)
                              Nothing
                                | alphaMask -> createTexturedMaterialWith texH faceColor (if needsUV then te else Nothing) True
                                -- World-foliage soft alpha-blend/mask path.
                                | faceIsAlphaMode -> case (needsUV, needsColor) of
                                    (True, _)      -> createTexturedMaterialWithColorUVA texH faceColor (maybe undefined id te) faceAlphaMode faceAlphaCutoff
                                    (False, _)     -> createTexturedMaterialWithColorA texH faceColor te faceAlphaMode faceAlphaCutoff
                                | otherwise -> case (needsUV, needsColor) of
                                    (True, True)   -> createTexturedMaterialWithColorUV texH faceColor (maybe undefined id te)
                                    (True, False)  -> createTexturedMaterialWithUV texH (maybe undefined id te)
                                    (False, _)     -> createTexturedMaterialWithColor texH faceColor te
                            rememberMaterial dlfUvMatRef varKey mh
                            pure mh
                  else do
                    let uuidKey' = uuidKey
                          <> (if alphaMask then "AM" else BS.empty)
                          -- Foliage soft-blend: non-opaque WORLD-mesh variant
                          -- must not collide with the opaque texH-keyed cache.
                          <> (if faceIsAlphaMode
                                then BS8.pack ("WA" ++ show (alphaModeToWord32 faceAlphaMode))
                                else BS.empty)
                    umc <- readIORef dlfUuidMatRef
                    case Map.lookup uuidKey' umc of
                      Just mh -> pure mh
                      Nothing -> do
                        texH <- BS.useAsCString uuidKey $ \uuidPtr ->
                          rendererLookupTexture (castPtr uuidPtr)
                        if texH == INVALID_TEXTURE
                          then do
                            when (dlfDiagOn && wasBakedResolved && dlfFrameCount `mod` 300 == 0) $ do
                              putStrLn $ "[MatBind] FALLBACK uuid=" ++ take 8 (uuidToString texUUID) ++ " frame=" ++ show dlfFrameCount
                              hFlush stdout
                            pure dlbPrimMat
                          else if alphaMask
                            then do
                              mh <- createTexturedMaterialWith texH faceColor Nothing True
                              rememberMaterial dlfUuidMatRef uuidKey' mh
                              pure mh
                          else if faceIsAlphaMode
                            then do
                              -- Soft world-foliage alpha: own UUID-keyed entry,
                              -- NOT inserted into the texH-shared opaque cache.
                              mh <- createTexturedMaterialWithColorA texH faceColor te faceAlphaMode faceAlphaCutoff
                              rememberMaterial dlfUuidMatRef uuidKey' mh
                              pure mh
                            else do
                              mc <- readIORef dlfMatRef
                              case Map.lookup texH mc of
                                Just mh -> do
                                  rememberMaterial dlfUuidMatRef uuidKey' mh
                                  pure mh
                                Nothing -> do
                                  when wasBakedResolved $ do
                                    putStrLn $ "[MatBind] BAKED OK texH=" ++ show texH ++ " uuid=" ++ take 8 (uuidToString texUUID) ++ " frame=" ++ show dlfFrameCount
                                    hFlush stdout
                                  mh <- createTexturedMaterialWithColor texH faceColor te
                                  rememberMaterial dlfMatRef texH mh
                                  rememberMaterial dlfUuidMatRef uuidKey' mh
                                  pure mh
              else do
                let fb = maybe False teGetFullbright te
                    glow = maybe 0 teGlow te
                    emF = if fb then 1.0 + glow * 5.0 else glow * 1.2  -- SL-parity: non-fullbright glow is a SUBTLE halo, not 50% self-emissive (Shinda green-vs-amber root cause)
                    (cr, cg, cb, ca) = faceColor
                -- RND null-tex double-alloc (review 2026-05-29): only allocate the
                -- simple material on the non-fb/glow path. createSimpleMaterial ran
                -- UNCONDITIONALLY and the fb/glow branch then allocated a SECOND
                -- material (rendererCreateMaterial p), discarding the first -> double
                -- leak. NOTE: this path is still per-cache-miss-frame uncached; the
                -- FULL fix (cache keyed by faceColor+fb+glow + drain) needs the
                -- eye-material-style ref threading -- staged in ROUND2 plan.
                if fb || glow > 0
                  then alloca $ \p -> do
                    poke p defaultMaterialParams
                      { mpBaseColor = faceColor
                      , mpMetallic  = 0.0
                      , mpRoughness = 0.6
                      , mpFullbright = fb
                      , mpEmissive  = (emF, emF, emF)
                      , mpDoubleSided = True
                      }
                    rendererCreateMaterial p
                  else createSimpleMaterial faceColor 0.0 0.6
            pure (mh', matKey)

      -- Mesh-asset lookup with snapshot fallback. RIGLEAN: when the outer loop already
      -- resolved the handle ('preMb' = Just), reuse it -- one lookup per object, as before.
      meshBufs <- case preMb of
        Just mb -> pure mb
        Nothing -> case soMeshID so of
          Just mid
            | dlfDrawLoopProfile -> do
                tMl0 <- queryPerformanceCounter
                mb <- lookupMeshWithSnapshot dlbMeshCache dlfMeshSnapshot mid
                tMl1 <- queryPerformanceCounter
                modifyIORef' dlbProfMeshLookRef (+ (tMl1 - tMl0))
                pure mb
            | otherwise -> lookupMeshWithSnapshot dlbMeshCache dlfMeshSnapshot mid
          Nothing  -> pure Nothing

      -- [DCDIAG] attrition: every dispatched object counts as attempted; a mesh
      -- object whose handle did not resolve (CEWarm/CEDownloading/CEFailed/miss)
      -- is the mesh-not-resident attrition class.
      modifyIORef' dcdAttemptedRef (+1)
      when (isJust (soMeshID so) && isNothing meshBufs) $ do
        modifyIORef' dcdNoMeshRef (+1)
        -- [PRIMACTED] WASTED: mesh object whose buffers did not resolve (not GPU-resident);
        -- dispatchPrim produces nothing for it this frame (the soMeshID=Just, meshBufs=Nothing
        -- class is disjoint from the Just-h / prim / sculpt classes below).
        dsInc dlsNWstNoMesh 1
        -- C4-regression fix (2026-06-18): resolved!=drawn detector. This object
        -- HAS a mesh, but the handle did not resolve to drawable HOT — exactly the
        -- class the C4 HOT-only draw silently drops (a WARM mesh returns Nothing).
        -- SAMPLING CAVEAT: this fires inside the per-object loop, which iterates
        -- dlfDrawLoopList, NOT the full visible set on every lane — that list is
        -- the full visible set ONLY on a full-rebuild frame; it is [] on skip lanes
        -- and the frustum-ENTERED delta on the 2Cv2 lane. So the [VIS] mod-30
        -- counter is a TREND detector (it catches a persistently-WARM static on
        -- whichever rebuild/backstop frame lands in the window), NOT a per-frame
        -- per-mesh gauge — a problem confined to a long delta-only stretch could
        -- read low until the next backstop rebuild. Read+reset in [VIS].
        modifyIORef' visibleButWarmSkippedRef (+1)

      -- OVOID-DIAG per-object counters. dlbOvoidDiagOn carries the
      -- enclosing-scope Bool (OPENGIRL_OVOID_DIAG=1) from main.
      when dlbOvoidDiagOn $ case soMeshID so of
        Just mid -> do
          modifyIORef' dlbOvoidMeshTotalRef (+1)
          when (isNothing meshBufs) $ modifyIORef' dlbOvoidMeshAwaitRef (+1)
          mPeek <- peekMesh dlbMeshCache mid
          when (isJust mPeek) $ modifyIORef' dlbOvoidMeshPeekJustRef (+1)
        Nothing -> pure ()

      let allTexWhite = not (null texIDs) && all (== imgWhite) texIDs
          f0Black = case texFaces of
            (t:_) -> teColorR t < 0.02 && teColorG t < 0.02 && teColorB t < 0.02
            _ -> False
          objectInvisible = allTexWhite && f0Black

      let faceInvisible = staticFaceInvisible texFaces texIDs

      -- (Dead post item-2: poArgs / poFns + emitSkinnedSingle / emitSkinnedPerFace,
      -- plus the layerForFace / isBlendFace / isWorldObjForLayer cluster that only
      -- fed poFns, only ever built the skinned-emit closures that dispatchRigged
      -- ignores [_emitSkinnedSingle / _emitSkinnedPerFace]. dispatchRigged uses its
      -- own absorbed emitSkinnedSingle' / emitSkinnedPerFace'. Removed.)

      -- Avatar-root helpers for the skinned path.
      let maybeAvatar = findAvatarParent dlfObjectsRaw so
          -- ══ RESOLVE RELOCATION INC-4 ═════════════════════════════════════
          -- The row's M44 used to be threaded down to here from 'rbVisible'.
          -- The enumeration of who read it found that this was the ONLY place
          -- in the world-render path that ever did — and it is read in exactly
          -- one branch: 'computeAvatarRootM44'\'s @Nothing -> mm@, the case where
          -- the object has NO avatar anywhere in its parent chain, so there is no
          -- avatar root to build one from and the object's OWN matrix is used.
          --
          -- So it is computed here, for that branch, and only for that branch:
          -- Haskell is lazy and 'computeAvatarRootM44' does not force its second
          -- argument on the @Just@ path, which is the overwhelmingly common one
          -- (this is the RIGGED dispatcher — a rigged mesh normally IS worn).
          --
          -- WHY 'buildObjectDraw' (rest pose) IS THE SAME MATRIX, not an
          -- approximation of it: the resolve built the row with
          -- @buildObjectDrawAnimated jointLookup@, and the joint lookup is
          -- consulted in exactly one branch of 'resolveWorldTransformAnimatedGo'
          -- — @soState so > 0 && soPCode parent == llPcodeAvatar@, at some hop of
          -- the parent walk. Reaching this line at all means 'findAvatarParent'
          -- found no avatar at ANY hop, so that branch is taken at no hop, so the
          -- lookup is never consulted, so 'noJointLookup' produces the identical
          -- result. Same objects map (@dlfObjectsAngVel@ is the angVel-applied
          -- snapshot the resolve read), same record, same code path.
          --
          -- @Nothing@ (orphan child / HUD attachment / >64-deep chain) is what the
          -- resolve ALSO returns Nothing for — such an object is not in the
          -- resolve's emit set and therefore not in this list; identity is an
          -- unreachable filler, not a silent wrong transform.
          ownRootM44 = case buildObjectDraw dlfObjectsAngVel so of
                         Just (m, _, _) -> m
                         Nothing        -> columnMajorToM44 []
          -- SKELETON OWNER (lane-PET H1): this full dispatcher is a diag arm (dlsNActRig, ~0
          -- in production); owners get their root from the S4 skin-state feed
          -- (ownerRootM44), so no owner branch is spent here.
          avatarRootM44 = computeAvatarRootM44
            maybeAvatar ownRootM44 dlfMyAgentID dlfOwnPredPos dlfOwnBodyRot
            (maybe 0 (\av -> Map.findWithDefault 0 (soFullID av) dlfAvatarRootDz) maybeAvatar)
          resolveBakedTex = resolveBakedTexFromAvatar maybeAvatar

      -- Step 2 (don't-show-untextured gate, env OPENGIRL_HIDE_UNTEXTURED): skip
      -- EMITTING a draw for a NON-RIGGED object (static mesh / prim / sculpt) until
      -- EVERY real texture it references is actually GPU-resident — the SAME strong
      -- 'rendererLookupTexture' /= INVALID post-upload signal the avatar gate uses.
      -- The previous code keyed on dlfResolvedTex (snapshotResolvedTextures =
      -- CEUploaded, the cache's "download done" flag that fires BEFORE the engine
      -- upload — the 1bf2b9b too-early trap) AND used `any` (one texture done →
      -- show), so a building drew gray before its textures hit the GPU. Now: hide
      -- until ALL real textures are GPU-uploaded OR terminally failed (in
      -- dlfFailedTex — the failed-exemption so a 403/broken texture never hides the
      -- object forever). Colored prims (no real texture) never hide. The mesh is
      -- still touched (kept in the protect set); the prevGpuUploads draw-cache
      -- invalidation re-emits it the frame its texture uploads. RIGGED meshes
      -- (avatars) are gated separately via 'avatarGated'/readyMap.
      -- (non-rigged skipUntextured gate REMOVED 2026-06-28: the Haskell non-rigged emit
      -- is gone, so the C++ build owns texture-residency gating. Rigged uses avatarGated.)

      -- STAGE 2 avatar load-gating (env OPENGIRL_AVATAR_LOAD_GATE, default OFF):
      -- hold EVERY draw belonging to an avatar root that is not fully loaded
      -- (HOLD-FOR-ALL). 'avatarGated' is True ONLY for objects parented to an
      -- avatar whose root is tracked-but-not-ready and is NOT the self avatar —
      -- so non-avatar world objects (maybeAvatar = Nothing) are NEVER gated, and
      -- with the gate OFF it short-circuits to False (readyMap is empty). The
      -- mesh has already been touched above (kept protected + still loading).
      -- ARC A1: self is exempt UNLESS dlfSelfBlockZero (then self is gated like any
      -- other avatar — held until complete, never bare).
      -- FPS mouselook (F4): hard-hide EVERY draw parented to the SELF avatar root
      -- (body + attachments) so the first-person view isn't blocked by our own
      -- avatar. Independent of the load-gate/readyMap — self is hidden outright
      -- while mouselook is active. Only the self root is matched; other avatars
      -- are untouched. Off => the term is False => no behaviour change.
      let selfHidden = dlfHideSelfAvatar && case maybeAvatar of
            Just av -> soFullID av == dlfMyAgentID
            Nothing -> False
          avatarGated = selfHidden || (dlfGateRigged && case maybeAvatar of
            Just av -> (dlfSelfBlockZero || soFullID av /= dlfMyAgentID)
                    && Map.lookup (soLocalID av) readyMap == Just False
            Nothing -> False)

      case meshBufs of
        Just h ->
          do tP0 <- dsNow   -- PRIMSPLIT rung 0b: pre-branch block (dlsPrimPre)
             rigged <- mbGetIsRigged h
             -- Mark mesh touched + add to per-frame visible set — RIGGED/avatar meshes
             -- ONLY. Non-rigged residency last_used_frame is driven by the MeshEviction
             -- frustum-query batch touch (a superset of the drawn set; avatars excluded),
             -- so the per-object non-rigged touch was RETIRED (Ship-of-Theseus draw-loop
             -- removal, 2026-06-28). Rigged/avatar meshes are NOT in the frustum query, so
             -- they always touch here.
             when rigged $
               forM_ (soMeshID so) $ \mid_ -> do
                 touchMesh dlbMeshCache mid_
                 modifyIORef' dlbVisibleThisFrameRef (Set.insert mid_)
             -- Rigged-only filter: cache this object's non-rigged classification so the
             -- outer loop can SKIP dispatchPrim for it next frame (keyed by meshID; a swap
             -- re-classifies since the cached meshID won't match). Rigged -> drop stale entry.
             forM_ (soMeshID so) $ \mid_ ->
               if rigged
                 then modifyIORef' g_nonRiggedClassRef (Map.delete objLID)
                 else modifyIORef' g_nonRiggedClassRef (Map.insert objLID mid_)
             tP1 <- dsNow
             dsAcc dlsPrimPre tP0 tP1
             if rigged
               then if avatarGated || dlfRetained2C
                      -- HELD avatar OR Stage 2C resident rigged: emit no skinned
                      -- draw. Keep the per-object scene-graph Phase-4 count at
                      -- exactly 0 by syncing the start ref to the current SDC
                      -- index (an ungated rigged dispatch would set this itself;
                      -- a held one must, else a stale start re-adds the previous
                      -- avatar's skinned draws under this object's node — a real
                      -- hazard when many avatars are held in a row during
                      -- cold-load). Under 2C the rigged attachment stays
                      -- engine-resident from the last full rebuild (v1 limitation).
                      then do modifyIORef' dcdGatedRef (+1)
                              -- [PRIMACTED] WASTED: held/gated (2C-retained or avatar-gated)
                              -- rigged mesh — emits no skinned draw this frame.
                              dsInc dlsNWstHeldRig 1
                              when (dlfSgMode && dlfSgAddEnabled) $
                                peek dlfSdcIdxPtr >>= writeIORef dlbCurSgSdcStartRef
                      else if loopDeleteEnabled && not skinOwnShadowEnabled
                        then do
                          -- ★ STEP-7 FULL DELETE: the engine self-build
                          -- (buildRiggedSkinInputSelf) owns EVERY skinned body draw;
                          -- dispatchRigged (palette/invBind/pid/material/emit) does NOT
                          -- run. Its load-bearing side-effects are re-homed: invBind
                          -- build+feed (D) + joint-pos overrides (N2) + pid mint (#6) +
                          -- restW birth/refill (C) live in the OpenGirl pre-passes; the
                          -- effect that must keep the loop's exact position+gating
                          -- (live-branch only) stays here:
                          --   H. [HeadDiag] SEEN counters — keeps the watchdog live
                          -- sdc-start sync = held-branch discipline (HS emits ZERO skinned
                          -- draws for this object; a stale start would re-add the previous
                          -- avatar's ranges under this object's node).
                          -- SHADOW=1 (diagnostic) re-enters the full dispatch so PHASE-1
                          -- can diff the engine self-build against the live HS reference.
                          tStub0 <- dsNowP dlfDrawLoopProfile   -- PRIMSPLIT rung 0b: shared stamp point
                          modifyIORef' dcdRiggedRef (+1)
                          -- [PRIMACTED] rigged loop-delete stub (the DEFAULT rigged path):
                          -- the engine self-build owns the skinned draw; the Haskell stub does
                          -- head-diag bookkeeping (legitimately dynamic — avatars
                          -- animate every frame, so NOT the delta-cache's static target).
                          dsInc dlsNRigStub 1
                          nJointsSkin <- fromIntegral <$> mbGetSkinJointCount h
                          let !meshClass = classifyMesh texIDs nJointsSkin
                              isHeadPart = mcIsMeshHeadPart meshClass
                          modifyIORef' hdRiggedSeenRef (+1)
                          when isHeadPart $ modifyIORef' hdMeshHeadSeenRef (+1)
                          when (mcIsBodyDetail meshClass) $ modifyIORef' hdBodySeenRef (+1)
                          when (dlfSgMode && dlfSgAddEnabled) $
                            peek dlfSdcIdxPtr >>= writeIORef dlbCurSgSdcStartRef
                          tStub1 <- dsNowP dlfDrawLoopProfile
                          dsAcc dlsPrimStub tStub0 tStub1   -- PRIMSPLIT rung 0b (slab; 0 when both flags off)
                          when dlfDrawLoopProfile $
                            modifyIORef' dlbProfStubRef (+ (tStub1 - tStub0))
                        else do
                          modifyIORef' dcdRiggedRef (+1)
                          -- [PRIMACTED] ACTED: rigged full dispatch (palette/pid/LOD skinning
                          -- work). Diagnostic arm only (OPENGIRL_LOOPDELETE=0 / _SKINOWN_SHADOW=1);
                          -- ~0 in a production leg where the stub branch above carries rigged.
                          dsInc dlsNActRig 1
                          dispatchRigged so h dist maybeAvatar avatarRootM44 resolveBakedTex
                            texIDs texFaces renderMats gltfOverrides faceInvisible
                            getMaterialForFace''
                            objLID objMeshStr
               else
                      -- Non-rigged STATIC mesh: the draw BUILD is C++-owned + UNCONDITIONAL
                      -- (engine_build_nonrigged_draws_add_to_graph; NRRETAIN draw-loop deletion
                      -- 2026-06-28). The MeshEviction frustum batch keeps it resident; the Haskell
                      -- emit (skipUntextured / material resolve / dispatchStatic) is GONE. Count
                      -- it (DCDIAG total preserved).
                      do modifyIORef' dcdStaticRef (+1)
                         -- [PRIMACTED] ACTED: reaching dispatchPrim for a non-rigged mesh means
                         -- it was NOT skipNR'd, i.e. this is a first-sighting or meshID-swap that
                         -- (re)writes g_nonRiggedClassRef (:4645) so the outer loop SKIPS it next
                         -- frame. A persistent static mesh acts ONCE then never re-enters.
                         dsInc dlsNActClass 1
        Nothing ->
          when (isNothing (soMeshID so)) $ do
              -- Prim/sculpt: the draw BUILD is C++-owned + UNCONDITIONAL (NRRETAIN draw-loop
              -- deletion 2026-06-28). The Haskell emit (skipUntextured / dispatchSculpt /
              -- dispatchVolumetric) is GONE. DO generate+cache the prim's real volume so the
              -- engine registers exact geometry (not the too-low fallback cube; the cobblestone
              -- fix). Plain prims only; sculpts have their own engine lane. Count it (DCDIAG total).
              modifyIORef' dcdStaticRef (+1)
              -- [PRIMACTED] WASTED: a sculpt has its own engine lane; dispatchPrim does no
              -- volume work for it. Prim volume acted/wasted is counted inside ensureVolumeCached.
              when (soIsSculpt so) $ dsInc dlsNWstSculpt 1
              when (not (soIsSculpt so)) $ do
                -- [LAMPPROBE 2026-08-18] diagnostic (OPENGIRL_LAMPPROBE=1, default OFF):
                -- record HIT/MISS + vp + per-step frames for lampshade-family prims.
                -- Sibling-module NOINLINE call (cliff rule); no-op when disabled.
                vc0 <- readIORef dlbVolCacheRef
                lampProbeGen objLID (wcx, wcy, wcz) (soVolume so)
                  (Map.member (soVolume so) vc0)
                ensureVolumeCached dlbCtx objLID (soVolume so)

    -- == Rigged-mesh dispatcher: absorbs Wave-2-deferred
    -- emitSkinnedSingle' + emitSkinnedPerFace'.
    dispatchRigged so h dist maybeAvatar avatarRootM44 resolveBakedTex
                   texIDs texFaces renderMats gltfOverrides faceInvisible
                   getMaterialForFace''
                   objLID objMeshStr = do
      -- Skinned picking hash (engineRegisterSkinInput + the SDC hash array) is the
      -- only live objHoverHash consumer for rigged meshes; compute it locally now
      -- that the per-object loop binding is gone. Same formula as uuidToMeshHashCpp.
      let objHoverHash = uuidToMeshHash (soFullID so)
      modifyIORef' dlbDiagDcRiggedRef (+1)
      dlbPokePhase 34  -- rigged mesh section
      let avRadius = let (sx,sy,sz) = (soScaleX so, soScaleY so, soScaleZ so)
                     in sqrt (sx*sx + sy*sy + sz*sz) / 2.0
      let avatarUUID = case maybeAvatar of
            Just av -> soFullID av
            Nothing -> nullUUID
      -- Crowd-pressure rigged LOD (60-FPS arc L4): deeper crowd ranks select
      -- LOD as if 2-4x farther — the synth-decimated tiers carry most of the
      -- crowd while the nearest-K avatars stay full quality. Bias 1.0 when
      -- the map is empty (feature off / solo scene) = byte-identical legacy.
      lodBias <- Map.findWithDefault 1.0 avatarUUID <$> readIORef dlbAvatarLodBiasRef
      tSelA <- if dlfDrawLoopProfile then queryPerformanceCounter else pure 0
      -- EOD sub-slice 2 (OPENGIRL_EOD_DRAWREC): when ON, the ENGINE drives the LOD
      -- pick + reconstructs (objRadius, effDistance, effRadius) from RAW scale +
      -- the biased distance, deleting Haskell's effDist/effRad compute + the
      -- alloca x5 + 5-peek marshal. We pass the SAME (dist*lodBias) distance the
      -- OFF path feeds selectLODBuffers, and the raw scale (sx,sy,sz) — the engine
      -- computes objRadius = sqrt(Sum scale^2)/2 == 'avRadius' by construction, so
      -- the pick is bit-identical (proven by the sub-slice-1 oracle). Flag-OFF =
      -- the EXACT previous call, byte-identical / reversible.
      (mvb, mib, mic, mRanges) <-
        if eodDrawRecEnabled
          then selectLODBuffersEngine (soScaleX so) (soScaleY so) (soScaleZ so)
                                      (dist * lodBias) h
          else selectLODBuffers (dist * lodBias) avRadius h
      tSelB <- if dlfDrawLoopProfile then queryPerformanceCounter else pure 0
      when dlfDrawLoopProfile $ modifyIORef' dlbProfSelLODRef (+ (tSelB - tSelA))
      -- DRAW-RECORD oracle (ADDITIVE, mod-31-gated, flag-off => no-op): record this
      -- rigged object's LOD pick. effDistance/effRadius reproduce selectLODBuffers'
      -- INTERNAL choice (MeshCache.hs:247-248) for the EXACT inputs it just used
      -- ('dist*lodBias' / avRadius); the engine reconstructs objRadius from the raw
      -- scale + effDistance from 'dist*lodBias' (== what the selector saw) under
      -- drawRecRiggedDistanceLod. Key = objLID*256+0 (object base, slot 0): the LOD
      -- pick is per-OBJECT (mic is the whole-object index count), so one record per
      -- object, not per submesh-slot. lodBias guardrail asserted == 1.0 inside.
      when (drawRecOracleEnabled && dlfFrameCount `mod` 31 == 0) $ do
        let hsDist   = dist * lodBias
            hsEffDist = if drawRecRiggedDistanceLod then hsDist     else 0.0
            hsEffRad  = if drawRecRiggedDistanceLod then max 0.5 avRadius else 0.5
            sx = soScaleX so; sy = soScaleY so; sz = soScaleZ so
        -- SAFETY NET (sub-slice 2): the oracle's Haskell REFERENCE must stay an
        -- INDEPENDENT Haskell pick even when production uses the engine pick, so
        -- the compare is engine-production-vs-Haskell-reference, NOT a tautology.
        -- When EOD is ON, 'mic' came from the engine; recompute Haskell's own pick
        -- via the UNCHANGED selectLODBuffers and feed THAT as the reference ic.
        -- When EOD is OFF, 'mic' already IS the Haskell pick (zero extra FFI).
        hsRefIc <- if eodDrawRecEnabled
                     then do (_,_,ic',_) <- selectLODBuffers hsDist avRadius h; pure ic'
                     else pure mic
        drawRecOracleRecord (drawRecKeyNormal objLID 0) h
          hsEffDist hsEffRad sx sy sz hsDist
          drawRecRiggedDistanceLod lodBias hsRefIc
      nJointsSkinW <- mbGetSkinJointCount h
      let nJointsSkin = fromIntegral nJointsSkinW :: Int
          localID = soLocalID so
      -- OPENGIRL_GPU_SKIN_SPLIT: true only on the immediate-mode rigged path (split
      -- ON). Drives BOTH getOrBuildPalette's skipBake (compute worldMats, skip
      -- the legacy bake) AND the split-palette build below.
      -- Split-retained (2026-06-11): the (not dlfSgMode) hard gate is GONE —
      -- scene-graph records now carry (restW pid, per-mesh invBind ptr) and
      -- the shader multiplies on the GPU. The old gate existed because sg
      -- records carried BAKED palettes (restW×invBind pre-multiplied); under
      -- split the registered palette IS restW, so no double-multiply. No-skin
      -- meshes still fall back to baked + null invBind = legacy sentinel.
      let useSplitHere = gpuSkinSplitEnabled && nJointsSkin > 0
      meshPalettePtr <- if nJointsSkin > 0
        then do
          tp0 <- queryPerformanceCounter
          let meshUUIDForPalette = case soMeshID so of
                Just u  -> u
                Nothing -> nullUUID
          p <- PE.getOrBuildPalette dlbPaletteEngineCtx avatarUUID meshUUIDForPalette h useSplitHere
          tp1 <- queryPerformanceCounter
          modifyIORef' dlfPaletteTimeRef (+ (tp1 - tp0))
          when (p == nullPtr) $ do
            putStrLn $ "!!! PALETTE-NULL obj=" ++ show objLID ++ " av=" ++ maskAvatarId (uuidToString avatarUUID)
            hFlush stdout
          pure p
        else pure (peBonePalettePtr dlbPaletteEngineCtx)
      (jointMatPtr, invBindPtr) <-
        if useSplitHere
          then do
            -- Stable mesh identity for the handle-recycling guard inside
            -- (MeshBuffersH addresses recycle on evict→alloc).
            let meshUUIDSplit = case soMeshID so of
                  Just u  -> u
                  Nothing -> nullUUID
            (rw, ib) <- PE.getOrBuildSplitPalettes dlbPaletteEngineCtx avatarUUID meshUUIDSplit h
            pure $! if rw == nullPtr then (meshPalettePtr, nullPtr) else (rw, ib)
          else pure (meshPalettePtr, nullPtr)
      -- Phase 4: scene-graph skinned palette prep (gated by the frame's Add gate).
      -- Mints/refreshes the per-avatar palette pid that a2RegisterSingle/PerFace
      -- forward to the C++ add-to-graph via retPid (dlbCurSgPaletteIdRef). The old
      -- sdcStart/avatarLID captures fed the deleted Haskell skinned add — removed.
      when (dlfSgMode && dlfSgAddEnabled) $ do
        palId' <-
          if invBindPtr /= nullPtr
            then do
              -- STEP-7 7a (additive, write-only): publish this mesh's invBind to the
              -- engine table (content-addressed, build-once; fed per-frame here —
              -- idempotent same-ptr write — and relocated to a true build-once site
              -- at the flip). g_riggedMeshInvBind feeds the 7c self-enumeration.
              engineRiggedMeshSetInvbind (uuidBytes (maybe nullUUID id (soMeshID so)))
                (ptrToWordPtr invBindPtr) (fromIntegral (peNumBones dlbPaletteEngineCtx))
              -- Split-retained: ONE pid per AVATAR, registered on the restW
              -- palette (jointMatPtr == the avatar's restW under split). The
              -- pre-pass refreshes it once per avatar per frame. All of an
              -- avatar's split draws share this pid → the engine joint-SSBO
              -- pointer-dedup collapses them to one palette copy.
              avPids <- readIORef dlbSgAvatarPidRef
              case Map.lookup avatarUUID avPids of
                Just pid -> pure pid
                Nothing
                  -- #6 ISOLATION oracle: refuse to mint from the loop so the
                  -- pre-pass is proven the sole minter. pid 0 flows to
                  -- a2Register → commit; commitPidZero catches it iff the
                  -- pre-pass failed to populate this avatar before the loop.
                  -- (The decision upsert below is unaffected.)
                  | pidMintIsolateEnabled -> do
                      -- #6 residual-gap diag: this avatar's pid was NOT pre-minted
                      -- (the loop would mint it → under isolate it drops = addPidZero).
                      -- Report each DISTINCT missed objLID once to characterize the
                      -- residual (persistent class vs transient enter-lag).
                      let gapLid = soLocalID so
                      rep <- readIORef g_pidGapReported
                      unless (Set.member gapLid rep) $ do
                        modifyIORef' g_pidGapReported (Set.insert gapLid)
                        putStrLn $ "[PIDMINT-GAP] av=" ++ maskAvatarId (uuidToString avatarUUID)
                          ++ " objLID=" ++ show gapLid
                          ++ " parentLID=" ++ show (soParentID so)
                          ++ " isAvObj=" ++ show (avatarUUID == soFullID so)
                        hFlush stdout
                      pure 0
                  | otherwise -> do
                      pid <- rendererPaletteRegister jointMatPtr (fromIntegral (peNumBones dlbPaletteEngineCtx))
                      modifyIORef' dlbSgAvatarPidRef (Map.insert avatarUUID pid)
                      -- S1a (OPENGIRL_PALGATHER_CPP): populate the engine gather source
                      -- for this avatar's palette AT MINT so the very first frame's
                      -- cold-fill transposes from the live worldMats (not the just-
                      -- registered heap). worldMatsBuf is validly posed by the
                      -- getOrBuildSplitPalettes precondition. Additive — gather-OFF skips.
                      when PE.palGatherCppEnabled $ do
                        wmBuf <- PE.getOrAllocWorldMatsBuf dlbPaletteEngineCtx avatarUUID
                        rendererPaletteUpdateGather pid wmBuf 0 (fromIntegral (peNumBones dlbPaletteEngineCtx))
                      pure pid
            else do
              -- Legacy / no-skin: baked per-(mesh,avatar) pid, pre-pass
              -- refreshes via the engine-retained entry loop (now small —
              -- only no-skin draws land here under split).
              let cacheKey' = (h, avatarUUID)  -- Ptr-first key order (see PaletteEngineCtx)
              sgPalCache' <- readIORef dlbSgPaletteIdCacheRef
              case Map.lookup cacheKey' sgPalCache' of
                Just pid -> do
                  rendererPaletteUpdate pid meshPalettePtr (fromIntegral (peNumBones dlbPaletteEngineCtx))
                  pure pid
                Nothing -> do
                  pid <- rendererPaletteRegister meshPalettePtr (fromIntegral (peNumBones dlbPaletteEngineCtx))
                  modifyIORef' dlbSgPaletteIdCacheRef (Map.insert cacheKey' pid)
                  pure pid
        writeIORef dlbCurSgPaletteIdRef palId'
      let skinnedMM = avatarRootM44
      let !meshClass = classifyMesh texIDs nJointsSkin
          isNonSentinel       = mcIsNonSentinel meshClass
          isBodyDetail        = mcIsBodyDetail meshClass
          isMeshHeadPart      = mcIsMeshHeadPart meshClass
          isMeshClothing      = mcIsMeshClothing meshClass
          isRiggedFallthrough = mcIsRiggedFallthrough meshClass
      -- [HeadDiag] SEEN counters: one per rigged mesh that REACHED the dispatcher
      -- (classified, palette built). Whether it then EMITS is counted in the emit
      -- helpers; the seen/emit gap localizes the drop to the Haskell emit gate.
      modifyIORef' hdRiggedSeenRef (+1)
      when isMeshHeadPart $ modifyIORef' hdMeshHeadSeenRef (+1)
      when isBodyDetail   $ modifyIORef' hdBodySeenRef (+1)
      -- Clothing alpha-transparency (sheer clothing): eligible = flag ON + this is
      -- mesh CLOTHING (never body/head/sentinel — the missing-heads footgun). A garment
      -- mesh with ANY deliberately-sheer face (TE alpha 0.01..1.0) routes the WHOLE mesh
      -- to the forward transparent pass (per-mesh — the A2/production register carries
      -- one layer per mesh); its sheer faces also get alpha-blend materials (per-face).
      let clothingAlphaEligible = clothingAlphaEnabled && isMeshClothing
                                  && not (isBodyDetail || isMeshHeadPart || isRiggedFallthrough)
          meshHasSheer = clothingAlphaEligible && any
            (\fi -> let a = if fi < length texFaces then teColorA (texFaces !! fi) else 1.0
                    in a >= 0.01 && a < 1.0) [0 .. length texFaces - 1]
          effSkinLayer base = if meshHasSheer then RenderTransparent else base
      let getMaterialBaked = getMaterialForFace'' resolveBakedTex (isBodyDetail || isMeshHeadPart || isMeshClothing || isRiggedFallthrough) isMeshHeadPart clothingAlphaEligible
      let skinnedFaceInvisible' = DL.skinnedFaceInvisible
            meshClass nJointsSkin texFaces texIDs faceInvisible
          meshHeadLayerPerFace = effSkinLayer (meshHeadLayerForFace meshClass)

      -- == A2 Stage-b slice-1 (OPENGIRL_DRAWBUILD_SHADOW) skinned-draw oracle ==
      -- Capture the Haskell-poked SDC keyed by its SDC array slot AND register the
      -- same per-emit inputs to C++ so engine_build_skinned_draws can reassemble +
      -- diff. ARMED only on the shadow frame (g_skinShadowArmed); off-frame these
      -- are a single-bool no-op so flag-off is byte-identical. Column-major flatten
      -- matches the SkinnedDrawCommand Storable poke (Types.hs) + the C++ poke.
      let a2AvatarLID' = case maybeAvatar of
            Just av -> soLocalID av
            Nothing -> objLID
          mmColMajor (V4 (V4 r00 r01 r02 r03)
                         (V4 r10 r11 r12 r13)
                         (V4 r20 r21 r22 r23)
                         (V4 r30 r31 r32 r33)) =
            [ r00, r10, r20, r30
            , r01, r11, r21, r31
            , r02, r12, r22, r32
            , r03, r13, r23, r33 ]
          -- Capture the actual HS SDC poked at this slot (read it back from the
          -- array to guarantee byte-fidelity with what the engine sees).
          a2CaptureSDC slot = do
            armed <- readIORef g_skinShadowArmed
            when armed $ do
              sdc <- peekElemOff (deSdcArray dlfDrawEmitCtx) slot
              modifyIORef' g_skinRecCapRef (Map.insert (fromIntegral slot) (a2AvatarLID', sdc))
          -- Register one SINGLE-mode emit unit (mode 0). baseSlot = the SDC slot.
          -- Armed by the oracle (g_skinShadowArmed) OR production (g_skinProdArmed)
          -- — the PRODUCTION submit consumes these registered inputs.
          a2RegisterSingle baseSlot smm vb ib mat matKey totalIdx layer jc jmp ibp = do
            armed <- (||) <$> readIORef g_skinShadowArmed <*> readIORef g_skinProdArmed
            -- Forward the per-object pid + meshId base + purge range so the C++
            -- add-to-graph can route to the retained scene-graph lane. The pid was
            -- minted in the Phase-4 prep block (dlbCurSgPaletteIdRef). 0 pid (prep
            -- not run) => the C++ add-to-graph skips this unit.
            retPid <- readIORef dlbCurSgPaletteIdRef
            -- 7d FLIP: suppress the Haskell body registration — the engine self-builds
            -- this body draw (engine_build_skinned_draws_own). Flip-off = unchanged.
            when (armed && not skinOwnFlipEnabled) $
              engineRegisterSkinInput a2AvatarLID' (fromIntegral baseSlot) 0
                vb ib (mmColMajor smm) (renderLayerToWord32 layer) 0
                jc (ptrToWordPtr jmp) (ptrToWordPtr ibp) objHoverHash
                retPid (fromIntegral objLID * 256) 256
                [0] [fromIntegral totalIdx] [1] [mat]
            -- STEP-7 7b/7d: upsert this mesh's decision (mode 0 single) — the engine
            -- self-enum reads it (shadow OR flip). Default-off so neither-flag = identical.
            when (armed && (skinOwnShadowEnabled || skinOwnFlipEnabled)) $
              -- OCCL FIX v2: feed Haskell's EXACT resident vb+ib + the single full index range so the
              -- engine self-build is bit-identical (it bypasses its own LOD pick when occlVb/=0).
              engineRiggedSetDecisions (fromIntegral objLID) a2AvatarLID' 0
                (renderLayerToWord32 layer) 1 [1] [mat] [0] [fromIntegral totalIdx]
                1 ib vb (fromIntegral totalIdx) [matKey]
          -- Register one PER-FACE emit unit (mode 1). baseSlot = the SDC slot of
          -- the FIRST emitted (visible, non-empty) face. faceData = all faces in
          -- face order, each (start, count, visibleBit, faceMaterial). visBit/
          -- material are the load-bearing classifier + getMaterialBaked decisions,
          -- computed Haskell-side and passed as data.
          a2RegisterPerFace baseSlot smm vb ib residentIC layer jc jmp ibp faceData = do
            armed <- (||) <$> readIORef g_skinShadowArmed <*> readIORef g_skinProdArmed
            -- A3 retain: same per-object pid + meshId base + purge range as the
            -- single-mode register. The C++ add-to-graph computes per-face meshIds as
            -- base + (emitSlot - baseSlot), mirroring the Haskell body add.
            retPid <- readIORef dlbCurSgPaletteIdRef
            -- 7d FLIP: suppress the Haskell body registration (engine self-builds it).
            when (armed && not skinOwnFlipEnabled) $
              engineRegisterSkinInput a2AvatarLID' (fromIntegral baseSlot) 1
                vb ib (mmColMajor smm) (renderLayerToWord32 layer) 0
                jc (ptrToWordPtr jmp) (ptrToWordPtr ibp) objHoverHash
                retPid (fromIntegral objLID * 256) 256
                [ fromIntegral s | (s,_,_,_,_) <- faceData ]
                [ fromIntegral c | (_,c,_,_,_) <- faceData ]
                [ v               | (_,_,v,_,_) <- faceData ]
                [ m               | (_,_,_,m,_) <- faceData ]
            -- STEP-7 7b/7d: upsert this mesh's decision (mode 1 per-face) — LOD-independent
            -- faceVisible/faceMaterial in FACE order; the engine reads faceStart/faceCount
            -- from its own selected LOD. Read by the engine self-enum (shadow OR flip).
            when (armed && (skinOwnShadowEnabled || skinOwnFlipEnabled)) $
              -- OCCL FIX: carry the per-face ib RANGES (faceData start/count, in the SAME
              -- ib-space the emit used: filtered fib for occlusion, mib otherwise), the ib
              -- handle (occlIb), and the resident full IC (occlEic=residentIC=mic). The engine
              -- self-build then reproduces THIS exact draw (decision/filtered-space) instead of
              -- pairing these visBits with its own LOD's full-space ranges (the invisible-body bug).
              engineRiggedSetDecisions (fromIntegral objLID) a2AvatarLID' 1
                (renderLayerToWord32 layer) (fromIntegral (length faceData))
                [ v | (_,_,v,_,_) <- faceData ] [ m | (_,_,_,m,_) <- faceData ]
                [ fromIntegral s | (s,_,_,_,_) <- faceData ] [ fromIntegral c | (_,c,_,_,_) <- faceData ]
                1 ib vb residentIC [ k | (_,_,_,_,k) <- faceData ]

      -- STEP-7 7a (additive, write-only): publish this avatar's per-frame skin state
      -- (render-Z/self-predicted root M44 + minted restW pid + crowd lodBias +
      -- numBones) to the engine table the 7c self-enumeration reads. Last-write-wins
      -- per avatar root LID (idempotent across the avatar's meshes). gated=0: a gated
      -- avatar is held in dispatchPrim and never reaches dispatchRigged, so ABSENCE
      -- from the table is equivalent to gated.
      when (dlfSgMode && dlfSgAddEnabled) $ do
        avPid7a <- readIORef dlbCurSgPaletteIdRef
        engineAvatarSkinStateSet a2AvatarLID' (mmColMajor skinnedMM) avPid7a
          lodBias (fromIntegral (peNumBones dlbPaletteEngineCtx)) 0

      -- ABSORBED Wave-2-deferred helper: emitSkinnedSingle'
      let emitSkinnedSingle' smm vb ib totalIdxCount = when (not loopDeleteEnabled || skinOwnShadowEnabled) $ do
            when (dlfDiagOn && dlfTpDiagFire && nJointsSkin >= 26) $ do
              let fTex = if 0 < length texIDs then take 8 (uuidToString (texIDs !! 0)) else "none"
                  fAlpha = if 0 < length texFaces then show (teColorA (texFaces !! 0)) else "?"
                  cls | isBodyDetail = "BODY"
                      | isMeshHeadPart = "HEAD"
                      | isMeshClothing = "CLOTH"
                      | nJointsSkin >= 26 = "RIGGED"
                      | otherwise = "OTHER"
                  vis = not (skinnedFaceInvisible' 0)
              putStrLn $ "[TP-SKIN1] obj=" ++ show (soLocalID so)
                ++ " j=" ++ show nJointsSkin ++ " cls=" ++ cls
                ++ " sentinel=" ++ show (not isNonSentinel)
                ++ " tex=" ++ fTex ++ " alpha=" ++ fAlpha
                ++ " vis=" ++ show vis
                ++ " mesh=" ++ maybe "none" (take 8 . uuidToString) (soMeshID so)
              hFlush stdout
            when (dlfDiagOn && skinnedFaceInvisible' 0 && (dlfSettleNow || dlfTpDiagFire)) $ do
              let fTex = if 0 < length texIDs then take 8 (uuidToString (texIDs !! 0)) else "none"
                  fAlpha = if 0 < length texFaces then show (teColorA (texFaces !! 0)) else "?"
                  cls | isBodyDetail = "BODY"
                      | isMeshHeadPart = "HEAD"
                      | isMeshClothing = "CLOTH"
                      | nJointsSkin >= 26 = "RIGGED"
                      | otherwise = "OTHER"
              putStrLn $ "[SkinnedHidden1] obj=" ++ show (soLocalID so)
                ++ " j=" ++ show nJointsSkin ++ " cls=" ++ cls
                ++ " sentinel=" ++ show (not isNonSentinel)
                ++ " tex=" ++ fTex ++ " alpha=" ++ fAlpha
                ++ " mesh=" ++ maybe "none" (take 8 . uuidToString) (soMeshID so)
              hFlush stdout
            when (dlfDiagOn && isMeshHeadPart && dlfSettleNow) $ do
              let fTex = if 0 < length texIDs then uuidToString (texIDs !! 0) else "none"
                  te = if 0 < length texFaces then Just (texFaces !! 0) else Nothing
                  fAlpha = maybe "?" (show . teColorA) te
                  fR = maybe "?" (show . teColorR) te
                  fG = maybe "?" (show . teColorG) te
                  fB = maybe "?" (show . teColorB) te
                  fb = maybe False teGetFullbright te
                  vis = not (skinnedFaceInvisible' 0)
                  rmFace = Map.lookup 0 renderMats
                  rmStr = case rmFace of
                    Just u  -> uuidToString u
                    Nothing -> "none"
                  layer | vis = show meshHeadLayerSingle
                        | otherwise = "HIDDEN"
              putStrLn $ "[EYE-REF] obj=" ++ show (soLocalID so)
                ++ " nJ=" ++ show nJointsSkin
                ++ " nF=1"
                ++ " face=0"
                ++ " tex=" ++ fTex
                ++ " rm=" ++ rmStr
                ++ " rgb=(" ++ fR ++ "," ++ fG ++ "," ++ fB ++ ")"
                ++ " a=" ++ fAlpha
                ++ " fb=" ++ show fb
                ++ " vis=" ++ show vis
                ++ " layer=" ++ layer
                ++ " idx=" ++ show totalIdxCount
                ++ " mesh=" ++ maybe "none" uuidToString (soMeshID so)
              hFlush stdout
            -- [HeadDiag] single-draw emit accounting. zeroIdx = LOD picked an empty
            -- index buffer (geometry would vanish); hidden = every face culled by
            -- skinnedFaceInvisible'. Counted before the deMaxSkinnedDraws cap so an
            -- SDC-array overflow ALSO shows as seen-not-emit (the gap is the symptom
            -- regardless of which gate dropped it).
            when (totalIdxCount == 0) $ do
              when isMeshHeadPart $ modifyIORef' hdMeshHeadZeroIdxRef (+1)
            when (skinnedFaceInvisible' 0) $
              when isMeshHeadPart $ modifyIORef' hdMeshHeadHiddenRef (+1)
            when (not (skinnedFaceInvisible' 0)) $ do
              when isMeshHeadPart $ modifyIORef' hdMeshHeadEmitRef (+1)
              when isBodyDetail   $ modifyIORef' hdBodyEmitRef (+1)
              idx <- peek dlfSdcIdxPtr
              when (idx < deMaxSkinnedDraws dlfDrawEmitCtx) $ do
                when (vb == 0 || ib == 0) $ do
                  putStrLn $ "!!! RIGGED-INVALID obj=" ++ show objLID ++ " vb=" ++ show vb ++ " ib=" ++ show ib
                  hFlush stdout
                when (meshPalettePtr == nullPtr) $ do
                  putStrLn $ "!!! RIGGED-NULLPAL obj=" ++ show objLID
                  hFlush stdout
                dcCur <- peek dlfDcIdxPtr
                dlbPokeDrawCrash "RIG-S" objLID objMeshStr 0 dcCur idx
                (mat, matKey0) <- getMaterialBaked 0
                pokeElemOff (deSdcArray dlfDrawEmitCtx) idx $ defaultSkinnedDrawCommand
                  { sdcVertexBuffer  = vb
                  , sdcIndexBuffer   = ib
                  , sdcFirstIndex    = 0
                  , sdcIndexCount    = totalIdxCount
                  , sdcMaterial      = mat
                  , sdcModelMatrix   = smm
                  , sdcRenderLayer   = effSkinLayer meshHeadLayerSingle
                  , sdcJointCount    = fromIntegral (peNumBones dlbPaletteEngineCtx)
                  , sdcJointMatrices = ptrToWordPtr jointMatPtr      -- restW (split) or baked (legacy)
                  , sdcInvBindMatrices = ptrToWordPtr invBindPtr     -- OPENGIRL_GPU_SKIN_SPLIT (0 ⇒ sentinel)
                  }
                pokeElemOff (deSkinnedHashArray dlfDrawEmitCtx) idx objHoverHash
                poke dlfSdcIdxPtr (idx + 1)
                -- A2 oracle: register this single unit (mode 0) + capture its SDC.
                a2RegisterSingle idx smm vb ib mat matKey0 totalIdxCount
                  (effSkinLayer meshHeadLayerSingle) (fromIntegral (peNumBones dlbPaletteEngineCtx))
                  jointMatPtr invBindPtr
                a2CaptureSDC idx
          -- ABSORBED Wave-2-deferred helper: emitSkinnedPerFace'
          emitSkinnedPerFace' smm vb ib faces residentIC = when (not loopDeleteEnabled || skinOwnShadowEnabled) $ do
            -- A2 oracle: accumulate per-face (start,count,visBit,material) in face
            -- order + the baseSlot (SDC slot of the FIRST emitted face) so the unit
            -- can be registered ONCE after the loop, matching the C++ per-face replay.
            -- ISSUE 1 fix: arm per-face registration under EITHER the shadow oracle
            -- OR the production submit flag, else per-face rigged units (mesh heads,
            -- multi-material + occlusion-filtered bodies) never register → vanish.
            a2Armed <- (||) <$> readIORef g_skinShadowArmed <*> readIORef g_skinProdArmed
            a2FaceAcc  <- if a2Armed then Just <$> newIORef [] else pure Nothing
            a2BaseSlot <- if a2Armed then Just <$> newIORef (Nothing :: Maybe Int) else pure Nothing
            forM_ (zip [0..] faces) $ \(fi, (startIdx, idxCount)) -> do
              when (dlfDiagOn && skinnedFaceInvisible' fi && (dlfSettleNow || dlfTpDiagFire)) $ do
                let fTex = if fi < length texIDs then take 8 (uuidToString (texIDs !! fi)) else "none"
                    fAlpha = if fi < length texFaces then show (teColorA (texFaces !! fi)) else "?"
                    cls | isBodyDetail = "BODY"
                        | isMeshHeadPart = "HEAD"
                        | isMeshClothing = "CLOTH"
                        | nJointsSkin >= 26 = "RIGGED"
                        | otherwise = "OTHER"
                putStrLn $ "[SkinnedHiddenF] obj=" ++ show (soLocalID so)
                  ++ " j=" ++ show nJointsSkin ++ " cls=" ++ cls
                  ++ " sentinel=" ++ show (not isNonSentinel)
                  ++ " face=" ++ show fi
                  ++ " tex=" ++ fTex ++ " alpha=" ++ fAlpha
                  ++ " mesh=" ++ maybe "none" (take 8 . uuidToString) (soMeshID so)
                hFlush stdout
              when (dlfDiagOn && isMeshHeadPart && dlfSettleNow) $ do
                let fTex = if fi < length texIDs then uuidToString (texIDs !! fi) else "none"
                    te = if fi < length texFaces then Just (texFaces !! fi) else Nothing
                    fAlpha = maybe "?" (show . teColorA) te
                    fR = maybe "?" (show . teColorR) te
                    fG = maybe "?" (show . teColorG) te
                    fB = maybe "?" (show . teColorB) te
                    fb = maybe False teGetFullbright te
                    vis = not (skinnedFaceInvisible' fi)
                    rmFace = Map.lookup (fromIntegral fi) renderMats
                    rmStr = case rmFace of
                      Just u  -> uuidToString u
                      Nothing -> "none"
                    layer | vis = if isMeshHeadPart then show meshHeadLayerPerFace else show RenderOpaque
                          | otherwise = "HIDDEN"
                putStrLn $ "[EYE-REF] obj=" ++ show (soLocalID so)
                  ++ " nJ=" ++ show nJointsSkin
                  ++ " nF=" ++ show (length faces)
                  ++ " face=" ++ show fi
                  ++ " tex=" ++ fTex
                  ++ " rm=" ++ rmStr
                  ++ " rgb=(" ++ fR ++ "," ++ fG ++ "," ++ fB ++ ")"
                  ++ " a=" ++ fAlpha
                  ++ " fb=" ++ show fb
                  ++ " vis=" ++ show vis
                  ++ " layer=" ++ layer
                  ++ " idx=" ++ show idxCount
                  ++ " mesh=" ++ maybe "none" uuidToString (soMeshID so)
                hFlush stdout
              -- [HeadDiag] per-face emit accounting (face-granular; a mesh head
              -- typically emits several faces). zeroIdx/hidden tally the dropped
              -- faces so a head whose FACE submesh got LOD-emptied (idxCount==0) or
              -- alpha-culled shows up as emit << seen with the reason split out.
              when isMeshHeadPart $ do
                when (idxCount == 0) $ modifyIORef' hdMeshHeadZeroIdxRef (+1)
                when (idxCount > 0 && skinnedFaceInvisible' fi) $
                  modifyIORef' hdMeshHeadHiddenRef (+1)
              let faceEmits = idxCount > 0 && not (skinnedFaceInvisible' fi)
              if faceEmits
                then do
                  when isMeshHeadPart $ modifyIORef' hdMeshHeadEmitRef (+1)
                  when isBodyDetail   $ modifyIORef' hdBodyEmitRef (+1)
                  idx <- peek dlfSdcIdxPtr
                  -- (didEmit, material): the SDC is poked only when the array cap
                  -- has room; an over-cap face does NOT emit (no slot advance) so
                  -- its A2 visBit must be 0 too (else C++ emits a phantom SDC).
                  (didEmit, faceMatA2, faceKeyA2) <-
                    if idx < deMaxSkinnedDraws dlfDrawEmitCtx
                      then do
                        dcCur <- peek dlfDcIdxPtr
                        dlbPokeDrawCrash "RIG-F" objLID objMeshStr fi dcCur idx
                        (mat, faceKey) <- getMaterialBaked fi
                        pokeElemOff (deSdcArray dlfDrawEmitCtx) idx $ defaultSkinnedDrawCommand
                          { sdcVertexBuffer  = vb
                          , sdcIndexBuffer   = ib
                          , sdcFirstIndex    = fromIntegral startIdx
                          , sdcIndexCount    = fromIntegral idxCount
                          , sdcMaterial      = mat
                          , sdcModelMatrix   = smm
                          , sdcRenderLayer   = meshHeadLayerPerFace
                          , sdcJointCount    = fromIntegral (peNumBones dlbPaletteEngineCtx)
                          , sdcJointMatrices = ptrToWordPtr jointMatPtr      -- restW (split) or baked (legacy)
                          , sdcInvBindMatrices = ptrToWordPtr invBindPtr     -- OPENGIRL_GPU_SKIN_SPLIT (0 ⇒ sentinel)
                          }
                        pokeElemOff (deSkinnedHashArray dlfDrawEmitCtx) idx objHoverHash
                        poke dlfSdcIdxPtr (idx + 1)
                        -- A2 oracle: this face emitted at slot 'idx' — record baseSlot
                        -- (first emit) + capture the SDC.
                        case a2BaseSlot of
                          Just bsRef -> do
                            cur <- readIORef bsRef
                            when (cur == Nothing) $ writeIORef bsRef (Just idx)
                          Nothing -> pure ()
                        a2CaptureSDC idx
                        pure (True, mat, faceKey)
                      else pure (False, 0, 0)
                  -- accumulate this face: visBit = didEmit, real material + matKey on emit.
                  case a2FaceAcc of
                    Just accRef -> modifyIORef' accRef
                      ((fromIntegral startIdx, fromIntegral idxCount
                       , if didEmit then 1 else 0 :: Word8, faceMatA2, faceKeyA2) :)
                    Nothing -> pure ()
                else
                  -- accumulate this (skipped) face so the C++ face indices line up:
                  -- visBit 0 (C++ skips it, consuming no slot), material+matKey placeholder 0.
                  case a2FaceAcc of
                    Just accRef -> modifyIORef' accRef
                      ((fromIntegral startIdx, fromIntegral idxCount, 0 :: Word8, 0 :: Word64, 0 :: Word64) :)
                    Nothing -> pure ()
            -- A2 oracle: register the whole per-face unit once (faces in order).
            case (a2FaceAcc, a2BaseSlot) of
              (Just accRef, Just bsRef) -> do
                acc <- reverse <$> readIORef accRef
                mBase <- readIORef bsRef
                case mBase of
                  Just base ->
                    a2RegisterPerFace base smm vb ib residentIC meshHeadLayerPerFace
                      (fromIntegral (peNumBones dlbPaletteEngineCtx))
                      jointMatPtr invBindPtr acc
                  Nothing -> pure ()   -- no face emitted: nothing to register
              _ -> pure ()
      -- Visibility guards: dup-baked head dedup (sysAvatarHidden disabled).
      let hasSentinel = any isBakedSentinel texIDs
          face0Tex = case texIDs of { (u:_) -> u; [] -> nullUUID }
          mBakedIdx = sentinelToBakedTEIndex face0Tex
          face0Hidden = False
          -- [FIX 2026-06-06] dup-baked-head dedup DISABLED. The old global cross-avatar
          -- `mic < maxIC` test hid a REAL head mesh whenever ANY larger TE-8 head mesh
          -- existed anywhere in the scene (crowd/LOD-dependent, non-gated) — the mass
          -- missing-heads regression (telemetry: head flips hidden the moment maxIC rises
          -- above its own index count). A redundant system head under a worn mesh head is
          -- already hidden via the Transparent-texture path (skinnedFaceInvisible texTransparent),
          -- so this dedup was both redundant and broken. Always show the real head.
          _oldDupBakedHidden = case mBakedIdx of
            Just 8 -> case Map.lookup 8 dlfBakedMeshSizes of
              Just maxIC -> fromIntegral mic < maxIC
              Nothing -> False
            _ -> False
          dupBakedHidden = False
          face0HideAll = False
      -- [BEARD-E2] one bounded line per TE-8 rigged-fallthrough object per build. Reports
      -- ONLY; changes nothing (the classifier area is protected -- joint-session-only).
      -- Verdict rule (pre-registered in the design, §8 E2): two or more of these on one
      -- avLID in one build, with distinct mic, CONFIRMS the duplicate baked head.
      let e2Te8Any = any (\u -> sentinelToBakedTEIndex u == Just 8) texIDs
      when (dlfFrameCount `mod` beardE2CensusEvery < beardE2CensusWindow) $
        modifyIORef' g_beardE2CensusRef $ \(!a, !b, !c, !d, !e, !g) ->
          ( a + 1
          , b + (if hasSentinel then 1 else 0)
          , c + (if isRiggedFallthrough then 1 else 0)
          , d + (if mBakedIdx == Just 8 then 1 else 0)
          , e + (if e2Te8Any then 1 else 0)
          , g + (if null texIDs then 1 else 0) )
      when (isRiggedFallthrough && (mBakedIdx == Just 8 || e2Te8Any)) $ do
        (lastF, nFrames) <- readIORef g_beardE2Ref
        let sameFrame = lastF == dlfFrameCount
        when (sameFrame || nFrames < beardE2Builds) $ do
          unless sameFrame $ writeIORef g_beardE2Ref (dlfFrameCount, nFrames + 1)
          putStrLn $ "[BEARD-E2] f=" ++ show dlfFrameCount
            ++ " avLID=" ++ show (maybe 0 soLocalID maybeAvatar)
            ++ " objLID=" ++ show objLID
            ++ " mic=" ++ show mic
            ++ " maxIC=" ++ show (Map.findWithDefault 0 8 dlfBakedMeshSizes)
            ++ " face0TE8=" ++ show (mBakedIdx == Just 8)
            ++ " anyTE8=" ++ show e2Te8Any
            ++ " emitted=" ++ show (not (face0HideAll || dupBakedHidden))
          hFlush stdout
      if face0HideAll || dupBakedHidden
        then do
          modifyIORef' dlbMeshHiddenCountRef (+ 1)
          when dlfSettleNow $
            putStrLn $ "[HIDDEN] obj=" ++ show (soLocalID so) ++ " idx=" ++ show mic
        else do
          let hasPerFaceMaterials = not (Map.null renderMats) || not (Map.null gltfOverrides)
              isSingle = length mRanges <= 1
                      || (uniformFaceEntries texIDs texFaces (length mRanges) && not hasPerFaceMaterials)
          when (dlfSettleNow && mic > 10000) $
            putStrLn $ "[DrawPath] obj=" ++ show (soLocalID so)
              ++ " idx=" ++ show mic
              ++ " faces=" ++ show (length mRanges)
              ++ " texIDs=" ++ show (length texIDs)
              ++ " allSame=" ++ show (dlbAllFacesSameTexture texIDs (length mRanges))
              ++ " mode=" ++ (if isSingle then "SINGLE" else "PERFACE")
          when (mvb == 0 || mib == 0) $ do
            putStrLn $ "!!! RIGGED-ZEROBUF obj=" ++ show objLID
              ++ " mvb=" ++ show mvb ++ " mib=" ++ show mib
              ++ " mesh=" ++ objMeshStr
            hFlush stdout
          when (mic == 0 || mic > 1000000) $ do
            putStrLn $ "!!! RIGGED-BADCOUNT obj=" ++ show objLID
              ++ " mic=" ++ show mic ++ " mesh=" ++ objMeshStr
            hFlush stdout
          do dseen <- readIORef hdDumpSeenRef
             when (nJointsSkin >= 70 && not (Map.member objLID dseen) && Map.size dseen < 60) $ do
               modifyIORef' hdDumpSeenRef (Map.insert objLID ())
               putStrLn $ "[HeadDump] lid=" ++ show objLID ++ " nJ=" ++ show nJointsSkin
                 ++ " cls=" ++ (if isBodyDetail then "BODY" else if isMeshHeadPart then "HEAD" else if isMeshClothing then "CLOTH" else "RIG")
                 ++ " nSub=" ++ show (length mRanges) ++ " subIdx=" ++ show (map snd mRanges)
                 ++ " alphas=" ++ show (map teColorA (take 10 texFaces))
                 ++ " invis=" ++ show [ skinnedFaceInvisible' fi | fi <- [0 .. max 0 (length mRanges - 1)] ]
                 ++ " mesh=" ++ maybe "?" (take 8 . uuidToString) (soMeshID so)
               hFlush stdout
          -- [OcclKey] capped ground-truth dump: drawn body-candidate localID vs the
          -- filtered-map keys, so a key mismatch (lookup miss) is directly visible.
          -- Track ONLY the big merged body meshes (mic>100000 isolates the ~258k/208k
          -- index self bodies the worker culls), print every ~60 frames so the
          -- STEADY-STATE hit/miss against the filtered map is reliably visible.
          when (occlDrawDiag && nJointsSkin >= 74 && mic > 100000) $ do
            ndump <- readIORef occlBodyDumpRef
            modifyIORef' occlBodyDumpRef (+1)
            when (ndump `mod` 120 == 0) $ do
              putStrLn $ "[OcclKey] bigBodyLID=" ++ show objLID
                      ++ " mic=" ++ show mic
                      ++ " hit=" ++ show (Map.member objLID dlfOcclusionFiltered)
                      ++ " mapKeys=" ++ show (Map.keys dlfOcclusionFiltered)
              hFlush stdout
          -- OCCLUSION: if this body part has a filtered (exposed-only) index buffer
          -- AND the resident LOD still matches the one it was built against, draw the
          -- filtered triangles per submesh over the SAME resident vertex buffer 'mvb'.
          -- A LOD-swap since compute (eic /= mic) falls back to the normal draw (safe).
          case Map.lookup objLID dlfOcclusionFiltered of
            Just (fib, franges, eic) | eic == mic -> do
              modifyIORef' occlAppliedRef (+1)
              napp <- readIORef occlAppliedRef
              when (occlDrawDiag && napp `mod` 600 == 1) $ do
                rej <- readIORef occlGuardRejRef
                putStrLn $ "[OcclDraw] applied=" ++ show napp ++ " guardReject=" ++ show rej
                hFlush stdout
              emitSkinnedPerFace' skinnedMM mvb fib franges mic
            Just _ -> do                                 -- hit, but LOD swapped (eic/=mic)
              modifyIORef' occlGuardRejRef (+1)
              if isSingle
                then emitSkinnedSingle' skinnedMM mvb mib mic
                else emitSkinnedPerFace' skinnedMM mvb mib mRanges mic
            _ ->
              if isSingle
                then emitSkinnedSingle' skinnedMM mvb mib mic
                else emitSkinnedPerFace' skinnedMM mvb mib mRanges mic


    -- == Prim volume cache (the C++ build's exact prim geometry).
    -- The non-rigged emit is C++-owned (engine_build_nonrigged_draws_add_to_graph), so the
    -- per-object body no longer dispatches/emits prims. But the engine's volume re-feed needs
    -- the prim's REAL generated volume in dlbVolCacheRef, else engine_build_draws falls back to
    -- a generic unit-cube (the TestVenue cobblestone floor rendered ~5m too low). This does the
    -- generate+cache only (no emit, budget-limited), called from the prim branch. yeuph 2026-06-28.



-- | Generate/cache only using the same per-frame counter, budget, shape detail,
-- index validation and GPU-buffer/centroid path as ordinary visible prims.
-- This function emits no draw and does not register or assert resource readiness.
-- The caller must run in the bound render phase and validate current object identity.
ensureVolumeCached :: DrawLoopBodyCtx -> Word32 -> VolumeParams -> IO ()
ensureVolumeCached DrawLoopBodyCtx{..} objLID vp = do
  volCache0 <- readIORef dlbVolCacheRef
  case Map.lookup vp volCache0 of
    -- [PRIMACTED] WASTED: the volume for this prim's shape is already cached; the
    -- re-dispatch produced nothing. This is the largest wasted class on a MISS frame
    -- (the cache persists — never cleared wholesale — so a prim re-runs this as a HIT
    -- on every subsequent full rebuild). The scrutinee is already forced by this match.
    Just _  -> do
      dsInc dlsNWstVol 1
      -- [VOLPENDING-RESTORE 2026-08-18] real geometry is cached — drop any stand-in
      -- re-dispatch forcing for this lid (idempotent if absent).
      when volPendingRedispatchOn $
        modifyIORef' dlbVolPendingRef (IntSet.delete (fromIntegral objLID))
    Nothing -> do
      -- [PRIMACTED] ACTED-need: a genuine volume cache MISS. Superset of dlsNActVol
      -- (the subset actually generated + cached this frame); the difference is deferred
      -- by dlbVolGenBudget or a failed/degenerate gen.
      dsInc dlsNMissVol 1
      volGens <- readIORef dlbVolGenCountRef
      -- [VOLGEN-TIMEBOX] the count ref is reset per frame by the caller; volGens == 0 is the
      -- first miss of this frame, which resets the time accumulator.
      spentNs <- if volGens == 0 then writeIORef volGenSpentNsRef 0 >> pure 0
                                else readIORef volGenSpentNsRef
      let timeBoxed = volGenBudgetNs > 0 && volGens >= 1 && spentNs >= volGenBudgetNs
      -- [VOLPENDING-RESTORE 2026-08-18] deferred by the per-frame budget: keep this
      -- stand-in re-dispatchable via volPendingLIDs so a later frame with budget generates
      -- the real prim. Restores fe9ecd9a5 (deleted as collateral in 306085e5f); without it
      -- a deferred KEPT prim relies solely on the mod-31 shard WALK and is stranded when
      -- that walk is gated off (the lamp bug: lid 6924 FIRST-dispatch-only with walk off).
      when (volPendingRedispatchOn && (volGens >= dlbVolGenBudget || timeBoxed)) $
        modifyIORef' dlbVolPendingRef (IntSet.insert (fromIntegral objLID))
      when (volGens < dlbVolGenBudget && not timeBoxed) $ do
        modifyIORef' dlbVolGenCountRef (+1)
        -- [VOLPENDING-RESTORE 2026-08-18] budget WAS available so we attempt generation
        -- this frame: drop the stand-in forcing regardless of outcome. A deterministic
        -- gen FAILURE (degenerate shape) must NOT stay pending, or the prim would spin
        -- forever (and standInBreak would pin the whole draw cache to MISS). Deferral
        -- (budget unavailable) is the only state that keeps it pending, above.
        when volPendingRedispatchOn $
          modifyIORef' dlbVolPendingRef (IntSet.delete (fromIntegral objLID))
        tVg0 <- getMonotonicTimeNSec
        result <- try $ do
          let mesh   = generatePrim vp
              vs = vmVertices mesh
              is = vmIndices mesh
              fr = vmFaceRanges mesh
          _ <- evaluate (length vs)
          _ <- evaluate (length is)
          return (vs, is, fr, vmCapRange mesh)
        case (result :: Either SomeException ([PBRVertex],[Word16],[(Int,Int)],(Int,Int))) of
          Left _ -> modifyIORef' dlbVolFailRef (+ 1)
          Right (vs, is, fr, capR) -> do
            let nv = length vs
                ni = length is
                maxIdx = if null is then 0 else fromIntegral (maximum is) :: Int
            when volGenHashOn $ do
              let vsH = if volGenNegCtl
                          then case vs of
                                 (PBRVertex (x, y, z) n t tg c : rest) -> PBRVertex (x + 1.0e-3, y, z) n t tg c : rest
                                 [] -> []
                          else vs
              putStrLn $ "[VOLGEN-HASH] lid=" ++ show objLID ++ " vp=" ++ showHex (volGenHash [] (map fromIntegral (map fromEnum (show vp)) :: [Word16])) ""
                ++ " nv=" ++ show nv ++ " ni=" ++ show ni ++ " h=" ++ showHex (volGenHash vsH is) ""
            when (nv /= 0 && ni /= 0 && maxIdx < nv) $ do
              tVg1 <- getMonotonicTimeNSec
              -- [PRIMTAN-CPP] tangents filled in C++ over the poked array, inside the buffer window.
              (vb', ib') <- createPrimBuffers vs is capR
              tVg2 <- getMonotonicTimeNSec
              -- [RUNG 3b, 2026-08-17] Per-FACE LOCAL centroids, so the engine can sort
              -- an object's own transparent faces back-to-front PER VIEW. Without them
              -- every face of a prim shares one per-object worldCenter, the faces tie
              -- exactly, and the intra-object order can only be view-INDEPENDENT --
              -- which is right for exactly half of a two-layer shell and inverted for
              -- the other half (the owner's lamp: inner surface compositing on top of
              -- the outer one on one quadrant). Computed once here, at generation, and
              -- retained engine-side across the per-frame volume re-registration.
              let posV = V.fromList (map pvPos vs)
                  idxV = V.fromList is
                  faceCentroid (fStart, fCount)
                    | fCount <= 0 = (0, 0, 0)
                    | otherwise =
                        let go (!ax, !ay, !az) k =
                              let vi = fromIntegral (idxV V.! (fStart + k))
                                  (x, y, z) = posV V.! vi
                              in (ax + x, ay + y, az + z)
                            (sx, sy, sz) = foldl' go (0, 0, 0) [0 .. fCount - 1]
                            n = fromIntegral fCount
                        in (sx / n, sy / n, sz / n)
                  -- Guard: only faces whose whole index range is in bounds.
                  safeFr = [ f | f@(s, c) <- fr, s >= 0, c > 0, s + c <= ni ]
              when (length safeFr == length fr) $
                engineSetFaceCentroids ib'
                  (map (fromIntegral . fst) fr)
                  (map faceCentroid fr)
              -- [LEGACY-FACE-SIGN] (b') NEON back-face fix (lane-MAT 2026-11-06): the legacy face sign s per
              -- face from the FROZEN s table (legacyFaceSignCells below), keyed engine-side exactly like the
              -- centroids. EVERY face of every new ib is written, s 0 included; when the range guard above
              -- fails (centroids skipped) every face gets 0, so no key keeps a stale sign. PIN_RENDER: pure
              -- over vp / fr / capR / idxV, forced here on hs-render by the marshalling; no other forcer.
              engineSetFaceSigns ib'
                (map (fromIntegral . fst) fr)
                (if length safeFr == length fr
                   then zipWith (legacyFaceSign vp capR idxV) [0 ..] fr
                   else map (const 0) fr)
              tVg3 <- getMonotonicTimeNSec
              -- [VOLGEN-SLOW] 2026-09-09: the draw-loop spike class (frame 2171 of the TestVenue 95-av
              -- replay: 46 volumes x ~7.5 ms = 345 ms on hs-render). Record any single generation
              -- over 3 ms with its split so the lever (time budget / cheaper gen / off-thread) is chosen
              -- on numbers. Rare by construction; numbers only.
              let volMs t0 t1 = fromIntegral (t1 - t0) / 1.0e6 :: Double
                  sfv x = showFFloat (Just 3) x ""
              when (volMs tVg0 tVg3 > 3.0) $
                putStrLn $ "[VOLGEN-SLOW] lid=" ++ show objLID
                  ++ " totalMs=" ++ sfv (volMs tVg0 tVg3) ++ " genMs=" ++ sfv (volMs tVg0 tVg1)
                  ++ " bufMs=" ++ sfv (volMs tVg1 tVg2) ++ " centMs=" ++ sfv (volMs tVg2 tVg3)
                  ++ " nv=" ++ show nv ++ " ni=" ++ show ni ++ " faces=" ++ show (length fr)
                  ++ " path=" ++ show (vpPathCurve vp .&. 0x7F) ++ " prof=" ++ show (vpProfileCurve vp)
              volCache' <- readIORef dlbVolCacheRef
              writeIORef dlbVolCacheRef (Map.insert vp (vb', ib', fromIntegral ni, fr) volCache')
              -- [PRIMACTED] ACTED: real volume geometry generated + GPU buffers created +
              -- cached this frame. This is the object genuinely NEEDING re-dispatch — the
              -- subset a delta-aware draw cache could NOT elide.
              dsInc dlsNActVol 1
              modifyIORef' volGenSpentNsRef (+ (tVg3 - tVg0))   -- [VOLGEN-TIMEBOX]

-- ---------------------------------------------------------------------------
-- [LEGACY-FACE-SIGN] (b') NEON back-face fix (lane-MAT 2026-11-06).
-- ---------------------------------------------------------------------------

-- | The FROZEN s table, cell for cell: BF_S_TABLE_2026-11-05_FROZEN_r1.md (sha16 75FE15E2B5B2E11E; r2
-- 26C3191D05E19E0F only adds a winding column). s = the measured sign of the generated vertex normal
-- against the outward direction: -1 = the face's normals point in, +1 = out. The key is the census
-- print's (lanemat-backface-print e8b9f2016 DrawLoopBody.hs:6342-6343 path = vpPathCurve .&. 0x7F and
-- prof = RAW vpProfileCurve; :6350-6353 kind = cap iff every index lies in vmCapRange; :6369 face =
-- position in vmFaceRanges) and its reader's (bf_wind_reader_r3.py 89D3DF1B :65-70: pcut = profile
-- begin / end /= 0, tcut = path begin / end /= 0, hollow = profile hollow /= 0). Every key NOT listed
-- is 0 = no discard = today's both-sides look.
legacyFaceSignCells :: [(String, Int, Int, Bool, Bool, Bool, Bool, [Int], Float)]
legacyFaceSignCells =
  -- cell  path prof pcut   tcut   hollow cap    faces         s
  [ ("C1", 16,  0,   False, False, False, False, [1],          -1)
  , ("C2", 16,  0,   False, False, False, True,  [0],           1)
  , ("C3", 16,  0,   False, False, False, True,  [2],           1)
  , ("C4", 16,  0,   False, True,  False, False, [1],          -1)
  , ("C5", 16,  0,   True,  False, False, False, [1],          -1)
  , ("C6", 16,  0,   True,  False, False, True,  [0],           1)
  , ("C7", 16,  0,   True,  False, False, True,  [2],           1)
  , ("B1", 16,  1,   False, False, False, False, [1, 2, 3, 4], -1)
  , ("B2", 16,  1,   False, False, False, True,  [0],           1)
  , ("B3", 16,  1,   False, False, False, True,  [5],           1)
  , ("B5", 16,  1,   True,  False, False, False, [1],          -1)
  , ("B7", 16,  1,   True,  False, False, True,  [0],           1)
  , ("B8", 16,  1,   True,  False, False, True,  [2],           1)
  , ("B9", 16,  1,   True,  True,  False, False, [1],          -1)
  ]

-- | s of face @k@ (its position in vmFaceRanges) of one generated prim, from 'legacyFaceSignCells'.
-- The caller guarantees the face's index range is in bounds (the centroid guard). The cap test walks
-- the face's indices only when every other key field already matches a cell. A flexible prim (path 0x80) is
-- built like the straight prim of the same shape, so it has the straight prim's signs. Without them the inner
-- sides of a flexible panel are drawn, seen through its transparent thin sides.
legacyFaceSign :: Integral w => VolumeParams -> (Int, Int) -> V.Vector w -> Int -> (Int, Int) -> Float
legacyFaceSign vp (capLo, capHi) idxV k (fStart, fCount) =
  case [ s | (_, cPath, cProf, cPcut, cTcut, cHollow, cCap, cFaces, s) <- legacyFaceSignCells
           , cPath == path, cProf == prof, cPcut == pcut, cTcut == tcut, cHollow == hollow
           , k `elem` cFaces, cCap == isCap ] of
    (s : _) -> s
    []      -> 0
  where
    path   = if vpPathCurve vp == 0x80 then 0x10 else fromIntegral (vpPathCurve vp .&. 0x7F) :: Int
    prof   = fromIntegral (vpProfileCurve vp) :: Int
    pcut   = vpProfileBegin vp /= 0 || vpProfileEnd vp /= 0
    tcut   = vpPathBegin vp /= 0 || vpPathEnd vp /= 0
    hollow = vpProfileHollow vp /= 0
    ixs    = [ fromIntegral (idxV V.! j) :: Int | j <- [fStart .. fStart + fCount - 1] ]
    isCap  = not (null ixs) && all (\i -> i >= capLo && i < capHi) ixs

-- ---------------------------------------------------------------------------
-- STAGE 2 avatar load-gating pre-pass (env OPENGIRL_AVATAR_LOAD_GATE).
-- ---------------------------------------------------------------------------

-- | One scan over the visible draw list, grouping each avatar's mesh parts by
-- avatar root ('findAvatarParent'). A root is "ready" (HOLD-FOR-ALL) iff EVERY
-- tracked part is BOTH mesh-GPU-resident ('peekMesh' = 'Just' → CEReady\/CEWarm)
-- AND fully textured ('rendererLookupTexture' \/= 'INVALID_TEXTURE' for every
-- real\/baked-resolved texture). Rules:
--
--   * A part whose mesh is NOT resident ('peekMesh' = 'Nothing': still
--     downloading\/decoding, or failed) makes the root not-ready — we cannot
--     yet tell whether it is rigged clothing still loading, so we hold (content
--     safety: never flash a body before its clothes arrive).
--   * A LOADED non-rigged accessory (hat\/etc.) does NOT hold the body — its
--     own texture state is excluded from the root readiness AND (accessories
--     are not "nakedness"). It is still gated at draw time by the body's
--     readiness, so it can't render floating with no body either.
--   * A LOADED rigged part must also have all its textures uploaded.
--
-- A grace window ('dlfCloudGraceFrames') flips a long-not-ready root with a
-- confirmed rigged body to "ready anyway" so a permanently-broken texture never
-- hides an avatar forever. A root without confirmed body input remains a cloud;
-- expiring that placeholder could only reveal empty space. The grace
-- clock is keyed by avatar-root UUID (stable across TP localID reuse), CARRIED
-- FORWARD across frames so it measures wall-clock not-ready time (a held avatar
-- that is frustum-culled for a few frames keeps its clock), and pruned to roots
-- still present in 'dlfAvatars' so a despawned avatar can't leak. It is only
-- touched on cache-MISS frames (the caller guards on a non-empty draw list — an
-- empty-list frame must NOT wipe the clock).
--
-- Returns @Map rootLocalID ready@: with body-aware readiness enabled, presence
-- means "this visible avatar root was observed" (including zero-part roots), and
-- value means effective-ready (including grace-expired only when a rigged body
-- exists). The self avatar is handled at the gate, not here.
--
-- Cost: 'peekMesh' (STM read) + 'mbGetIsRigged' (C struct peek) per avatar mesh
-- part; 'rendererLookupTexture' memoized to one FFI call per distinct texture.
-- Runs only on cache-MISS frames, only when the gate is ON.
-- ===========================================================================
-- Incremental readiness (OPENGIRL_READY_INCR, default ON) — CONTRACT
-- ---------------------------------------------------------------------------
-- The legacy body folds ALL of 'dlfVisible' every due frame, paying peekMesh
-- (STM) + mbGetIsRigged (FFI) + a memoized texture FFI per part (~40ms at a TestVenue
-- crowd — the single largest [DRAWPROF] bucket). The incremental path KEEPS the
-- cheap fold (it is the only source of the per-frame keyset + part→root grouping,
-- and it does no FFI), but caches each ROOT's raw pre-grace verdict keyed by
-- (uuid, part-set+baked-texture signature) and SKIPS the expensive FFI/STM for a
-- root that (a) has no part LID in the readiness-dirty union, (b) has an unchanged
-- signature, (c) is not a LID-reuse/cache-miss, AND (d) was READY last time.
--
-- (d) is the F1 held-root rule and is LOAD-BEARING. This project's headline
-- failure is the INVISIBLE-AVATAR class: a missed unready→ready flip leaves an
-- avatar held (cloud / no body) until something forces a recompute. Baked /
-- appearance texture residency — the up-flip that REVEALS a held avatar — has NO
-- reliable per-LID dirty signal (avatars are excluded from uploadAffectedLids /
-- structuralDirtyLids; nrReadyLids carries MESH not TEXTURE residency) and does
-- not always bump 'dlfPrevVisibleUploads', so a held root could otherwise stay
-- stale-held up to the ~128-frame safety net (~16s at heavy-crowd fps). We
-- therefore NEVER cache-reuse a not-ready entry: held roots ALWAYS recompute.
-- They are the only roots that can flip UP, and at a settled crowd almost every
-- root is ready, so this costs ~0 at steady state and pays full price only during
-- load — where 'fullMode' already fires on uploads. The reverse miss
-- (ready→unready, e.g. eviction) is the SAFE direction: readiness is a
-- VISUAL-COHESION gate only; the engine's own residency/null-buffer guards (block
-- comment ~:520) prevent drawing a freed buffer, so a stale-TRUE verdict cannot
-- device-lost.
--
-- The reconstructed 'rootReady' and the legacy fold both produce
-- (rootUUID, rawReady, confirmedRiggedBody), so the body-aware grace/stick pass
-- is shared. A full rescan every 16th due
-- frame (~128f) rebuilds the cache from scratch (self-heal) and self-checks
-- incremental==full ([DLB-READY] DRIFT, driftN gate). OPENGIRL_READY_INCR=0 takes
-- the legacy 'foldM step' path and touches NONE of the incremental state → the
-- flag-off build is byte-identical (no new reads/writes/allocations).
-- ===========================================================================
computeReadyAvatars :: DrawLoopBodyCtx -> DrawLoopFrameInputs -> IO (Map Word32 Bool)
computeReadyAvatars DrawLoopBodyCtx{..} DrawLoopFrameInputs{..} = do
  -- ★ RUNG B: unbox the readiness-dirty union HERE, in one of its only two consumers.
  -- Lazy binding, so the 7-way IntSet.unions is forced by the first site below that
  -- actually reads it — on a due frame, which is the only kind of frame that reaches
  -- this function. Pre-rung it was forced by the record match on EVERY frame.
  let readyDirtyLids = unLazily dlfReadyDirtyLids
      -- Loading belongs to the avatar's delivered asset set. A camera-visible
      -- root without camera-visible body parts is not evidence of asset loss.
      readinessObjects = if avatarClosureEnabled then Map.elems dlfObjectsRaw
                           else [so | (so, _, _) <- dlfVisible]
      readinessAvatars = [so | so <- readinessObjects, soPCode so == llPcodeAvatar]
      readinessParent = lookupParent (dlfParentIndexOn && not avatarClosureEnabled)
                          dlfParentIndex dlfObjectsRaw
  -- The per-firing memo of 'texUploaded' verdicts, in its two representations.
  -- ★ READY-MEMOHASH: 'texMemoHRef' is the rung's hash-indexed memo (the ACTIVE
  -- one when 'readyMemoHashEnabled'); 'texMemoRef' is the original balanced tree
  -- (ACTIVE when the flag is off, and the oracle's SHADOW when it is on). Exactly
  -- one of them answers 'texUploaded'; the other is written only under the
  -- oracle. Both are allocated unconditionally — two empty containers per due
  -- frame — so the branch structure below stays flat.
  texMemoRef  <- newIORef (Map.empty :: Map LLUUID Bool)
  texMemoHRef <- newIORef (IntMap.empty :: IntMap.IntMap [(LLUUID, Bool)])
  -- READYCLOSE #2: ONE snapshot of the engine's terminal-FAILED set per due frame
  -- (see 'readyDeadExemptEnabled' for why this and not 'dlfFailedTex'). Off-flag it
  -- is not called at all, so the exemption is byte-identical-inert.
  -- FAILFAN (C): prefer the snapshot 'pollTexPendReady' already published this
  -- cadence. Order-exactness, not thrift: a set the fold can see is a set the
  -- carrier has already fanned, so the exemption cannot produce an uncarried reveal.
  -- Falls back to its own FFI when the poll is disabled (OPENGIRL_READY_TEXPEND=0),
  -- has not run yet (frame < first cadence slot), or is stale beyond one cadence.
  deadSet <- if not readyDeadExemptEnabled
               then pure Set.empty
               else do
                 (snapF, snapSet) <- if readyFailFanEnabled
                                       then readIORef g_failSnapRef
                                       else pure (-1, Set.empty)
                 if snapF >= 0 && dlfFrameCount - snapF <= readyRecomputeN
                   then pure snapSet
                   else Set.fromList . map LLUUID <$> rendererSnapshotFailedTextures
  -- READYCLOSE #2 witness: how many distinct UUIDs the fold satisfied via the
  -- exemption rather than real GPU residency, split by class. If this reads 0 the
  -- exemption did nothing and any readiness improvement came from somewhere else.
  exemptCntRef <- newIORef (0 :: Int, 0 :: Int)   -- (failed, client-side default)
  -- ★ BATCHHYD: this due frame's batched (partLID -> (rawSlotCount, ordered baked
  -- tex ids)), filled by the pre-pass in the incremental path below. Empty — so
  -- every lookup misses and takes the original per-part call — on the legacy fold
  -- and when the rung is off (see 'batchHydEnabled'). READY-DEDUP: the list is at
  -- the ACTIVE representation (distinct when 'readyDedupEnabled', raw otherwise);
  -- the slot count feeds the census and is 0 on the dedup-off arm (not kept).
  -- READY-DEDUP: (rawSlotCount, walkList, sameSnapshotRaw). The 3rd field is the
  -- raw (undeduped) list captured from the SAME peek as the walk list, kept ONLY
  -- for the oracle leg (readyDedupOracleEnabled); '[]' otherwise (no extra peek,
  -- no cost on the shipped/perf path). It removes the oracle's cross-snapshot
  -- re-fetch (the mism=224 startup TOCTOU): raw and distinct now share one snapshot.
  hydRef <- newIORef (IntMap.empty :: IntMap.IntMap (Int, [LLUUID], [LLUUID]))
  let -- Client-side default textures the asset server never serves. Same pair the
      -- engine's skipUntextured suppresses (draw_builder.cpp:607, :1651) — requesting
      -- them is unbounded churn, so demanding them for readiness can never be met.
      isClientDefaultTex u = u == imgWhite || u == defaultObjectTexture
      -- ★ READY-MEMOHASH: probe the ACTIVE memo. Hash arm = one mixed 64-bit key,
      -- one patricia probe on a machine 'Int', one exact-match bucket scan (a
      -- 1-element list absent a collision). Off arm = today's balanced-tree probe,
      -- character for character. Both answer the same 'Maybe Bool' — theorem
      -- clauses 1 (membership) and 2 (verdict) — so every caller below is blind
      -- to which one ran.
      memoProbe u
        | readyMemoHashEnabled = do
            hm <- readIORef texMemoHRef
            pure $! case IntMap.lookup (texMemoHash u) hm of
                      Nothing  -> Nothing
                      Just kvs -> texMemoBucketFind u kvs
        | otherwise = do
            memo <- readIORef texMemoRef
            pure $! Map.lookup u memo
      -- ★ READY-MEMOHASH: record a fresh verdict. The ACTIVE structure is always
      -- written; the other is written ONLY under the oracle, where it is the
      -- shadow. Same call site, same moment, same 'b' as before the rung, so the
      -- insert timing an intra-firing re-entry depends on is unchanged (clause 5).
      -- The NEGCTL poisons the HASH copy only, never the shadow — that asymmetry
      -- is exactly what makes the oracle able to fail.
      memoInsert u b = do
        when (readyMemoHashEnabled || readyMemoHashOracleEnabled) $ do
          let !hk     = texMemoHash u
              !poison = readyMemoHashNegctlEnabled && (hk .&. 7 == 0)
              !bv     = if poison then not b else b
          when poison $ modifyIORef' g_readyMemoHashRef
            (\s -> let !s' = s { rmNegctl = rmNegctl s + 1 } in s')
          modifyIORef' texMemoHRef (IntMap.insertWith (\new old -> new ++ old) hk [(u, bv)])
        when (not readyMemoHashEnabled || readyMemoHashOracleEnabled) $
          modifyIORef' texMemoRef (Map.insert u b)
      -- ★ READY-MEMOHASH byte-identity oracle: EPS=0 on 'Maybe Bool' — membership
      -- AND verdict — between the two representations, after EVERY non-null
      -- 'texUploaded' call, hit and miss alike (so a poisoned insert is caught in
      -- the same firing that made it, not the next one). Two reads plus two pure
      -- probes: it has no effect on the thing it checks.
      memoOracleCheck u = when readyMemoHashOracleEnabled $ do
        hm <- readIORef texMemoHRef
        mp <- readIORef texMemoRef
        let hv = case IntMap.lookup (texMemoHash u) hm of
                   Nothing  -> Nothing
                   Just kvs -> texMemoBucketFind u kvs
            mv = Map.lookup u mp
            same = hv == mv
        s <- readIORef g_readyMemoHashRef
        let !s' = s { rmChecked = rmChecked s + 1
                    , rmMism    = rmMism s + (if same then 0 else 1) }
        writeIORef g_readyMemoHashRef $! s'
        unless same $ when (rmMism s < 8) $ do
          putStrLn $ "[READY-MEMOHASH-ORACLE] MISMATCH uuid=" ++ uuidToString u
            ++ " hash=" ++ show hv ++ " map=" ++ show mv
            ++ " key=" ++ show (texMemoHash u)
          hFlush stdout
      -- One memoized engine-side post-upload texture check per distinct UUID.
      texUploaded uuid
        | isNull uuid = pure True                     -- no texture = no requirement
        | otherwise = do
            memoHit <- memoProbe uuid
            case memoHit of
              Just b  -> do memoOracleCheck uuid
                            pure b
              Nothing -> do
                h <- BS.useAsCString (uuidBytes uuid) $ \p ->
                       rendererLookupTexture (castPtr p)
                -- Residency is still tested FIRST and is still the only way a
                -- texture counts as genuinely present. The exemption is consulted
                -- ONLY on the not-resident branch, so it can never mask a real
                -- upload and never changes the verdict for a healthy asset.
                let resident = h /= INVALID_TEXTURE
                b <- if resident
                       then pure True
                       else if not readyDeadExemptEnabled
                         then pure False
                         else if Set.member uuid deadSet
                           then do modifyIORef' exemptCntRef (\(f,d) -> (f+1,d))
                                   pure True          -- 404 / broken: never lands
                           else if isClientDefaultTex uuid
                             then do modifyIORef' exemptCntRef (\(f,d) -> (f,d+1))
                                     pure True        -- never served by the asset server
                             else pure False
                memoInsert uuid b
                memoOracleCheck uuid
                pure b
      -- AND over a rigged part's (baked-resolved) textures. LEG-2 ship path
      -- (OPENGIRL_READY_TEXPEND): on the FAIL branch (a held root's baked UUID is
      -- NOT yet uploaded) record (bakedUUID -> rootLID) into dlbTexPendingRef so
      -- 'pollTexPendReady' can fan the reveal the frame the texture lands. The
      -- readiness pass already pays 'texUploaded'; the record is a Map insert on
      -- the FAIL branch only (held roots on due frames — bounded, pruned to grouped
      -- below). Gated additionally on dlfReadyIncr so the legacy fold (which has no
      -- prune) never populates -> never leaks.
      -- SLIM-READINESS FIX (white-bodies 2026-07-17): under the S6 slim marshal a
      -- rigged PART carries soTextureIDs=[] (only avatar ROOTS marshal full), so
      -- the fold below was VACUOUSLY ready — avatars revealed to the engine build
      -- on mesh residency alone (the June cloud-hold semantics vacated) and the
      -- FAIL branch (the dlbTexPendingRef land-frame reveal carrier) was
      -- unreachable. Hydrate the part's texture-ID list via the marshal-free S5
      -- slot peek (tex-ids ONLY — single allocaBytes slot + scalar peeks, no full
      -- cToSceneObject marshal, no LLTextureEntry decode: the crash-class-approved
      -- shape), then run the EXISTING resolveBakedTexFromAvatar + texUploaded fold
      -- unchanged over it. Cost rides the lane that already pays peekMesh +
      -- mbGetIsRigged per part: non-reused roots on due frames only (held/dirty
      -- roots + the ~128f fullMode rescan). Non-resident lid (removal race) → []
      -- = today's behavior for that frame; held roots recompute next due frame.
      -- ★ BATCHHYD: the SLIM branch is served from this frame's batch map first
      -- ('hydRef', filled by the pre-pass below); a MISS takes the ORIGINAL
      -- per-part call, unchanged. With the oracle armed every HIT is re-read
      -- per-part and compared EPS=0 (see 'batchHydOracleEnabled').
      -- ★ READY-DEDUP: every source below yields the list at the ACTIVE
      -- representation — distinct (first-occurrence, in order) when
      -- 'readyDedupEnabled', raw otherwise — paired with the raw slot count for
      -- the census (0 where the census is not kept: the dedup-off arm).
      partTexIds so
        | slimObjectsEnabled && null (soTextureIDs so) = do
            hyd <- readIORef hydRef
            case IntMap.lookup (fromIntegral (soLocalID so)) hyd of
              Just hydRec@(_, ids, _) -> do
                modifyIORef' g_batchHydRef (\s -> s { bhHits = bhHits s + 1 })
                when batchHydOracleEnabled $ do
                  -- like-for-like: the fresh read at the SAME representation
                  fresh <- if readyDedupEnabled
                             then sceneAvatarBakedTexIdsDistinct (soLocalID so)
                             else sceneAvatarBakedTexIds (soLocalID so)
                  batchHydOracleCompare (soLocalID so) ids fresh
                pure hydRec
              Nothing -> do
                when batchHydEnabled $
                  modifyIORef' g_batchHydRef (\s -> s { bhMiss = bhMiss s + 1 })
                if readyDedupEnabled
                  then if readyDedupOracleEnabled
                         -- oracle leg: ONE fetch, both peeks off the same out-buffer
                         -- slot -> distinct and raw share one snapshot (no TOCTOU).
                         then do rs <- sceneAvatarBakedTexIdsBatchWith
                                         (\b i -> do (n, d) <- peekAvatarTexIdsDistinctN b i
                                                     raw <- peekAvatarTexIds b i
                                                     pure (n, d, raw))
                                         1 [soLocalID so]
                                 case rs of { ((_, r):_) -> pure r; [] -> pure (0, [], []) }
                         else do (n, d) <- sceneAvatarBakedTexIdsDistinctN (soLocalID so)
                                 pure (n, d, [])
                  else do ids <- sceneAvatarBakedTexIds (soLocalID so)
                          pure (0, ids, [])
        | otherwise =
            let raw = soTextureIDs so
            in if readyDedupEnabled then pure (length raw, nub raw, raw) else pure (0, raw, [])
      -- THE WALK (unchanged from rung 1 but for its result type): visit the ids
      -- in order, resolve each through the root's baked table, test residency
      -- via the memo, STOP at the first failure and record (bakedU -> rootLID)
      -- into dlbTexPendingRef there. Returns the first FAILING raw id (Nothing =
      -- every id passed = the part is texture-ready); rung 1 returned the Bool
      -- 'isNothing' of this — the id is carried out for the READY-DEDUP oracle.
      -- Same function over the distinct list and, on the oracle leg, over the
      -- raw list: byte-identity is a property of the INPUT, not of two walkers.
      walkTexIds resolveB rootLID = go
        where go []     = pure Nothing
              go (u:us) = do
                let bakedU = resolveB u
                ok <- texUploaded bakedU
                if ok
                  then go us
                  else do
                    when (dlfReadyIncr && readyTexPendEnabled) $
                      modifyIORef' dlbTexPendingRef
                        (Map.insertWith IntSet.union bakedU (IntSet.singleton rootLID))
                    pure (Just u)
      -- 'resolveB' is the root's 'resolveBakedTexFromAvatar (Just av)' partial
      -- application, passed IN by the caller (READY-DEDUP 1a: built once per
      -- ROOT in 'foldPartsReady' / 'foldReasonMask', so the 'avatarTexV' inside
      -- it is built at most once per root rather than once per part — the same
      -- value, one 'V.fromList' fewer per part).
      partTexturesReady resolveB av so = do
        (nSlots, tids0, rawSnap) <- partTexIds so
        let negctl = readyDedupEnabled && readyDedupNegctlEnabled
                     && (soLocalID so .&. 63 == 0) && not (null tids0)
            tids   = if negctl then readyDedupGarbageUUID : drop 1 tids0 else tids0
        firstFail <- walkTexIds resolveB rootLID tids
        when readyDedupEnabled $ do
          -- CENSUS (cheap: the list is ≤ 8 long; one record rebuild per part).
          modifyIORef' g_readyDedupRef $ \s -> s
            { rdParts    = rdParts s + 1
            , rdSlots    = rdSlots s + nSlots
            , rdDistinct = rdDistinct s + length tids0
            , rdNegctl   = rdNegctl s + (if negctl then 1 else 0) }
          when readyDedupOracleEnabled $ do
            -- SAME-snapshot raw: 'rawSnap' was captured from the SAME peek as tids0
            -- (batch pre-pass / single per-part fetch / non-slim soTextureIDs), so
            -- there is NO T2 re-fetch and NO cross-snapshot TOCTOU. A departed/replaced
            -- object can no longer masquerade as a mismatch; mism>0 now means a real
            -- dedup break, making mism=0 a hard, defensible byte-identity gate.
            let raw = rawSnap
            firstFailOld <- walkTexIds resolveB rootLID raw
            let verdictSame = isNothing firstFail == isNothing firstFailOld
                failSame    = firstFail == firstFailOld
                listSame    = nub raw == tids
                same        = verdictSame && failSame && listSame
                lidI        = fromIntegral (soLocalID so) :: Int
            s <- readIORef g_readyDedupRef
            let repeatHit = IntSet.member lidI (rdPrevMism s)
                s' = s { rdOrChecked = rdOrChecked s + 1
                       , rdOrMism    = rdOrMism s + (if same then 0 else 1)
                       , rdNullD     = rdNullD s + length (filter isNull tids0)
                       , rdSentD     = rdSentD s + length (filter isBakedSentinel tids0)
                       , rdCurMism   = if same then rdCurMism s
                                       else IntSet.insert lidI (rdCurMism s) }
            writeIORef g_readyDedupRef $! s'
            unless same $ when (rdOrMism s < 8) $ do
              putStrLn $ "[READY-DEDUP-ORACLE] MISMATCH lid=" ++ show (soLocalID so)
                ++ " root=" ++ show rootLID
                ++ " repeat=" ++ show repeatHit
                ++ " negctl=" ++ show negctl
                ++ " verdictNew=" ++ show (isNothing firstFail)
                ++ " verdictOld=" ++ show (isNothing firstFailOld)
                ++ " failNew=" ++ show firstFail
                ++ " failOld=" ++ show firstFailOld
                ++ " walked(" ++ show (length tids) ++ ")=" ++ show (map uuidToString tids)
                ++ " raw(" ++ show (length raw) ++ ")=" ++ show (map uuidToString raw)
              hFlush stdout
        pure (isNothing firstFail)
        where rootLID = fromIntegral (soLocalID av) :: Int
      -- Fold one draw-list entry into the per-root readiness accumulator
      -- (rootLocalID -> (rootUUID, allPartsReadySoFar, confirmedRiggedBody)).
      -- LEGACY compute path (OPENGIRL_READY_INCR=0). The body-required NEGCTL
      -- still restores the old verdict below by forcing bodyPresent=True and by
      -- omitting zero-part root seeds.
      step acc so =
        case soMeshID so of
          Nothing  -> pure acc                        -- no mesh = not an avatar mesh part
          Just mid -> case readinessParent so of
            Nothing -> pure acc                       -- orphan / non-avatar mesh: never gated
            Just av -> do
              (partReady, partHasBody) <- do
                mh <- peekMesh dlbMeshCache mid
                case mh of
                  Nothing -> pure (False, False)       -- not GPU-resident: HOLD; body unconfirmed
                  Just h  -> do
                    isRig <- mbGetIsRigged h
                    if not isRig
                      then pure (True, False)          -- accessory: ignored, never proves body
                      else do
                        -- legacy fold: per-part partial application, as before
                        ready <- partTexturesReady (resolveBakedTexFromAvatar (Just av)) av so
                        pure (ready, True)             -- resident rigged body; textures gate readiness
              let rootLID         = soLocalID av
                  rootUUID        = soFullID av
                  (_, prevReady, prevHasBody) =
                    Map.findWithDefault (rootUUID, True, False) rootLID acc
              pure $! Map.insert rootLID
                (rootUUID, prevReady && partReady, prevHasBody || partHasBody) acc
      -- AND over ONE root's parts — the byte-identical inner body of 'step' with
      -- the accumulator map stripped out. The expensive lane the incremental path
      -- skips on a clean+ready root. NOT short-circuited (processes every part,
      -- populating the same texMemoRef the legacy fold would) so the result — and
      -- thus 'rootReady' — is value-identical to the legacy fold.
      foldPartsReady av = goP True False
        where rootLID = fromIntegral (soLocalID av) :: Int
              -- READY-DEDUP 1a: ONE partial application per ROOT (was per part),
              -- so 'avatarTexV' is built at most once per root. Same value.
              resolveB = resolveBakedTexFromAvatar (Just av)
              goP !acc !hasBody [] =
                if avatarBodyRequired
                  then pure (acc && hasBody, hasBody)
                  else pure (acc, True)
              goP !acc !hasBody ((so, mid):rest) = do
                (partReady, partHasBody) <- do
                  mh <- peekMesh dlbMeshCache mid
                  case mh of
                    Nothing -> do
                      -- LEG-2B mesh-residency class: mirror the baked-tex FAIL record.
                      -- A part whose MESH is not yet GPU-resident holds the root with NO
                      -- reliable per-LID up-flip carrier; record (meshUUID -> rootLID) so
                      -- 'pollMeshPendReady' fans the reveal the frame the mesh lands. Same
                      -- gate/lifecycle as the tex record (dlfReadyIncr so the legacy fold,
                      -- which has no prune, never populates -> never leaks; same flag).
                      when (dlfReadyIncr && readyTexPendEnabled) $
                        modifyIORef' dlbMeshPendingRef
                          (Map.insertWith IntSet.union mid (IntSet.singleton rootLID))
                      pure (False, False)
                    Just h  -> do
                      isRig <- mbGetIsRigged h
                      if not isRig
                        then pure (True, False)
                        else do
                          ready <- partTexturesReady resolveB av so
                          pure (ready, True)
                goP (acc && partReady) (hasBody || partHasBody) rest
      -- [READYTEX-COVERAGE] miss-reason classifier (DIAG-ONLY, gated by
      -- 'readyTexDiagEnabled' at the call site). Mirrors 'foldPartsReady' EXACTLY
      -- but instead of the single AND it records WHICH input class held the root:
      --   bit 1 = a part is NOT GPU-resident (peekMesh Nothing = the mesh-residency
      --           input; the up-flip is a mesh-ready event)
      --   bit 2 = a resident RIGGED part is still missing an uploaded baked texture
      --           (the baked-tex input; the up-flip is a texUploaded event)
      -- A non-rigged resident accessory is never a blocker (as in 'foldPartsReady').
      -- Run ONLY for roots recomputed HELD this frame, so it is byte-inert off-flag.
      -- Reuses 'texMemoRef' (memoized) -> the only FFI re-paid vs the just-run
      -- 'foldPartsReady' is the cheap peekMesh (STM) + mbGetIsRigged (struct peek).
      foldReasonMask av = goR 0
        where resolveB = resolveBakedTexFromAvatar (Just av)   -- READY-DEDUP 1a: per root
              goR !m []               = pure (m :: Word8)
              goR !m ((so, mid):rest) = do
                mh <- peekMesh dlbMeshCache mid
                case mh of
                  Nothing -> goR (m .|. 1) rest             -- mesh-residency blocker
                  Just h  -> do
                    isRig <- mbGetIsRigged h
                    if not isRig
                      then goR m rest                        -- non-rigged: not a blocker
                      else do
                        texOk <- partTexturesReady resolveB av so
                        if texOk then goR m rest
                                 else goR (m .|. 2) rest      -- baked-texture blocker
  -- rootReady :: Map rootLID (rootUUID, rawReady, confirmedRiggedBody).
  -- Stage 2C-v2: fold the FULL
  -- visible set (not the frustum-entered delta) so the load-gate sees every
  -- on-screen avatar; byte-identical for the non-2C path (this runs only when
  -- 'gatePrePassPopulated', where dlfDrawLoopList == visible == dlfVisible).
  rootReady <-
    if not dlfReadyIncr
      then do
        -- SPEC⑤ LEGACY leg → COMPUTE bucket (mutually exclusive with the incr
        -- COMPUTE bracket per frame → no double-count). Byte-identical flag-off.
        tC0 <- if dlfDrawLoopProfile then queryPerformanceCounter else pure 0
        let visibleRootSeeds = Map.fromList
              [ (soLocalID av, (soFullID av, True, False))
              | av <- readinessAvatars
              , soPCode av == llPcodeAvatar
              ]
            seed = if avatarBodyRequired then visibleRootSeeds else Map.empty
        folded <- foldM step seed readinessObjects
        let r = Map.map
              (\(uuid, partsReady, hasBody) ->
                 if avatarBodyRequired
                   then (uuid, partsReady && hasBody, hasBody)
                   else (uuid, partsReady, True))
              folded
        when dlfDrawLoopProfile $ do
          void $ evaluate (Map.size r)
          tC1 <- queryPerformanceCounter
          modifyIORef' dlbProfReadyComputeRef (+ (tC1 - tC0))
        pure r
      else do
        prevCache <- readIORef dlbReadyRootCacheRef
        -- Full-rescan (recompute every root) on: a cold cache (session/TP
        -- start) or the 16th-due-frame (~128f) safety net. The legacy
        -- upload trigger ("uploads = today's reveal path") had a REFUTED
        -- premise: reveals ride the held-root rule (never cache-hit → always
        -- recomputed when due; upload frames are due), not fullMode — see
        -- 'readyUploadNarrowEnabled'. =0 restores it for A/B.
        let fullMode = (not readyUploadNarrowEnabled && dlfPrevVisibleUploads > 0)
                    || Map.null prevCache
                    || (dlfFrameCount `div` 8) `mod` 16 == 0
            -- Phase A (cheap, no FFI/STM): group visible mesh parts by avatar
            -- root; accumulate the membership sig + dirty flag + part count.
            hashUuid64 u = fromIntegral (uuidToMeshHash u) :: Word64
            -- S3 (OPENGIRL_READY_PIPE): when the SDB worker precomputed this frame's
            -- grouping ('dlfReadyGroupsPre' = Just) AND the flag is on, use it instead of
            -- the local fold below. 'Nothing' bundle / flag-off => 'groupedLocal' (byte-
            -- identical legacy path). The frame-fresh dirty bit is ALWAYS derived here.
            -- [READY-PIPE-CLOSURE] (item 88): under the avatar closure the worker now
            -- groups the same population as 'readinessObjects' (the bundle's objRaw),
            -- so its pre-groups are usable again. OPENGIRL_READY_PIPE_CLOSURE=0 restores
            -- the old veto (local fold over every object, on this thread).
            readyPipeLive = readyPreUsable readyPipeEnabled avatarClosureEnabled readyPipeClosureEnabled
            mPre = if readyPipeLive then dlfReadyGroupsPre else Nothing
            groupedList =
              [ ( soLocalID av
                , ReadyGroup av [(so, mid)]
                    (IntSet.member (fromIntegral (soLocalID so)) readyDirtyLids)
                    (hashUuid64 mid) 1 )
              | so <- readinessObjects
              , Just mid <- [soMeshID so]
              , Just av  <- [readinessParent so]
              ]
            mergeRG (ReadyGroup _ ps d m c) (ReadyGroup av0 ps0 d0 m0 c0) =
              ReadyGroup av0 (ps ++ ps0) (d || d0) (m `xor` m0) (c + c0)
            groupedLocal = Map.fromListWith mergeRG groupedList
            -- Adapt a worker pre-group to the render-side 'ReadyGroup': carry root + parts +
            -- count verbatim, derive 'rgDirty' FRESH from this frame's dirty union (part LID
            -- overlap). 'rgMesh' is unused on this path — the sig is precomputed as 'rgpSig'
            -- (read by 'finalSig' below), so it is set to 0.
            preToReadyGroup rgp = ReadyGroup
              (rgpRoot rgp) (rgpParts rgp)
              (not (IntSet.null (IntSet.intersection (rgpPartLids rgp) readyDirtyLids)))
              0 (rgpCount rgp)
            groupedParts = case mPre of
              Just preMap -> Map.map preToReadyGroup preMap
              Nothing     -> groupedLocal
            -- R9: a visible avatar root with no mesh descendants must still enter
            -- the gate so its cloud placeholder is observable. Existing part
            -- groups win on overlap; a seed has an empty part list and therefore
            -- cannot manufacture render input.
            rootSeeds = Map.fromList
              [ (soLocalID av, ReadyGroup av [] False 0 0)
              | av <- readinessAvatars
              , soPCode av == llPcodeAvatar
              ]
            grouped = if avatarBodyRequired
                        then Map.union groupedParts rootSeeds
                        else groupedParts
            -- F3: fold the avatar root's baked/appearance textures + the part
            -- count into the membership sig, so a re-bake at an unchanged part-set
            -- invalidates the entry. Odd-multiply de-correlates the texture/count
            -- lanes from the mesh lane so equal hashes can't XOR-cancel.
            finalSigLocal rg =
              let texSig = foldr (\u a -> hashUuid64 u `xor` a) 0 (soTextureIDs (rgRoot rg))
              in (rgMesh rg `xor` (texSig * 0xC2B2AE3D27D4EB4F))
                   `xor` (fromIntegral (rgCount rg) * 0x9E3779B97F4A7C15)
            -- Pre-path: the sig was folded identically on the worker ('rgpSig'), so read it
            -- (keyed by root LID) rather than re-folding. Local path: 'finalSigLocal'. The
            -- keyset of 'grouped' == 'preMap' by construction, so the fallback never fires.
            finalSig rg = case mPre of
              Just preMap -> maybe (finalSigLocal rg) rgpSig
                               (Map.lookup (soLocalID (rgRoot rg)) preMap)
              Nothing     -> finalSigLocal rg
        -- SPEC⑤ GROUP bracket: force the grouped-map spine (the site-#4
        -- findAvatarParent walk at :3305) into its own bucket. Byte-identical
        -- flag-off (evaluate gated on dlfDrawLoopProfile).
        tG0 <- if dlfDrawLoopProfile then queryPerformanceCounter else pure 0
        when dlfDrawLoopProfile $ void $ evaluate (Map.size grouped)
        when dlfDrawLoopProfile $ do
          tG1 <- queryPerformanceCounter
          modifyIORef' dlbProfReadyGroupRef (+ (tG1 - tG0))
        -- S3 SHADOW ORACLE (OPENGIRL_READY_PIPE_SHADOW=1, throwaway diagnostic). On a due
        -- frame that carries worker pre-groups, force a FRESH local grouping over the same
        -- visible set and compare keys / per-root sig / part-LID sets. Byte-identical
        -- grouping => rootMism=sigMism=partMism=0. Costs the local fold only when armed.
        -- [READY-PIPE-CLOSURE] NEGCTL (OPENGIRL_READY_PIPE_SHADOW_NEGCTL=1, with the
        -- shadow armed): drop the smallest worker root before comparing, so
        -- rootMism must come out > 0. Proves the oracle can see a missing root.
        when (readyPipeShadowEnabled && readyPreUsable True avatarClosureEnabled readyPipeClosureEnabled) $ case dlfReadyGroupsPre of
          Nothing     -> pure ()
          Just preMap0 -> do
            let preMap = if readyPipeShadowNegctl then Map.deleteMin preMap0 else preMap0
                localKeys = Map.keysSet groupedLocal
                preKeys   = Map.keysSet preMap
                rootMism  = Set.size (Set.difference localKeys preKeys)
                          + Set.size (Set.difference preKeys localKeys)
                common    = Set.toList (Set.intersection localKeys preKeys)
                sigMism   = length
                  [ () | k <- common
                       , Just rg  <- [Map.lookup k groupedLocal]
                       , Just rgp <- [Map.lookup k preMap]
                       , finalSigLocal rg /= rgpSig rgp ]
                partMism  = length
                  [ () | k <- common
                       , Just rg  <- [Map.lookup k groupedLocal]
                       , Just rgp <- [Map.lookup k preMap]
                       , IntSet.fromList (map (fromIntegral . soLocalID . fst) (rgParts rg))
                           /= rgpPartLids rgp ]
            (fr0, rm0, sm0, pm0) <- readIORef g_readyPipeShadowRef
            let fr1 = fr0 + 1
                rmT = rm0 + rootMism
                smT = sm0 + sigMism
                pmT = pm0 + partMism
            -- Force the sums each frame (do the comparison now, not in a 600-deep chain).
            rmT `seq` smT `seq` pmT `seq` writeIORef g_readyPipeShadowRef (fr1, rmT, smT, pmT)
            when (fr1 `mod` 600 == 0) $ do
              putStrLn $ "[READY-PIPE-SHADOW] frames=" ++ show fr1
                ++ " rootMism=" ++ show rmT
                ++ " sigMism="  ++ show smT
                ++ " partMism=" ++ show pmT
              hFlush stdout
        -- SPEC⑤ COMPUTE bracket open (per-part FFI/STM recompute — the money bucket).
        tC0 <- if dlfDrawLoopProfile then queryPerformanceCounter else pure 0
        -- Phase B: per root, reuse a clean+ready cache entry or recompute.
        --
        -- ★ BATCHHYD: the per-root reuse decision is PURE (prevCache, fullMode, the
        -- dirty union, flags), so it is hoisted out of the fold lambda into
        -- 'rootDecision' and computed ONCE per root into 'decided'. The batch
        -- pre-pass reads it to learn which roots will recompute this frame; the
        -- fold below pattern-matches the same tuple. Same expressions, same
        -- evaluation order, same values — only the binding site moved.
        let rootDecision rootLID rg =
              let uuid = soFullID (rgRoot rg)
                  sig  = finalSig rg
                  mPrev = Map.lookup rootLID prevCache
                  -- LEG-1 F1 relaxation (OPENGIRL_READY_EVENT_F1, default OFF): the baked-tex
                  -- up-flip signal is the ROOT LID landing in the readiness-dirty union (engine
                  -- noteEmitSkipUnresolved record -> g_texSkipPending poll -> nrReadyLids fan over
                  -- the root's soTextureIDs). When the relaxation is ON, a HELD (not-ready) entry
                  -- may be reused iff neither any part LID (rgDirty, checked in 'reuse') NOR the
                  -- root LID (rootDirty) is dirty. When OFF, cacheHit keeps the original
                  -- 'rrcReady c' gate -> byte-identical (held roots always recompute).
                  rootDirty = IntSet.member (fromIntegral rootLID) readyDirtyLids
                  -- READYCLOSE #3 NEGCTL: with the poison armed, HELD entries become
                  -- reuse-eligible too, so 'wouldReuse' is populated for the whole root
                  -- set and the inverted verdict below has something to disagree with.
                  -- readyCloseNegctl == 0 on every shipping leg -> this conjunct is
                  -- constant-False and the gate is byte-identical.
                  -- ★ READYCACHE: the held-root relaxation this rung ships. A HELD entry
                  -- is reuse-eligible iff neither the root LID nor any part LID carries a
                  -- readiness-dirty signal — i.e. none of the six enumerated up-flip
                  -- carriers fired for it (see 'readyCacheEnabled'). The signature test
                  -- above still gates membership/appearance changes, and it is evaluated
                  -- FIRST, so a re-baked or re-parented root never reaches this conjunct.
                  -- Under the liveness poison the dirty test is suppressed so the verdict
                  -- freezes and the audit has something to disagree with.
                  rcHeldOK = readyCacheEnabled && (readyCachePoison || not rootDirty)
                  cacheHit = case mPrev of
                    Just c  -> rrcUUID c == uuid && rrcSig c == sig
                            && (rrcReady c || (readyEventF1Enabled && not rootDirty)
                                || rcHeldOK
                                || negctlPoison)
                    Nothing -> False
                  reuse      = not fullMode && (readyCachePoison || not (rgDirty rg))
                            && cacheHit
                  wouldReuse = not (rgDirty rg) && cacheHit    -- what incremental WOULD do
                  -- The verdict incremental reuses: the CACHED raw verdict (NOT hardcoded True —
                  -- the relaxation can reuse a still-HELD entry). rrcReady==True for every reuse
                  -- when the flag is OFF, so reuseVerdict==True there -> byte-identical off-path.
                  -- READYCLOSE #3 NEGCTL: invert the reused verdict under the poison so the
                  -- next fullMode compare MUST disagree. Constant-identity off-poison.
                  reuseVerdictRaw = case mPrev of { Just c -> rrcReady c; Nothing -> True }
                  reuseVerdict = if negctlPoison then not reuseVerdictRaw else reuseVerdictRaw
                  reuseHasBody = case mPrev of { Just c -> rrcHasBody c; Nothing -> True }
                  mPrevReady = fmap rrcReady mPrev
              in (uuid, sig, reuse, wouldReuse, reuseVerdict, reuseHasBody, mPrevReady)
            decided = [ (rootLID, rg, rootDecision rootLID rg)
                      | (rootLID, rg) <- Map.toList grouped ]
        -- ★ BATCHHYD pre-pass (see 'batchHydEnabled'): collect the SLIM part lids of
        -- every root that will RECOMPUTE this frame, hydrate them in ONE chunked
        -- engine batch, and publish (lid -> ordered ids) for 'partTexturesReady'.
        -- Inside the COMPUTE bracket: it is the acquisition work the per-part
        -- calls used to do, so the profile bucket keeps attributing it honestly.
        when (batchHydEnabled && slimObjectsEnabled) $ do
          let lids = IntSet.toList (IntSet.fromList
                       [ fromIntegral (soLocalID so)
                       | (_, rg, (_, _, reuse, _, _, _, _)) <- decided
                       , not reuse
                       , (so, _) <- rgParts rg
                       , null (soTextureIDs so) ])
              nReq = length lids
          -- ★ READY-DEDUP: the SAME batch (same engine calls, chunking, buffer
          -- scope, record keying); only the per-record peek differs — the
          -- distinct peek (+ slot count) when on, the raw peek when off.
          pairs <- if readyDedupEnabled
                     then sceneAvatarBakedTexIdsBatchWith
                            (\b i -> do (n, d) <- peekAvatarTexIdsDistinctN b i
                                        -- oracle leg only: capture same-snapshot raw
                                        -- (no extra peek off-oracle -> shipped path unchanged)
                                        raw <- if readyDedupOracleEnabled
                                                 then peekAvatarTexIds b i else pure []
                                        pure (n, d, raw))
                            batchHydChunk (map fromIntegral lids)
                     else sceneAvatarBakedTexIdsBatchWith
                            (\b i -> do raw <- peekAvatarTexIds b i; pure (0, raw, []))
                            batchHydChunk (map fromIntegral lids)
          let hyd = IntMap.fromList [ (fromIntegral l, hydRec) | (l, hydRec) <- pairs ]
          writeIORef hydRef $! hyd
          s <- readIORef g_batchHydRef
          let s' = s { bhFirings = bhFirings s + 1
                     , bhReq     = bhReq s + nReq
                     , bhGot     = bhGot s + IntMap.size hyd }
          writeIORef g_batchHydRef $! s'
          when (bhFirings s' `mod` 64 == 0) $ do
            putStrLn $ "[BATCHHYD] firings=" ++ show (bhFirings s')
              ++ " req=" ++ show (bhReq s') ++ " got=" ++ show (bhGot s')
              ++ " hits=" ++ show (bhHits s') ++ " miss=" ++ show (bhMiss s')
              ++ " oracle=" ++ show (bhOrChecked s') ++ " mism=" ++ show (bhOrMism s')
              ++ " chunk=" ++ show batchHydChunk
            hFlush stdout
        -- ★ READY-DEDUP window tick: one per due frame on the incremental fold
        -- (the '[BATCHHYD]' cadence, but independent of 'batchHydEnabled' — the
        -- per-part fallback and the non-slim branch dedup too). Rotates the
        -- REPEAT witness set and prints the census every 64 firings:
        --   parts   = rigged parts walked        slots = raw ids those parts held
        --   distinct= ids the walk could visit   ids/part = the gate's "texVisit/rigged ≤ 8"
        --   ratio   = distinct/slots (expected 0.05–0.15)
        --   nullD/sentD = emitted null / baked-sentinel ids (oracle leg; 'n/a' off)
        --   oracle/mism/negctl = byte-identity tallies ('mism' MUST be 0 without NEGCTL)
        when readyDedupEnabled $ do
          rd <- readIORef g_readyDedupRef
          let rd' = rd { rdFirings  = rdFirings rd + 1
                       , rdPrevMism = rdCurMism rd
                       , rdCurMism  = IntSet.empty }
          writeIORef g_readyDedupRef $! rd'
          when (rdFirings rd' `mod` 64 == 0) $ do
            let ratioD :: Int -> Int -> String
                ratioD a b = if b == 0 then "n/a"
                             else showFFloat (Just 3) (fromIntegral a / fromIntegral b :: Double) ""
                censusOr x = if readyDedupOracleEnabled then show x else "n/a"
            putStrLn $ "[READY-DEDUP] firings=" ++ show (rdFirings rd')
              ++ " parts=" ++ show (rdParts rd')
              ++ " slots=" ++ show (rdSlots rd')
              ++ " distinct=" ++ show (rdDistinct rd')
              ++ " ids/part=" ++ ratioD (rdDistinct rd') (rdParts rd')
              ++ " ratio=" ++ ratioD (rdDistinct rd') (rdSlots rd')
              ++ " nullD=" ++ censusOr (rdNullD rd')
              ++ " sentD=" ++ censusOr (rdSentD rd')
              ++ " oracle=" ++ show (rdOrChecked rd')
              ++ " mism=" ++ show (rdOrMism rd')
              ++ " negctl=" ++ show (rdNegctl rd')
            hFlush stdout
        rows <- mapM (\(rootLID, rg, (uuid, sig, reuse, wouldReuse, reuseVerdict, reuseHasBody, mPrevReady)) -> do
          if reuse
            then do
              -- ★ [READYCACHE-AUDIT] — the rung's own witness, and the reason the
              -- cache is allowed to serve HELD roots at all.
              --
              -- 'driftN' below already compares reuse-vs-truth, but ONLY on fullMode
              -- frames (~1-in-8 due ticks). Between them the cache is unwatched, and
              -- "unwatched" is exactly where a missed invalidation hides an avatar.
              -- This re-polls a ROTATING 1/64 sample of the roots the cache served,
              -- through the REAL 'foldPartsReady', and records the DIRECTION of any
              -- disagreement. Cost is bounded to 1/64 of the lane the rung deleted.
              --
              -- Observation only: the verdict returned is still the cached one, so a
              -- mismatch is REPORTED, not silently healed — a self-healing oracle
              -- cannot be failed, and this one must be able to fail. The re-poll's own
              -- side effects (pending-map records, texMemo, the exempt counters) are
              -- signal-ADDING only and cannot leave a root stale-held.
              when (readyCacheEnabled
                    && (fromIntegral rootLID `xor` dlfFrameCount)
                         .&. readyCacheAuditMask == 0) $ do
                (truthReady, _truthHasBody) <- foldPartsReady (rgRoot rg) (rgParts rg)
                let dirn | truthReady == reuseVerdict = (0, 0)
                         | truthReady                 = (1, 0)  -- ⛔ cache HELD, truth READY
                         | otherwise                  = (0, 1)  --   cache READY, truth HELD
                modifyIORef' g_readyCacheAuditRef $ \(!s, !rv, !st, !hr) ->
                  let acc = (s + 1, rv + fst dirn, st + snd dirn, hr)
                  in acc `seq` acc
              -- heldReuse: how many HELD roots the cache actually served this window.
              -- The attribution falsifier — a zero here means the audit's zero is empty.
              unless reuseVerdict $
                modifyIORef' g_readyCacheAuditRef $ \(!s, !rv, !st, !hr) ->
                  let acc = (s, rv, st, hr + 1) in acc `seq` acc
              pure (rootLID, uuid, sig, reuseVerdict, reuseHasBody,
                    True, mPrevReady, 0 :: Int)
            else do
              (r, hasBody) <- foldPartsReady (rgRoot rg) (rgParts rg)
              -- F4 drift self-check (safety-net full frames only): incremental would have
              -- reused 'reuseVerdict' where 'wouldReuse'; the full recompute says 'r'. A
              -- mismatch means a missed change-signal — logged + healed (fullMode adopts
              -- 'r'). reuseVerdict==True off-flag so this reduces to the original 'r /= True'.
              --
              -- READYCLOSE #3: carry the DIRECTION, not just the fact. 0 = agreement,
              -- 1 = ⛔ reveal miss (reuse HELD, truth READY — an invisibly-held avatar),
              -- 2 = stale show (reuse READY, truth HELD — the accepted safe class).
              let drift | not (fullMode && wouldReuse && reuseVerdict /= r) = 0 :: Int
                        | r         = 1
                        | otherwise = 2
              pure (rootLID, uuid, sig, r, hasBody, False, mPrevReady, drift))
          decided
        -- ★ READY-MEMOHASH window tick — placed AFTER the fold on purpose: the
        -- memo refs are per-firing, so before 'rows' they are empty and a
        -- snapshot would witness nothing. One strict record bump per firing; the
        -- structural snapshot (which costs O(distinct)) is taken only on the
        -- firing that prints, 1-in-64. There are deliberately NO per-visit
        -- tallies — an IORef write on the ~4,915-visit path is precisely the cost
        -- this rung exists to delete, and an instrument that re-adds it cannot
        -- measure it. The line reads:
        --   mode     = which memo actually answered — 'hash' = P arm, 'map' = B
        --              arm. A bench log therefore self-identifies its arm, so a
        --              mis-set A/B cannot be mistaken for a null result.
        --   buckets  = occupied hash buckets   entries = distinct ids memoized
        --   maxchain = longest bucket; 1 = zero collisions this firing (and even
        --              >1 is correctness-neutral by theorem clause 4 — it is a
        --              COST witness, not a safety one)
        --   oracle/mism = byte-identity tallies; 'mism' MUST read 0 on a gate leg
        --              without NEGCTL, and MUST read >0 with it
        --   negctl   = verdicts the poison flipped (0 on every ship leg)
        -- On the B arm with the oracle off the hash memo is never written, so
        -- buckets/entries/maxchain all read 0 — the arm's own inertness witness.
        do
          rmhPrev <- readIORef g_readyMemoHashRef
          let !rmhN = rmFirings rmhPrev + 1
          if rmhN `mod` 64 /= 0
            then writeIORef g_readyMemoHashRef $! rmhPrev { rmFirings = rmhN }
            else do
              rmhSnap <- readIORef texMemoHRef
              let rmhChains = map length (IntMap.elems rmhSnap)
                  rmhNext = rmhPrev
                    { rmFirings  = rmhN
                    , rmBuckets  = IntMap.size rmhSnap
                    , rmEntries  = sum rmhChains
                    , rmMaxChain = if null rmhChains then 0 else maximum rmhChains }
              writeIORef g_readyMemoHashRef $! rmhNext
              putStrLn $ "[READY-MEMOHASH] mode="
                ++ (if readyMemoHashEnabled then "hash" else "map")
                ++ " firings=" ++ show (rmFirings rmhNext)
                ++ " buckets=" ++ show (rmBuckets rmhNext)
                ++ " entries=" ++ show (rmEntries rmhNext)
                ++ " maxchain=" ++ show (rmMaxChain rmhNext)
                ++ " oracle=" ++ show (rmChecked rmhNext)
                ++ " mism=" ++ show (rmMism rmhNext)
                ++ " negctl=" ++ show (rmNegctl rmhNext)
              hFlush stdout
        let rootReadyI = Map.fromList
              [ (rootLID, (uuid, verdict, hasBody))
              | (rootLID, uuid, _, verdict, hasBody, _, _, _) <- rows ]
            computedCache = Map.fromList
              [ (rootLID, RootReadyCache uuid sig verdict hasBody)
              | (rootLID, uuid, sig, verdict, hasBody, _, _, _) <- rows ]
            aliveUUIDs = Set.fromList (map soFullID dlfAvatars)
            -- F5: keep alive-but-frustum-culled roots (so a briefly-culled avatar
            -- doesn't re-pay FFI on return), drop DEPARTED roots (bounded memory).
            -- Fresh compute wins on overlap. Mirrors the grace-seed prune (full,
            -- non-culled 'dlfAvatars' as the alive set), reconciling the localID
            -- key ↔ UUID via rrcUUID.
            keptPrev = Map.filter (\c -> Set.member (rrcUUID c) aliveUUIDs) prevCache
            newCache = Map.union computedCache keptPrev
            checkedN = length [ () | (_,_,_,_,_,reused,_,_) <- rows, not reused ]
            reusedN  = length [ () | (_,_,_,_,_,reused,_,_) <- rows, reused ]
            flipsN   = length [ () | (_,_,_,verdict,_,_,mp,_) <- rows
                                   , case mp of { Just p -> p /= verdict; Nothing -> False } ]
            driftN      = length [ () | (_,_,_,_,_,_,_,d) <- rows, d /= 0 ]
            -- READYCLOSE #3: driftN == revealMissN + staleShowN by construction.
            revealMissN = length [ () | (_,_,_,_,_,_,_,d) <- rows, d == 1 ]
            staleShowN  = length [ () | (_,_,_,_,_,_,_,d) <- rows, d == 2 ]
        writeIORef dlbReadyRootCacheRef newCache
        -- [READYTEX-COVERAGE] scene-feed LEG-1 coverage oracle (OPENGIRL_READYTEX_DIAG,
        -- opt-in). For every held->ready RAW up-flip this due frame, assert that a
        -- readiness-dirty signal for the root (any part LID OR the root LID itself = the
        -- baked-tex up-flip carrier) landed within the last K frames. A MISS is a reveal
        -- the leg-2 F1 relaxation would leave invisibly held until the 128-frame net -> the
        -- leg-2 flip gates on this reading 100% over a TestVenue TP. Zero cost when the flag is
        -- off; reads/writes ONLY dlbReadyTexCovRef + dlbReadyReasonRef so the driftN
        -- gate is untouched.
        --
        -- MISS-REASON CLASSIFIER + INTERPRETATION (leg-2 targeting): measured coverage
        -- is only 26-61% -- most up-flips get NO dirty signal within K. The missBy split
        -- names the event feed leg-2 must add, per DOMINANT class:
        --   * mesh dominates  -> the up-flip is a mesh-residency event, and those ALREADY
        --     exist engine-side (g_mesh_ready_uuids drained into nrReadyLids). The fan
        --     currently lands PART LIDs; the fix is to ALSO fan mesh-ready to the ROOT
        --     LID (so a held root's own LID goes dirty) and/or widen the K window.
        --   * tex dominates   -> the baked-texture upload has no reliable carrier; the fix
        --     is the leg-1 noteEmitSkipUnresolved feed at the SKINNED/rigged resolve site
        --     (draw_builder.cpp) so g_texSkipPending -> nrReadyLids fans the root's baked
        --     UUID -> root LID dirty.
        --   * partset dominates -> a membership / baked-appearance struct change flips the
        --     AND with no per-LID dirty carrier; the fix is a struct-event feed (entered/
        --     departed part -> root LID dirty).
        --   * rig ~0 (the rigged flag is stable once a part is resident) and grace == 0 by
        --     construction (coverage watches the RAW pre-grace verdict) are sanity lanes;
        --     a nonzero reading flags an unexpected path. multi folds the 'other' bucket
        --     (>1 blocker, or a flip with no recorded held reason).
        when readyTexDiagEnabled $ do
          cov0    <- readIORef dlbReadyTexCovRef
          reason0 <- readIORef dlbReadyReasonRef   -- last (reasonMask, sig) per grouped root
          tomb0   <- readIORef dlbReadyTombRef     -- pruned-root tombstones (mask, sig, prunedFrame)
          let fnow = dlfFrameCount
              k    = readyTexCovK
              tombT = readyTexTombT
              -- roots that received a dirty signal THIS due frame: a part LID (rgDirty)
              -- or the root LID itself in the dirty union (the baked-tex UUID carrier).
              dirtyNow =
                [ rootLID
                | (rootLID, rg) <- Map.toList grouped
                , rgDirty rg || IntSet.member (fromIntegral rootLID) readyDirtyLids ]
              -- Merge this frame's signals (new frame# wins; Map.union is left-biased).
              seenAfter = Map.union (Map.fromList [ (r, fnow) | r <- dirtyNow ])
                                    (rtcSeen cov0)
              -- held->ready raw up-flips observed this frame (verdict True, was False),
              -- carrying the CURRENT membership sig for the part-set reason diff.
              flipRows = [ (rootLID, sig)
                         | (rootLID, _, sig, verdict, _, _, mp, _) <- rows
                         , verdict, mp == Just False ]
              isHit r = case Map.lookup r seenAfter of
                          Just f  -> fnow - f <= k
                          Nothing -> False
              hits      = length [ () | (r, _) <- flipRows, isHit r ]
              missFlips = [ rs | rs@(r, _) <- flipRows, not (isHit r) ]
              -- Map a known blocker mask (+ its sig at record time) to a reason bucket.
              --   0 = mesh, 1 = rig, 2 = tex, 3 = part-set, 4 = grace, 5 = multi/other.
              -- Precedence: a changed membership/baked-appearance signature is attributed
              -- to part-set (a struct event with no per-LID dirty carrier) ahead of the
              -- mesh/tex blocker bits.
              maskBucket mask hSig curSig
                | hSig /= curSig = 3 :: Int                  -- membership/appearance changed
                | mask == 1      = 0                          -- mesh-residency blocker only
                | mask == 2      = 2                          -- baked-tex blocker only
                | mask == 4      = 1                          -- rigged-flag flip (reserved, ~0)
                | otherwise      = 5                          -- both bits set, or mask 0 -> multi
              -- MISS-REASON + REAPPEAR CLASSIFIER. The verdict is now True (every input
              -- true), so the component(s) recorded FALSE at the root's last computation
              -- ARE the component(s) that flipped it up. Live reason0 wins; when the root
              -- was pruned (frustum/TP cull) it has no live reason -> consult the tombstone
              -- (retained T frames) instead of blindly folding to 'multi'.
              --   Left ()          = reentry (root left ready, returned ready; NOT a miss)
              --   Right (bkt, tomb) = a miss in bucket 'bkt'; tomb=True if via tombstone
              classifyFlip (r, curSig) =
                case Map.lookup r reason0 of
                  Just (mask, hSig) -> Right (maskBucket mask hSig curSig, False)  -- live reason
                  Nothing ->
                    case Map.lookup r tomb0 of
                      Just (tmask, tSig, pf)
                        | fnow - pf <= tombT ->
                            if tmask == 0
                              then Left ()                             -- pruned-while-READY -> reentry
                              else Right (maskBucket tmask tSig curSig, True)  -- tombMiss
                      _ -> Right (5, False)                            -- no reason, no fresh tomb -> multi
              flipCls    = map classifyFlip missFlips
              reentryN   = length [ () | Left () <- flipCls ]
              missCls    = [ bt | Right bt <- flipCls ]  -- (bucket, viaTombstone); excludes reentry
              misses     = length missCls
              tombMissN  = length [ () | (_, True) <- missCls ]
              cntB b     = length [ () | (bk, _) <- missCls, bk == b ]
              mMesh = cntB 0; mRig = cntB 1; mTex = cntB 2
              mPart = cntB 3; mGrace = cntB 4; mMulti = cntB 5
              -- Prune to the useful K-frame window (bounded by #roots-seen).
              prunedSeen = Map.filter (\f -> fnow - f <= k) seenAfter
              cov1 = cov0 { rtcSeen      = prunedSeen
                          , rtcHits      = rtcHits cov0 + hits
                          , rtcMisses    = rtcMisses cov0 + misses
                          , rtcMissMesh  = rtcMissMesh cov0 + mMesh
                          , rtcMissRig   = rtcMissRig cov0 + mRig
                          , rtcMissTex   = rtcMissTex cov0 + mTex
                          , rtcMissPart  = rtcMissPart cov0 + mPart
                          , rtcMissGrace = rtcMissGrace cov0 + mGrace
                          , rtcMissMulti = rtcMissMulti cov0 + mMulti
                          , rtcReentry   = rtcReentry cov0 + reentryN
                          , rtcTombMiss  = rtcTombMiss cov0 + tombMissN }
          -- Refresh the reason map: recompute the blocker mask for roots RECOMPUTED HELD
          -- this frame (verdict False, not reused); record roots computed READY with
          -- mask 0 (so a later prune tombstones them as reentry candidates, not stale
          -- blockers); carry forward entries for roots still grouped (reused-held keeps
          -- its last mask); drop departed roots (they move to the tombstone below). Only
          -- the cheap peekMesh+mbGetIsRigged is re-paid (texMemoRef already warmed above).
          let heldNow = [ (rootLID, sig, rgParts rg, rgRoot rg)
                        | (rootLID, _, sig, verdict, _, reused, _, _) <- rows
                        , not verdict, not reused
                        , Just rg <- [Map.lookup rootLID grouped] ]
              readyNow = [ (rootLID, (0 :: Word8, sig))
                         | (rootLID, _, sig, verdict, _, _, _, _) <- rows, verdict ]
          freshReasons <- forM heldNow $ \(rootLID, sig, parts, av) -> do
                            mask <- foldReasonMask av parts
                            pure (rootLID, (mask, sig))
          let groupedKeys = Map.keysSet grouped
              carried     = Map.restrictKeys reason0 groupedKeys
              -- freshReasons (held recompute) and readyNow (ready=mask 0) are disjoint on
              -- not-reused roots and both win over 'carried' (the reused-held fallback).
              newReason   = Map.unions [ Map.fromList freshReasons
                                       , Map.fromList readyNow
                                       , carried ]
          writeIORef dlbReadyReasonRef newReason
          -- Tombstone lifecycle: entries pruned from the reason map (root left the grouped
          -- set) move to the tombstone tagged with this frame#; drop any older than T and
          -- any root that is back in the grouped set (a live reason shadows it). Bounded by
          -- #roots × T. DIAG-only; never touched off-flag.
          let prunedReasons = Map.withoutKeys reason0 groupedKeys
              tombFromPruned = Map.map (\(m, s) -> (m, s, fnow)) prunedReasons
              tombMerged     = Map.union tombFromPruned tomb0   -- fresh prune wins
              tombNext       = Map.filter (\(_, _, pf) -> fnow - pf <= tombT)
                                          (Map.withoutKeys tombMerged groupedKeys)
          writeIORef dlbReadyTombRef tombNext
          -- [READY-COV] CADENCE-ALIASING FIX (2026-08-03). The old gate was
          -- 'fnow mod 600 == 0', but this block lives INSIDE the readiness fold,
          -- which on the default cadence runs only when 'fnow mod 16 == 5'.
          -- 600 = 8 (mod 16) and 1200 = 0 (mod 16), so a pure-cadence due frame
          -- could NEVER coincide with the print — the oracle emitted only when an
          -- upload forced an off-cadence due frame (cold load / streaming). The
          -- accumulators were complete (reset only at print) so no data was lost,
          -- but two legs could not produce comparable windows and the ctrl arm of
          -- the 2026-08-03 dirsplit A/B emitted only the vacuous f=0 window
          -- (gate C4 VOID). Gate instead on the DUE-FRAME index so the print
          -- lands on the pure-cadence due frame of every 40th block (~640f).
          let readyCovDue = fnow `mod` cadN == 5 `mod` cadN
                            && (fnow `div` cadN) `mod` 40 == 0
                where cadN = readyRecomputeN
          if readyCovDue
            then do
              let th = rtcHits cov1; tm = rtcMisses cov1; tot = th + tm
                  pct = if tot == 0 then 100
                        else round (100 * fromIntegral th / fromIntegral tot :: Double) :: Int
                  -- tombstone-resolved = flips the reappear-classifier rescued from the
                  -- 'multi' bucket via a live tombstone: reentry (excluded from the miss
                  -- denominator) + tombMiss (attributed to its real pre-cull blocker). A
                  -- rising tombResolved with pct climbing toward ~100 is the F1-flip gate.
                  tombResolved = rtcReentry cov1 + rtcTombMiss cov1
              -- [READY-COV] headline: the coverage number the F1-flip decision reads.
              putStrLn $ "[READY-COV] f=" ++ show fnow
                ++ " pct=" ++ show pct
                ++ " hits=" ++ show th ++ " misses=" ++ show tm
                ++ " tombResolved=" ++ show tombResolved
                ++ " (reentry=" ++ show (rtcReentry cov1)
                ++ " tombMiss=" ++ show (rtcTombMiss cov1) ++ ")"
                ++ " K=" ++ show k ++ " T=" ++ show tombT
              putStrLn $ "[READYTEX-COVERAGE] f=" ++ show fnow
                ++ " hits=" ++ show th ++ " misses=" ++ show tm
                ++ " pct=" ++ show pct ++ " K=" ++ show k
                ++ " reentry=" ++ show (rtcReentry cov1)
                ++ " tombMiss=" ++ show (rtcTombMiss cov1)
                ++ " missBy: mesh=" ++ show (rtcMissMesh cov1)
                ++ " rig=" ++ show (rtcMissRig cov1)
                ++ " tex=" ++ show (rtcMissTex cov1)
                ++ " partset=" ++ show (rtcMissPart cov1)
                ++ " grace=" ++ show (rtcMissGrace cov1)
                ++ " multi=" ++ show (rtcMissMulti cov1)
              hFlush stdout
              writeIORef dlbReadyTexCovRef cov1
                { rtcHits = 0, rtcMisses = 0, rtcMissMesh = 0, rtcMissRig = 0
                , rtcMissTex = 0, rtcMissPart = 0, rtcMissGrace = 0, rtcMissMulti = 0
                , rtcReentry = 0, rtcTombMiss = 0 }
            else writeIORef dlbReadyTexCovRef cov1
        (exF, exD) <- readIORef exemptCntRef
        modifyIORef' dlbReadyStatsRef $ \s -> s
          { rsIncrN   = rsIncrN s + (if fullMode then 0 else 1)
          , rsFullN   = rsFullN s + (if fullMode then 1 else 0)
          , rsChecked = rsChecked s + checkedN
          , rsReused  = rsReused s + reusedN
          , rsFlips   = rsFlips s + flipsN
          , rsDrift   = rsDrift s + driftN
          , rsRevealMiss = rsRevealMiss s + revealMissN
          , rsStaleShow  = rsStaleShow  s + staleShowN
          , rsPoisonN    = rsPoisonN    s + (if negctlPoison then 1 else 0)
          , rsExFail     = rsExFail     s + exF
          , rsExDflt     = rsExDflt     s + exD }
        -- Change-triggered (silent unless drift on a safety-net frame): the
        -- corpus falsifier for change-signal incompleteness. Keyset is identical
        -- both ways (same 'grouped'), so incrOnly/fullOnly are 0 by construction.
        when (fullMode && driftN > 0) $ do
          putStrLn $ "[DLB-READY] DRIFT f=" ++ show dlfFrameCount
            ++ " incrOnly=0 fullOnly=0 valDiff=" ++ show driftN
            ++ " revealMiss=" ++ show revealMissN
            ++ " staleShow=" ++ show staleShowN
          hFlush stdout
        -- SPEC⑤ COMPUTE bracket close.
        when dlfDrawLoopProfile $ do
          void $ evaluate (Map.size rootReadyI)
          tC1 <- queryPerformanceCounter
          modifyIORef' dlbProfReadyComputeRef (+ (tC1 - tC0))
        -- LEG-2 ship path (OPENGIRL_READY_TEXPEND): prune the baked-tex pending map
        -- to roots still grouped this frame (same lifecycle as the reason map's
        -- Map.restrictKeys to grouped). A departed avatar's rootLID drops from every
        -- UUID's set; a UUID left with no roots drops entirely -> bounded, no leak.
        -- A root that returns still-held re-records via 'partTexturesReady'. The
        -- poll drops UUIDs once fanned; this drops LIDs whose avatar left the scene.
        -- Off-flag: inert (the map is never populated, so this folds Map.empty).
        when readyTexPendEnabled $ do
          let groupedLids = IntSet.fromList (map fromIntegral (Map.keys grouped))
              pruneToGrouped =
                Map.mapMaybe (\s -> let s' = IntSet.intersection s groupedLids
                                    in if IntSet.null s' then Nothing else Just s')
          modifyIORef' dlbTexPendingRef  pruneToGrouped
          modifyIORef' dlbMeshPendingRef pruneToGrouped  -- LEG-2B: same lifecycle as the tex map
        pure rootReadyI

  -- drawLoop lever #4 (sig-gate feed): record whether ANY visible avatar root is
  -- RAW not-ready (pre-grace) this compute. The caller (V2, or the legacy
  -- GATE flag) reads this to force the NEXT due frame to RUN the fold when held roots
  -- exist — held roots are the only up-flip candidates and must always recompute (the
  -- F1 carve-out; under V2 this carve-out REPLACES the dropped dirty-lane's held→ready
  -- coverage). Written ONLY under an active gate/negctl flag → off-flag byte-identical.
  when (readySigV2Enabled || readySigGateEnabled || readySigNegctl) $
    writeIORef dlbReadyHeldRef (any (\(_, ready, _) -> not ready) (Map.elems rootReady))
  writeIORef dlbReadyBodyRef (Map.map (\(_, _, hasBody) -> hasBody) rootReady)

  -- Grace pass: a not-ready root shows anyway once the grace window elapses, so a
  -- permanently-broken asset never hides an avatar forever.
  --
  -- The grace clock must measure WALL-CLOCK frames-not-ready, so we CARRY FORWARD
  -- 'firstSeen' across frames rather than rebuild it from only this frame's roots:
  --   * seed the accumulator from 'oldGrace' (so a held root that is frustum-culled
  --     OR simply not re-evaluated this frame keeps its firstSeen — without this,
  --     a held avatar flickering at the frustum edge would reset its clock every
  --     reappearance and never expire);
  --   * a root observed READY this frame is deleted from the clock;
  --   * a not-ready root keeps (or, if new, sets) its firstSeen.
  -- To stay bounded, the seed is pruned to roots still present in the scene
  -- ('dlfAvatars' is the FULL avatar list — NOT frustum-culled — so this drops
  -- only genuinely-despawned avatars, never merely off-screen held ones).
  -- SPEC⑤ GRACE bracket: grace/stick hysteresis pass. The closing evaluate pulls
  -- the grace-foldl force into this bucket → post-⑤ readyMs is slightly
  -- higher/more-accurate than pre-⑤ (not cross-comparable; SPEC#2's A/B is both-⑤).
  tGr0 <- if dlfDrawLoopProfile then queryPerformanceCounter else pure 0
  oldGrace <- readIORef dlbAvatarGraceRef
  oldStick <- readIORef dlbAvatarReadyStickRef
  -- SKELETON OWNER (lane-PET H1, O2b): animesh owner roots are readiness roots too
  -- (their parts group under the root by the owner walk). Without them here the
  -- prune below drops an owner's grace + stick entries EVERY frame: a never-ready
  -- pet would hold forever (no grace fallback) and lose the blink hold. Same owner
  -- set as the S4 skin-state feed; [] under OPENGIRL_ANIMESH_DRAW=0 (B arm
  -- byte-identical). PIN_RENDER (animeshOwnerLidsRef is hs-render only).
  ownersAlive <- currentAnimeshOwners dlfObjectsRaw
  let fc         = dlfFrameCount
      grace      = dlfCloudGraceFrames
      aliveRoots = Set.fromList (map soFullID dlfAvatars ++ map soFullID ownersAlive)
      seedGrace  = Map.filterWithKey (\u _ -> Set.member u aliveRoots) oldGrace
      seedStick  = Map.filterWithKey (\u _ -> Set.member u aliveRoots) oldStick
      -- BLINK fix: a root is shown if it is genuinely ready THIS frame OR it was
      -- proven fully ready within the last blinkHoldFrames (down-edge hysteresis,
      -- keyed by rootUUID). This NEVER shows an avatar that was not already
      -- complete (Hard Rule 1): the latch is only seeded by a real ready==True.
      stickShow rootUUID =
        blinkHoldFrames > 0
          && case Map.lookup rootUUID seedStick of
               Just lastReady -> (fc - lastReady) <= blinkHoldFrames
               Nothing        -> False
      -- FULL-LOAD CLOUD (owner full-load bench fix, 2026-09-07): 'lm' is the
      -- fully-loaded verdict the cloud-placeholder set keys on. It equals 'rm' in
      -- every branch EXCEPT the grace fallback, where 'rm' may be True (body drawn so
      -- a broken asset does not hide forever) while 'lm' is False (textures/mesh not
      -- yet complete → keep the cloud up). The 'stickShow' branch yields lm=True, so
      -- the BLINK fix is preserved: a once-complete avatar with a transient part-drop
      -- does NOT flicker back to a cloud. rm/gm/sm are unchanged → readyMap byte-id.
      stepG (rm, gm, sm, lm) (rootLID, (rootUUID, ready, hasBody))
        | avatarBodyRequired && not hasBody =
            -- No resident rigged mesh means there is literally no body draw
            -- submission to reveal. Keep the cloud indefinitely and clear any
            -- stale ready/grace latch; when a body first arrives, its grace clock
            -- starts from that observation rather than expiring immediately.
            ( Map.insert rootLID False rm, Map.delete rootUUID gm, Map.delete rootUUID sm
            , Map.insert rootLID False lm )
        | ready =
            -- loaded: clear grace clock, refresh the sticky latch to this frame.
            ( Map.insert rootLID True rm, Map.delete rootUUID gm, Map.insert rootUUID fc sm
            , Map.insert rootLID True lm )
        | stickShow rootUUID =
            -- transient blip on an already-complete avatar: keep showing, do NOT
            -- restart the grace clock, carry the sticky latch forward unchanged.
            ( Map.insert rootLID True rm
            , gm
            , maybe sm (\lr -> Map.insert rootUUID lr sm) (Map.lookup rootUUID seedStick)
            , Map.insert rootLID True lm )
        | otherwise =
            let firstSeen = Map.findWithDefault fc rootUUID seedGrace
                expired   = grace > 0 && (fc - firstSeen) >= grace
            in ( Map.insert rootLID expired rm
               , Map.insert rootUUID firstSeen gm
               , sm
               -- grace fallback: the body may draw (rm=expired) but the avatar is
               -- NOT audit-complete; cloud retirement separately checks committed body draws.
               , Map.insert rootLID False lm )
      (readyMap, newGrace, newStick, loadedMap) =
        foldl stepG (Map.empty, seedGrace, seedStick, Map.empty) (Map.toList rootReady)
  writeIORef dlbAvatarGraceRef newGrace
  writeIORef dlbAvatarReadyStickRef newStick
  writeIORef dlbAvatarLoadedRef loadedMap
  when (avatarClosureEnabled && dlfFrameCount `mod` 120 == 0) $ do
    putStrLn $ "[AVATAR-CLOSURE] f=" ++ show dlfFrameCount
      ++ " roots=" ++ show (Map.size loadedMap)
      ++ " loaded=" ++ show (Map.size (Map.filter id loadedMap))
      ++ " bodyless=" ++ show (length [() | (_,_,b) <- Map.elems rootReady, not b])
      ++ " source=delivered-asset-closure"
    hFlush stdout
  -- SPEC⑤ GRACE bracket close.
  when dlfDrawLoopProfile $ do
    void $ evaluate (Map.size readyMap)
    tGr1 <- queryPerformanceCounter
    modifyIORef' dlbProfReadyGraceRef (+ (tGr1 - tGr0))
  pure readyMap

-- ---------------------------------------------------------------------------
-- drawLoop lever #4 — readiness cheap-fold input signature (OPENGIRL_READY_SIG_GATE).
-- ---------------------------------------------------------------------------

-- | Cheap Word64 signature over 'computeReadyAvatars'' cheap-fold INPUTS, computed
-- by the caller each due frame to change-gate the fold (see 'readySigGateEnabled').
-- It is a strict, allocation-free XOR-fold over the visible mesh parts — MUCH cheaper
-- than the fold it gates (no Map.fromListWith spine, no Phase-B rows/cache rebuild, no
-- grace foldl). It resolves each part's root via the SAME 'lookupParent' the grouping
-- uses (a Map.lookup when the parent index is on), so it sees exactly the grouping's
-- membership + per-root state.
--
-- SIGNATURE COVERAGE (the correctness argument) — every input whose change can alter
-- the fold's Map-output enters the sig, so sig-unchanged ⇒ the grouping keyset +
-- every per-root finalSig + every rgDirty are identical:
--
--   * part localID  (soLocalID so)      → grouping keyset + membership (part enter/leave)
--   * part meshHash  (hashUuid64 mid)    → rgMesh (the Phase-A membership signature lane)
--   * root  localID  (soLocalID av)      → keyset + part→root assignment (re-parent)
--   * root  texSig   (⊕ soTextureIDs av) → F3 finalSig texture lane (a re-bake flips it)
--   * part  dirty bit (partLID ∈ dlfReadyDirtyLids) → rgDirty (the reuse gate; ALSO the
--                     carrier for eviction — evictDelta lands the LID the SAME frame,
--                     which is exactly why driftN stays 0)
--   * root  dirty bit (rootLID ∈ dlfReadyDirtyLids) → rootDirty (the F1 held-reuse input;
--                     only matters when held roots exist, which forces recompute anyway)
--
-- rgCount is covered implicitly (a changed part count changes the folded part-LID set).
-- The residual ready→unready eviction WITHOUT a same-frame dirty signal is the
-- device-lost-SAFE direction the incremental path already tolerates (stale-TRUE), and
-- is bounded by the ~128f full-rescan net that this gate never skips. Fields are bound
-- non-linearly per part (FNV-1a mix) BEFORE the cross-part XOR so a field-swap between
-- two parts cannot XOR-cancel; the cross-part XOR keeps the sig order-independent (the
-- fold's verdict is order-independent too), avoiding false churn on a mere reorder.
--
-- V2 (OPENGIRL_READY_SIG_V2=1 — the re-land fix; opt-in pre-merge): the per-LID dirty
-- lane (pDirty/rDirty) is DROPPED from the mix. The instrument named it the churner; both
-- output-changing flip directions are covered without it (held→ready via 'prevHadHeld';
-- ready→held via the safety net) — see 'readySigV2Enabled'. With V2 the sig folds only
-- the membership/asset lanes (part/root LID + mesh + texSig), so it churns ONLY on a
-- genuine change and settles → high skipRate. V2 off = the dirty-lane sig for A/B.
computeReadyInputSig :: DrawLoopFrameInputs -> Word64
computeReadyInputSig DrawLoopFrameInputs{..} = foldl' step 0 dlfVisible
  where
    hashUuid64 u = fromIntegral (uuidToMeshHash u) :: Word64
    v2 = readySigV2Enabled
    -- ★ RUNG B: unbox once. Under V2 (the default) 'dirtyLane' is 0 and 'pDirty'/'rDirty'
    -- are never demanded, so this binding is never forced here at all — which is the
    -- point: on the V2 path the signature does not need the union, and after RUNG A the
    -- signature usually does not run either.
    readyDirtyLids = unLazily dlfReadyDirtyLids
    -- FNV-1a 64-bit over the per-part word list (binds fields; multiply is non-linear).
    fnv1a = foldl' (\h v -> (h `xor` v) * 0x100000001b3) 0xcbf29ce484222325
    step !acc (so, _, _) =
      case soMeshID so of
        Nothing  -> acc
        Just mid -> case lookupParent dlfParentIndexOn dlfParentIndex dlfObjectsRaw so of
          Nothing -> acc
          Just av ->
            let partLID = fromIntegral (soLocalID so) :: Word64
                rootLID = fromIntegral (soLocalID av) :: Word64
                meshH   = hashUuid64 mid
                texSig  = foldl' (\a u -> a `xor` hashUuid64 u) 0 (soTextureIDs av)
                pDirty  = if IntSet.member (fromIntegral (soLocalID so)) readyDirtyLids then 1 else 0
                rDirty  = if IntSet.member (fromIntegral (soLocalID av)) readyDirtyLids then 2 else 0
                -- V2 drops the dirty lane (the named churner); legacy keeps it for A/B.
                dirtyLane = if v2 then 0 else (pDirty + rDirty :: Word64)
                ph      = fnv1a [partLID, meshH, rootLID, texSig, dirtyLane]
            in acc `xor` ph

-- ---------------------------------------------------------------------------
-- Scene-feed LEG-2 baked-tex residency poll (OPENGIRL_READY_TEXPEND, default ON).
-- ---------------------------------------------------------------------------

-- | Poll the held-root baked-tex pending map ('dlbTexPendingRef') and, for each
-- pending UUID now RESIDENT, return the union of its held avatar-root LIDs (the
-- caller folds this into 'dlfReadyDirtyLids', the SAME union 'nrReadyLids' feeds)
-- and DROP that UUID entry. Called once per frame at the OpenGirl drain site; it
-- self-gates to the readiness recompute cadence so a fanned reveal is OBSERVED by
-- 'computeReadyAvatars' the SAME frame (cadence == the '5 mod readyRecomputeN'
-- due-slot). The per-frame FFI is bounded to 'texPendPollCap' UUIDs with a rotated
-- (round-robin) window start so a backlog above the cap never starves. Uses the
-- SAME FFI ('rendererLookupTexture') the readiness verdict tests with, so polled
-- residency matches the verdict's residency exactly (no UUID-domain mismatch).
--
-- Off-flag (OPENGIRL_READY_TEXPEND=0), off-cadence, or empty map: returns
-- 'IntSet.empty' and touches nothing -> byte-identical with the flag disabled.
-- This is signal-ADDING only (it can only turn a coverage MISS into a hit / force
-- an extra recompute), so it cannot leave an avatar stale-held; see the flag doc.
{-# INLINE pollTexPendReady #-}
pollTexPendReady :: DrawLoopBodyCtx -> Int -> IO IntSet.IntSet
pollTexPendReady DrawLoopBodyCtx{..} frameCount
  | not readyTexPendEnabled = pure IntSet.empty
  | not onCadence           = pure IntSet.empty
  | otherwise = do
      pend <- readIORef dlbTexPendingRef
      -- FAILFAN (A)+(C): refresh the shared failed-set snapshot and fan the roots
      -- held on UUIDs that ENTERED the set since the previous poll. Runs before the
      -- residency batch and UNCONDITIONALLY on the pending map (even when empty) so
      -- the snapshot 'computeReadyAvatars' reads is never more than one cadence old.
      (failedNow, failLids) <-
        if not readyFailFanEnabled
          then pure (Set.empty, IntSet.empty)
          else do
            fset <- Set.fromList . map LLUUID <$> rendererSnapshotFailedTextures
            (_, prevFailed) <- readIORef g_failSnapRef
            writeIORef g_failSnapRef (frameCount, fset)
            let newly = Set.toList (Set.difference fset prevFailed)
                waits = [ s | u <- newly, Just s <- [Map.lookup u pend] ]
                lids  = IntSet.unions waits
            unless (null newly) $ do
              (e0, f0, r0) <- readIORef g_failFanRef
              let acc@(e1, f1, r1) = ( e0 + length newly
                                     , f0 + length waits
                                     , r0 + IntSet.size lids )
              writeIORef g_failFanRef acc
              putStrLn $ "[FAILFAN] f=" ++ show frameCount
                ++ " newlyFailed=" ++ show (length newly)
                ++ " fanned=" ++ show (length waits)
                ++ " roots=" ++ show (IntSet.size lids)
                ++ " failSetN=" ++ show (Set.size fset)
                ++ " pendN=" ++ show (Map.size pend)
                ++ " | cum edges=" ++ show e1 ++ " fans=" ++ show f1
                ++ " roots=" ++ show r1
              hFlush stdout
            pure (fset, lids)
      if Map.null pend
        then pure failLids
        else do
          -- FAILFAN (B): terminally-dead UUIDs can never go resident, so they are
          -- excluded from the capped residency rotation — they are carried by the
          -- edge fan above. Empty filter off-flag -> the original batch selection.
          let keys  = [ u | u <- Map.keys pend, not (Set.member u failedNow) ]
              n     = length keys
              -- Round-robin window: rotate the start once per poll so a >cap
              -- backlog is covered over successive cadence frames (no starvation).
              start = if n <= texPendPollCap
                        then 0
                        else (frameCount `div` cadenceN) `mod` n
              batch = take texPendPollCap (drop start keys ++ keys)  -- wrap-around
          resids <- forM batch $ \u -> do
                      h <- BS.useAsCString (uuidBytes u) $ \p ->
                             rendererLookupTexture (castPtr p)
                      pure (u, h /= INVALID_TEXTURE)
          let resident = [ u | (u, True) <- resids ]
          if null resident
            then pure failLids
            else do
              -- Fan the held rootLIDs of every now-resident UUID, then drop those
              -- UUID entries (they are resident — no longer a blocker to track).
              let readyLids = IntSet.unions
                                [ s | u <- resident, Just s <- [Map.lookup u pend] ]
              modifyIORef' dlbTexPendingRef (\m -> foldr Map.delete m resident)
              pure (IntSet.union failLids readyLids)
  where cadenceN  = readyRecomputeN
        onCadence = cadenceN <= 1
                    || frameCount `mod` cadenceN == 5 `mod` cadenceN

-- ---------------------------------------------------------------------------
-- [RAWROOT] blocking-texture census — the "why does foldPartsReady never
-- succeed" instrument. DEFAULT ON (opt-out OPENGIRL_RAWROOT_CENSUS=0).
-- ---------------------------------------------------------------------------
-- WHY THIS EXISTS. At Blue Moon Bay ~97% of avatar roots are PERMANENTLY raw-
-- not-ready (dirsplit 2026-08-03: @why{held=180}@ of 185 root-visits), so no
-- root is ever a readiness cache hit, every due frame recomputes ~35 roots, and
-- avatars become visible ONLY because the 600-frame grace window expires
-- ('dlfCloudGraceFrames', the reveal path that carries 100% of this venue). The
-- blocking conjunct is 'partTexturesReady' (the baked-texture residency term) —
-- @[READY-COV]@'s @missBy@ split reads @tex@.
--
-- THE QUESTION THIS ANSWERS. 'dlbTexPendingRef' already holds exactly
-- @(blocking baked-resolved UUID -> IntSet of held root LIDs)@ on the shipped
-- default. What was never asked is whether those UUIDs are in the texture
-- REQUEST set at all. A blocking UUID absent from the request set has NO
-- PUBLISHER: nothing downloads it, so nothing uploads it, so the AND can never
-- close and the root is held until grace expiry — forever, not "still loading".
--
-- CLASSES, in precedence order:
--   sent  = an UNRESOLVED baked sentinel. 'resolveBakedTexFromAvatar' falls
--           through to the RAW sentinel when the avatar root's TE list is
--           shorter than the baked index or the slot is null
--           (Viewer\/Frame\/DrawLoop.hs:289-293). A sentinel is not a fetchable
--           asset, and BOTH admission filters exclude it BY NAME — the Haskell
--           collector (@not (isBakedSentinel u)@, app\/OpenGirl.hs:1786, :10774)
--           and the engine's unresolved-note (@sentinelToBakedTEIndex(u) < 0@,
--           engine\/draw_builder.cpp:8131). So it is demanded by exactly one
--           consumer and requestable by zero publishers.
--   fail  = engine terminal-FAILED (404 \/ broken asset). Also never lands, but
--           for an honest reason; its fix shape is an exemption, not a feed.
--   resid = resident RIGHT NOW => a stale pending entry, not a live blocker
--           (expected ~0: 'pollTexPendReady' deletes these).
--   NOREQ = a real, fetchable UUID that is NOT in the request set. THE FINDING.
--   req   = in the request set but not yet resident => genuinely still
--           streaming; this is the ONLY class that time alone can fix.
--
-- Also prints the per-conjunct blocker histogram from 'dlbReadyReasonRef'
-- (mask 1 = mesh-residency, 2 = baked-texture, 3 = both, 0 = ready), which is
-- populated when OPENGIRL_READYTEX_DIAG=1 — i.e. it tells you WHICH conjunct
-- holds each root, not merely how many are held.
--
-- COST. One IORef read + at most 'rawRootCensusCap' memo-free FFI probes +
-- pure classification, once every 'rawRootCensusEvery' frames. Off-flag it is a
-- single Bool test and touches nothing. Never mutates readiness state.
{-# NOINLINE rawRootCensusEnabled #-}
rawRootCensusEnabled :: Bool
rawRootCensusEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RAWROOT_CENSUS"
  -- Diagnostic default-OFF (owner directive 2026-09-07). This [RAWROOT] census
  -- does FFI texture lookups over up to 256 entries + a putStrLn every 600
  -- frames; it is telemetry, not a feature. Opt-IN via OPENGIRL_RAWROOT_CENSUS=1.
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }

rawRootCensusEvery :: Int
rawRootCensusEvery = 600

rawRootCensusCap :: Int
rawRootCensusCap = 256

rawRootCensus :: DrawLoopBodyCtx -> Int -> Set.Set LLUUID -> IO ()
rawRootCensus DrawLoopBodyCtx{..} frameCount reqSet
  | not rawRootCensusEnabled                 = pure ()
  | frameCount <= 0                          = pure ()
  | frameCount `mod` rawRootCensusEvery /= 0 = pure ()
  | otherwise = do
      texPend  <- readIORef dlbTexPendingRef
      meshPend <- readIORef dlbMeshPendingRef
      reasons  <- readIORef dlbReadyReasonRef
      failedBs <- rendererSnapshotFailedTextures
      let failedS   = Set.fromList failedBs
          entries   = take rawRootCensusCap (Map.toList texPend)
          texRoots  = IntSet.unions (Map.elems texPend)
          meshRoots = IntSet.unions (Map.elems meshPend)
      classified <- forM entries $ \(u, lids) -> do
        h <- BS.useAsCString (uuidBytes u) $ \p -> rendererLookupTexture (castPtr p)
        let c | isBakedSentinel u                = "sent"  :: String
              | Set.member (uuidBytes u) failedS = "fail"
              | h /= INVALID_TEXTURE             = "resid"
              | Set.member u reqSet              = "req"
              | otherwise                        = "NOREQ"
        pure (c, u, IntSet.size lids)
      let cnt c    = length [ () | (c', _, _) <- classified, c' == c ]
          rts c    = sum    [ n  | (c', _, n) <- classified, c' == c ]
          sample c = take 3 [ take 8 (uuidToString u) ++ "/r" ++ show n
                            | (c', u, n) <- classified, c' == c ]
          mk m     = length [ () | (mm, _) <- Map.elems reasons, mm == (m :: Word8) ]
      putStrLn $ "[RAWROOT] f=" ++ show frameCount
        ++ " texUUIDs=" ++ show (Map.size texPend)
        ++ " texRoots=" ++ show (IntSet.size texRoots)
        ++ " meshUUIDs=" ++ show (Map.size meshPend)
        ++ " meshRoots=" ++ show (IntSet.size meshRoots)
        ++ " reqSetN=" ++ show (Set.size reqSet)
        ++ " sampled=" ++ show (length classified)
        ++ " | NOREQ=" ++ show (cnt "NOREQ") ++ "/r" ++ show (rts "NOREQ")
        ++ " req=" ++ show (cnt "req") ++ "/r" ++ show (rts "req")
        ++ " sent=" ++ show (cnt "sent") ++ "/r" ++ show (rts "sent")
        ++ " fail=" ++ show (cnt "fail")
        ++ " resid=" ++ show (cnt "resid")
        -- FAILFAN: the engine failed-set SIZE, independent of Haskell pending-map
        -- bookkeeping. P3 asks whether the publish reached the wire; a UUID can only
        -- be in this set if a request was issued and the asset server answered, so
        -- this is the same evidence measured without going through 'texPend'.
        ++ " engFailN=" ++ show (Set.size failedS)
        ++ " | mask[rdy/mesh/tex/both]=" ++ show (mk 0) ++ "/" ++ show (mk 1)
        ++ "/" ++ show (mk 2) ++ "/" ++ show (mk 3)
      putStrLn $ "[RAWROOT-S] f=" ++ show frameCount
        ++ " NOREQ:" ++ unwords (sample "NOREQ")
        ++ " | req:" ++ unwords (sample "req")
        ++ " | sent:" ++ unwords (sample "sent")
      hFlush stdout

-- ---------------------------------------------------------------------------
-- Scene-feed LEG-2B mesh residency poll (OPENGIRL_READY_TEXPEND — SAME flag).
-- ---------------------------------------------------------------------------

-- | LEG-2B mirror of 'pollTexPendReady' for the MESH-residency held-root class.
-- Poll the held-root mesh pending map ('dlbMeshPendingRef') and, for each pending
-- mesh UUID now RESIDENT, return the union of its held avatar-root LIDs (the caller
-- unions this into 'dlfReadyDirtyLids' the SAME way as the tex reveal) and DROP that
-- UUID entry. Residency is probed with 'peekMesh' — the SAME cheap, non-mutating
-- residency-only mechanism the readiness verdict tests with (one FFI
-- 'c_mesh_lookup_by_uuid' hashmap lookup; no CEWarm→CEReady promote, no STM), so
-- polled residency matches the verdict's exactly (no UUID-domain mismatch). Same
-- cadence self-gate + round-robin cap ('texPendPollCap') as the tex poll so a fanned
-- reveal is OBSERVED by 'computeReadyAvatars' the SAME due frame and a >cap backlog
-- never starves.
--
-- Off-flag (OPENGIRL_READY_TEXPEND=0), off-cadence, or empty map: returns
-- 'IntSet.empty' and touches nothing -> byte-identical with the flag disabled.
-- Signal-ADDING only (can only turn a coverage MISS into a hit / force an extra
-- recompute), so it cannot leave an avatar stale-held; see the flag doc.
{-# INLINE pollMeshPendReady #-}
pollMeshPendReady :: DrawLoopBodyCtx -> Int -> IO IntSet.IntSet
pollMeshPendReady DrawLoopBodyCtx{..} frameCount
  | not readyTexPendEnabled = pure IntSet.empty
  | not onCadence           = pure IntSet.empty
  | otherwise = do
      pend <- readIORef dlbMeshPendingRef
      if Map.null pend
        then pure IntSet.empty
        else do
          let keys  = Map.keys pend
              n     = length keys
              -- Round-robin window: rotate the start once per poll so a >cap
              -- backlog is covered over successive cadence frames (no starvation).
              start = if n <= texPendPollCap
                        then 0
                        else (frameCount `div` cadenceN) `mod` n
              batch = take texPendPollCap (drop start keys ++ keys)  -- wrap-around
          resids <- forM batch $ \u -> do
                      mh <- peekMesh dlbMeshCache u   -- residency-only probe (Maybe)
                      pure (u, isJust mh)
          let resident = [ u | (u, True) <- resids ]
          if null resident
            then pure IntSet.empty
            else do
              -- Fan the held rootLIDs of every now-resident UUID, then drop those
              -- UUID entries (they are resident — no longer a blocker to track).
              let readyLids = IntSet.unions
                                [ s | u <- resident, Just s <- [Map.lookup u pend] ]
              modifyIORef' dlbMeshPendingRef (\m -> foldr Map.delete m resident)
              pure readyLids
  where cadenceN  = readyRecomputeN
        onCadence = cadenceN <= 1
                    || frameCount `mod` cadenceN == 5 `mod` cadenceN

-- ---------------------------------------------------------------------------
-- Draw-count tally + cache update (extracted from app/OpenGirl.hs:6158-6210).
-- ---------------------------------------------------------------------------

tallyAndCacheCounts :: DrawLoopBodyCtx -> DrawLoopFrameInputs -> IO (Int, Int)
tallyAndCacheCounts DrawLoopBodyCtx{..} DrawLoopFrameInputs{..} =
  -- §4.1 count fix: retainStill (like sgWalking / cache-hit) ran NO emit, so the
  -- bump-index ptrs are 0 this frame. Read the cached committed total instead —
  -- otherwise next frame's drawCacheHit / sgWalking `(dc+sdc)>0` gates read 0 and
  -- collapse/strobe. The engine holds the retained committed set; dcArray is unused.
  -- Stage 2C (dlfRetained2C): the loop emitted only the DELTA (kept objects skip
  -- emit), so the peeked ptrs are a PARTIAL count — read the cached committed
  -- total too, for the same reason.
  -- Stage 2C-v2 (dlfRetained2Cv2): same — the membership-diff dispatcher feeds the
  -- loop only the frustum-entered delta, so the bump-index peek is partial; read
  -- the cached committed total.
  if dlfDrawCacheHit || dlfSgWalking || dlfRetainStill || dlfRetained2C || dlfRetained2Cv2
    then do
      dc  <- readIORef dlbDrawCacheCountRef
      sdc <- readIORef dlbDrawCacheSkinnedRef
      -- DRAWCACHE RE-ARM FIX (2026-07-12): the visFP fingerprint arm (:below,
      -- else branch) fires ONLY on a FULL re-dispatch frame. Since OPENGIRL_DELTA_ON_MISS
      -- went default-ON (BRICK-1, 2026-06-14), EVERY cache-MISS frame at a live
      -- crowd runs the retained2Cv2 delta lane and takes THIS `then` branch — which
      -- never re-armed dlbDrawCacheVisFPRef. So cachedVisFP FROZE at the last
      -- full-dispatch frame's value, `visFP == cachedVisFP` was permanently False,
      -- and drawCacheHit stuck at ~88-96% misses ([CACHE-DIAG] hit=False /
      -- [FBBUILD-WHY] charging the visFP conjunct). The retained-rebuild lanes
      -- (retained2Cv2/retained2C/retainStill) ALL leave the engine's committed set
      -- == a full dispatch of `visible` for THIS frame's visFP (they delta+retain),
      -- so arming cachedVisFP := dlfVisFP here is correct: next frame HITs iff the
      -- fingerprint AND every device-lost/correctness conjunct (evictDelta,
      -- nrReadyLids, pendReadyLids, uploadRebuild, mouseLook, the mod-31/resync
      -- backstops) all agree — those are UNCHANGED. On a genuine cache-HIT this is a
      -- no-op (drawCacheHit already required visFP == cachedVisFP). EXCLUDED:
      -- sgWalking — that lane pokes transforms with NO entered-object dispatch, so
      -- its committed set can LAG a changed visFP; arming it would serve a stale set
      -- (device-lost class). dlfVisFP is the SAME `visFP` binding the gate compares
      -- (OpenGirl.hs :9828 → dlfVisFP = visFP :13171), so the value is exact.
      when (dlfRetained2Cv2 || dlfRetained2C || dlfRetainStill) $
        writeIORef dlbDrawCacheVisFPRef dlfVisFP
      pure (dc, sdc)
    else do
      dc  <- peek dlfDcIdxPtr
      sdc <- peek dlfSdcIdxPtr
      when (dc >= deMaxDraws dlfDrawEmitCtx) $ do
        putStrLn $ "!!! DC-OVERFLOW dc=" ++ show dc ++ " max=" ++ show (deMaxDraws dlfDrawEmitCtx)
        hFlush stdout
      when (sdc >= deMaxSkinnedDraws dlfDrawEmitCtx) $ do
        putStrLn $ "!!! SDC-OVERFLOW sdc=" ++ show sdc ++ " max=" ++ show (deMaxSkinnedDraws dlfDrawEmitCtx)
        hFlush stdout
      writeIORef dlbDrawCacheCountRef dc
      writeIORef dlbDrawCacheSkinnedRef sdc
      -- A FULL build happened (even one with 0 + 0 legacy draws): the gates read this flag, not the counts.
      markDrawCacheBuilt
      avRecs <- readIORef dlfAngVelRecsRef
      let avMap = Map.fromListWith (++) [(lid, [i]) | (lid, i) <- avRecs]
      writeIORef dlbAngVelDcMapRef avMap
      -- Surgical angvel update on cache miss: dcArray entries patched
      -- with current matrices for angvel objects.
      unless (Map.null avMap) $ do
        forM_ (Map.toList avMap) $ \(lid, dcIndices) ->
          case Map.lookup lid dlfObjectsAngVel of
            Just so' -> case buildObjectDraw dlfObjectsAngVel so' of
              Just (mm', _, _) -> do
                let V4 (V4 r00 r01 r02 r03)
                       (V4 r10 r11 r12 r13)
                       (V4 r20 r21 r22 r23)
                       (V4 r30 r31 r32 r33) = mm'
                forM_ dcIndices $ \idx -> do
                  let fp = castPtr (deDcArray dlfDrawEmitCtx `plusPtr` (idx * 128 + 40)) :: Ptr Float
                  pokeElemOff fp 0  r00; pokeElemOff fp 1  r10
                  pokeElemOff fp 2  r20; pokeElemOff fp 3  r30
                  pokeElemOff fp 4  r01; pokeElemOff fp 5  r11
                  pokeElemOff fp 6  r21; pokeElemOff fp 7  r31
                  pokeElemOff fp 8  r02; pokeElemOff fp 9  r12
                  pokeElemOff fp 10 r22; pokeElemOff fp 11 r32
                  pokeElemOff fp 12 r03; pokeElemOff fp 13 r13
                  pokeElemOff fp 14 r23; pokeElemOff fp 15 r33
              Nothing -> pure ()
            Nothing -> pure ()
      writeIORef dlbDrawCacheVisFPRef dlfVisFP
      when dlfSgMode $ do
        writeIORef dlbSgPopulatedRef True
        writeIORef dlbSgLastGenRef dlfCurGen
      pure (dc, sdc)

-- ---------------------------------------------------------------------------
-- Local helpers
-- ---------------------------------------------------------------------------

{-# INLINE showF #-}
showF :: Float -> String
showF x = showFFloat (Just 2) x ""

-- INLINABLE (not INLINE): this ~880-LOC body, force-inlined into main, was a
-- dominant driver of the build-OOM (re-inlines into main's giant fn). Called
-- 1x/frame so forced inlining buys ~no runtime perf; INLINABLE still exposes
-- the unfolding for cross-module specialization without pasting the body into
-- main. Draw iterator, NOT the TP-critical scene-resolution path.
-- See HANDOFF-latest.md 2026-05-28 (INLINE-re-inlining root cause).
{-# INLINABLE runDrawLoopBody #-}
