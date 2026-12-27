{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
-- | Viewer.Frame.HudRender
--
-- Phase 0F Wave 10 extraction (2026-05-27) — the biggest function-driven
-- peak lever yet (~500 LOC) against the @app\/OpenGirl.hs@ main do-block
-- codegen-OOM at -O2.
--
-- == Scope of this wave
--
-- Wave 10 lifts the contiguous once-per-frame region that sits between
-- the scene-submit reuse-signal and the Ctrl+Shift+O oracle dump out of
-- the @app\/OpenGirl.hs@ main do-block. Verbatim from
-- @app\/OpenGirl.hs:5932-6440@ (post-Wave-9 line numbering), the block
-- performs, in order:
--
--   1. The two HUD material\/texture cache-lookup closures
--      (@lookupTexCached@, @getHudMat@) — pure @let@ bindings, no effects.
--   2. @pokePhase 44@ crash marker (before HUD rendering).
--   3. HUD-attachment screen-space render: apply user drag offsets +
--      edge-snap, compute the HUD fingerprint, decide the cache-hit, and
--      either submit the cached HUD draws (+ set the HUD ortho camera) on
--      a hit OR rebuild the per-object HUD draw commands from scratch
--      (mesh path + volume-cache path + throttled volume-gen path) and
--      submit them on a miss, with the settle-frame HUD debug dump.
--   4. Real-FPS 1-second sliding-window update.
--   5. F8 baseline diagnostic dump (baked-slot GPU status, attachment
--      tracking, cache stats, location PASS\/FAIL, append to
--      @baseline_snapshot.txt@).
--
-- The block ENDS at the queued @baseline_snapshot.txt@ append (the last statement of the F8 baseline
-- dump). The Ctrl+Shift+O oracle dump (@writeOracleDumpV2@) and the
-- @-- Submit GUI panels@ block onward stay in @app\/OpenGirl.hs@ main.
--
-- == /CRITICAL — DO NOT RE-INTRODUCE these bugs/
--
-- > **@pokePhase 44@ crash-diagnostic call preserved verbatim.** It is
-- > the only @pokePhase@ in the extracted range and fires at exactly the
-- > same point (after the two pure cache-lookup @let@ helpers, before the
-- > first HUD effect @readIORef hudPosOffsetsRef@). @pokePhase@ is a
-- > closure over @crashPhasePtr@ \/ @crashPhaseView@ in main; threaded in
-- > here as 'hrPokePhase'. CLAUDE.md: "DO NOT remove crashPhasePtr poke
-- > calls — they're crash diagnostics."
--
-- > **No 'forkIO' anywhere.** The HUD render + FPS update + baseline dump
-- > all run on the calling (render) thread. No new concurrency.
--
-- > **'paletteInvalidQueueRef' is NOT touched here.** This block does not
-- > reference palette state at all.
--
-- > **Visibility classifier UNTOUCHED.** This block does not call
-- > @isNonSentinel@ \/ @isBodyDetail@ \/ @isMeshHeadPart@ or any
-- > classifier predicate.
--
-- == Effect-ordering preservation (Wave-10-specific failure-mode guard)
--
-- The body is a /verbatim/ statement-for-statement copy of the original
-- do-block. The only transformation is: free variables that the block
-- read from main's scope are now 'HudRenderCtx' fields, re-aliased to
-- their original local names at the top of 'runHudRender' (the
-- 'Viewer.Frame.PanelSubmit' pattern) so the pasted body is unchanged.
-- The two pure @let@ helpers keep their original position /before/
-- @pokePhase 44@ — moving them after the poke would be a (harmless, but
-- avoided) reordering; keeping them first is bit-for-bit faithful.
--
-- == GHC INLINE discipline
--
-- 'runHudRender' carries @{-# INLINABLE #-}@ (NOT @INLINE@). Per the
-- Wave-5\/6\/7 dispatch: these coarse once-per-frame blocks are lifted
-- specifically so GHC /stops/ force-inlining them into main (the
-- build-OOM cause). @INLINABLE@ exposes the unfolding for cross-module
-- specialization without forcing the inline at the single call site.
--
module Viewer.Frame.HudRender
  ( -- * Context (all per-frame + borrowed-state inputs)
    HudRenderCtx(..)
    -- * Entry point
  , runHudRender
  ) where

import Viewer.HudVisibility (hudsHiddenRef)
import Viewer.UiHidden (uiIsHidden)
import qualified Data.Text as T
import qualified Viewer.SmallFileWriter as SFW
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek, poke, peekElemOff, pokeElemOff, sizeOf)
import Foreign.Marshal.Alloc (malloc, free)
import Foreign.Marshal.Array (withArray, allocaArray)
import Data.Bits (xor)
import Data.Int (Int64)
import Data.IORef
import Data.Word (Word8, Word16, Word32, Word64)
import Data.List (foldl')
import Control.Monad (when, unless, forM_, forM, foldM)
import Control.Exception (try, evaluate, SomeException)
import Data.Maybe (isNothing)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import qualified Data.ByteString as BS
import Numeric (showFFloat)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import Data.Time.Clock (getCurrentTime)
import Linear (V3(..), V4(..), M44)

import Renderer.Types
  ( DrawCommand(..), RenderLayer(..)
  , defaultDrawCommand
  , BufferHandle, MaterialHandle, TextureHandle, PBRVertex
  , pattern INVALID_TEXTURE, pattern INVALID_MATERIAL
  )
import Renderer.FFI
  ( rendererLookupTexture
  , rendererSubmitHudDraws, rendererSkipHudRebuild, rendererSetHudCamera
  )

import LLCommon.UUID
  ( LLUUID, uuidToString, uuidBytes, isNull, nullUUID
  , isBakedSentinel, imgTransparent, imgWhite
  )
import LLPrimitive.TextureEntry (LLTextureEntry(..), teGetFullbright)
import TransformModel (Scale(..))
import Viewer.SceneTypes (SceneObject(..), VolumeParams(..))
import Viewer.PrimGeom (llPcodeAvatar, soScale)
import Viewer.PrimMesh (FaceRange)
import Viewer.Volume (generatePrim, VolumeMesh(..))
import Viewer.Materials
  ( defaultTE
  , createTexturedMaterialWithColorUV
  , linearizeTint       -- [TINT-LINEAR]
  , createPrimBuffers   -- [PRIMTAN-CPP]
  , queueMaterialsDestroy, rememberMaterial
  )
import Viewer.MeshCache
  ( MeshCache, MeshBuffersH, lookupMeshWithSnapshot, touchMesh
  , selectLODBuffers, meshCacheStats
  )
import Viewer.TextureCache (TextureCache, textureCacheStats)
import Viewer.AnimationCache (AnimCache, animCacheStats)
import Viewer.Skeleton (attachmentIDFromState)
import Viewer.SceneFFI
  ( CSceneObject, cToSceneObject, sceneGetCount, sceneGetObject, sceneFindByUUID )
import Viewer.UdpCircuit (UdpConfig, ucRegionName, ucAgentId)
import Viewer.Frame.HudDraws (HudDraws, hudDrawsPtr, putHudDraw)
import Viewer.HudPredict (hudPredictOverlay)
import Viewer.HudMove (HudMaterialKey, hudMatSweep, hudMaterialKey, translateHudMatrix)
import Viewer.HudHit (hudLayoutIO, hudRootDeltas, hudWayOf, hudFindRootAP, hudPrimRect, showHudRect)
import Viewer.HudPlaces (hudPlacesNow, hudPlacesSettle)
import Viewer.TextureAnimPublication (textureAnimSerial, textureAnimHudMaterial, textureAnimHudBuild)

-- | [HUD-DIAG] opt-in diagnostic (OPENGIRL_HUD_DIAG=1): dump the FINAL HUD draw
-- list (lid/parent/state/resolved screen pos) whenever its object count changes.
-- Lives at the CONSUMER (this is the list the HUD pass draws) because there are
-- multiple producers (legacy/P2/Cpp/framePrep resolve variants + the SDB worker
-- bundle) — instrumenting one producer goes silent when another drives the frame
-- (2026-07-10 lesson, cost two dead legs). Verification instrument for the HUD
-- child-prim coordinate fix: children must land at DISTINCT screen positions.
{-# NOINLINE hudDiagEnabled #-}
hudDiagEnabled :: Bool
hudDiagEnabled = unsafePerformIO $ (== Just "1") <$> lookupEnv "OPENGIRL_HUD_DIAG"

{-# NOINLINE hudDiagLastCountRef #-}
hudDiagLastCountRef :: IORef Int
hudDiagLastCountRef = unsafePerformIO (newIORef (-1))

-- | [HUD-DIAG] companion: last frame's HUD lid set, to name WHICH lid vanished
-- on a count change and WHY (still in objectsRaw? scale under the 0.02 hudRes
-- filter? gone entirely?). The 2026-07-11 idle capture showed a child (same
-- rawPos every appearance) flapping in/out of the resolved list — this print
-- decides scale-flicker vs snapshot-tear without another session.
{-# NOINLINE hudDiagLastLidsRef #-}
hudDiagLastLidsRef :: IORef (Set.Set Word32)
hudDiagLastLidsRef = unsafePerformIO (newIORef Set.empty)

-- | [HUDMATS] After a rebuild was handed to the engine: materials the HUD no longer shows go back to the card's pool
-- ('hudMatSweep' says when). Only this list, the array just submitted and the moving-picture copies ('textureAnimHudBuild'
-- has dropped the old ones) name them. The card may still draw the frame before, so the engine frees them two frames later.
-- That is enough: the engine counted this frame in 'rendererPrepareFrame', on this thread, before the HUD was built.
sweepHudMaterials :: IORef (Map k MaterialHandle) -> [MaterialHandle] -> IO ()
sweepHudMaterials ref used = do
  list <- readIORef ref
  forM_ (hudMatSweep used list) $ \(keep, loose) -> do
    writeIORef ref keep
    queueMaterialsDestroy loose
    -- A HUD that changes its colours all the time is cleaned up thousands of times an hour: not a line for each.
    modifyIORef' hudSweepsRef (+ 1)
    n <- readIORef hudSweepsRef
    when (n == 1 || n `rem` 100 == 0) $
      putStrLn ("[HUDMATS] clean-up " ++ show n ++ " of the list of HUD materials: kept " ++ show (Map.size keep)
                ++ ", freed " ++ show (length loose))

{-# NOINLINE hudSweepsRef #-}
hudSweepsRef :: IORef Int
hudSweepsRef = unsafePerformIO (newIORef 0)

-- | Count of HUD faces/prims skipped at the last rebuild because their asset
-- wasn't resident yet (texture handle 0, mesh not loaded, volume gen throttled).
-- While non-zero the cache-hit gate is held open so the HUD re-renders as the
-- assets land. Replaces the old @gpuUploaded == 0@ hit-condition, which coupled
-- the HUD cache to EVERY texture upload in the scene (any streaming anywhere
-- forced a HUD rebuild; conversely it was the only signal that a HUD texture
-- had arrived). Persists across hit frames; reset at each rebuild start.
{-# NOINLINE hudPendingRef #-}
hudPendingRef :: IORef Int
hudPendingRef = unsafePerformIO (newIORef 0)

-- | [POOLFULL] Said once per session, so that slower frames can be explained: while the card has no room for a part of
-- the HUD, the HUD is built again in every frame.
sayHudWaitsForRoom :: IO ()
sayHudWaitsForRoom = do
  said <- readIORef hudRoomSaidRef
  unless said $ do
    writeIORef hudRoomSaidRef True
    putStrLn "[HUD] no room for the material of a HUD part: the HUD is built again in every frame until there is room"

{-# NOINLINE hudRoomSaidRef #-}
hudRoomSaidRef :: IORef Bool
hudRoomSaidRef = unsafePerformIO (newIORef False)

-- | Content fingerprint at the last full HUD draw-command rebuild. Position,
-- rotation, and scale are intentionally excluded: those are pose-only and can
-- patch cached DrawCommands without touching geometry/material bindings.
{-# NOINLINE hudCachedContentFPRef #-}
hudCachedContentFPRef :: IORef Word64
hudCachedContentFPRef = unsafePerformIO (newIORef 0)

-- | Pose fingerprint at the last submitted HUD draw list. This distinguishes a
-- real transform-only miss from a forced cache-generation invalidation whose
-- transform is unchanged. The latter must still take the full rebuild path
-- so newly generation-validated texture handles reach the draw commands.
{-# NOINLINE hudCachedPoseFPRef #-}
hudCachedPoseFPRef :: IORef Word64
hudCachedPoseFPRef = unsafePerformIO (newIORef 0)

-- | One owner LocalID per cached DrawCommand, in array order. This lets a
-- pose-only frame patch matrix/center/radius while preserving every structural
-- field (VB, IB, face range, material, layer) byte-for-byte.
{-# NOINLINE hudDrawOwnersRef #-}
hudDrawOwnersRef :: IORef [Word32]
hudDrawOwnersRef = unsafePerformIO (newIORef [])

-- ---------------------------------------------------------------------------
-- HudRenderCtx — all inputs to the HUD-render + FPS + baseline-dump block
-- ---------------------------------------------------------------------------

-- | Bundle of every input the extracted block reads. Built fresh each
-- frame in @app\/OpenGirl.hs@ main.
--
-- All 'IORef' / 'Ptr' / cache / state fields are /borrowed/ — the caller
-- retains ownership. 'runHudRender' allocates and frees nothing of its
-- own (the @hudDcIdxPtr@ malloc\/free pair inside the cache-miss branch
-- is per-frame-local and balanced, exactly as in the original).
data HudRenderCtx = HudRenderCtx
  { -- == Crash diagnostic. NEVER REMOVE.
    -- | @pokePhase@ closure over @crashPhasePtr@ in main; called with
    -- @44@ (before HUD rendering), same position as original.
    hrPokePhase           :: !(Int -> IO ())

    -- == HUD cache IORefs.
  , hrHudTexCacheRef      :: !(IORef (Map LLUUID TextureHandle))
  , hrHudMatCacheRef      :: !(IORef (Map HudMaterialKey MaterialHandle))
  , hrHudPosOffsetsRef    :: !(IORef (Map Word8 (Float, Float)))
  , hrHudCacheGenRef      :: !(IORef Word64)
  , hrHudCacheCountRef    :: !(IORef Int)

    -- == Volume cache (shared with the scene draw loop).
  , hrVolCacheRef         :: !(IORef (Map VolumeParams (BufferHandle, BufferHandle, Word32, [FaceRange])))
  , hrVolGenCountRef      :: !(IORef Int)

    -- == Mesh LRU touch set (shared with the scene draw loop).
  , hrVisibleThisFrameRef :: !(IORef (Set.Set LLUUID))

    -- == Real-FPS sliding window state.
  , hrRealFpsWinStartRef  :: !(IORef Int64)
  , hrRealFpsWinFrameRef  :: !(IORef Int)
  , hrFpsRef              :: !(IORef Float)

    -- == F8 baseline dump trigger + scene-graph palette cache (read for count).
  , hrBaselineDumpRef     :: !(IORef Bool)
  , hrSgPaletteIdCacheRef :: !(IORef (Map (MeshBuffersH, LLUUID) Word32))

    -- == Borrowed cache handles + UDP config.
  , hrMeshCache           :: !MeshCache
  , hrTexCache            :: !TextureCache
  , hrAnimCache           :: !AnimCache
  , hrUdpCfg              :: !UdpConfig

    -- == GUI logging closure (defined in main as @guiLogInfo guiState@).
  , hrLogConsoleInfo      :: !(String -> IO ())

    -- == The HUD's draw commands (they stay from frame to frame).
  , hrHudDraws            :: !HudDraws

    -- == Per-frame snapshots + scene maps.
  , hrMeshSnapshot        :: !(Map LLUUID MeshBuffersH)
  , hrObjectsRaw          :: !(Map Word32 SceneObject)
    -- | HUD objects this frame, @(SceneObject, modelMatrix, worldCenter, worldRadius)@.
  , hrHudResolved         :: ![(SceneObject, M44 Float, (Float, Float, Float), Float)]

    -- == Per-frame scalars + flags.
  , hrWinW                :: !Word32
  , hrWinH                :: !Word32
  , hrGpuUploaded         :: !Word32
  , hrSettleNow           :: !Bool
  , hrNow                 :: !Int64
  , hrFrameCount          :: !Int
  , hrFreq                :: !Int64
  , hrDrawCount           :: !Int
  , hrSkinnedDrawCount    :: !Int
  }

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Run the HUD-attachment screen-space render block + real-FPS update +
-- F8 baseline diagnostic dump. Verbatim from @app\/OpenGirl.hs:5932-6440@.
--
-- Returns the four HUD-fingerprint\/cache values that
-- @app\/OpenGirl.hs@ main feeds into the downstream
-- 'Viewer.Frame.PerfTrace.PerfTraceFrameInputs' record (fields
-- @pfiHudFP@ \/ @pfiCachedHudFP@ \/ @pfiCachedHudDC@ \/ @pfiHudCacheHit@):
--
--   * @hudFP@        — this frame's HUD content fingerprint.
--   * @cachedHudFP@  — the fingerprint at the last HUD rebuild.
--   * @cachedHudDC@  — the HUD draw-command count at the last rebuild.
--   * @hudCacheHit@  — whether the cached HUD draws were reused this frame.
--
-- These are bound inside the block and read by main /after/ the cut, so
-- they are threaded out in a tuple (the typecheck's not-in-scope errors
-- in main confirmed exactly this set, no more, no less).
runHudRender
  :: HudRenderCtx
  -> IO (Word64, Word64, Int, Bool)
runHudRender HudRenderCtx{..} = do
  -- Re-alias every Ctx field back to the original local name used in the
  -- pasted-verbatim body (Viewer.Frame.PanelSubmit pattern). This keeps
  -- the extracted statements byte-identical to app/OpenGirl.hs.
  let pokePhase           = hrPokePhase
      hudTexCacheRef      = hrHudTexCacheRef
      hudMatCacheRef      = hrHudMatCacheRef
      hudPosOffsetsRef    = hrHudPosOffsetsRef
      hudCacheGenRef      = hrHudCacheGenRef
      hudCacheCountRef    = hrHudCacheCountRef
      volCacheRef         = hrVolCacheRef
      volGenCountRef      = hrVolGenCountRef
      visibleThisFrameRef = hrVisibleThisFrameRef
      realFpsWinStartRef  = hrRealFpsWinStartRef
      realFpsWinFrameRef  = hrRealFpsWinFrameRef
      fpsRef              = hrFpsRef
      baselineDumpRef     = hrBaselineDumpRef
      sgPaletteIdCacheRef = hrSgPaletteIdCacheRef
      meshCache           = hrMeshCache
      texCache            = hrTexCache
      animCache           = hrAnimCache
      udpCfg              = hrUdpCfg
      logConsoleInfo      = hrLogConsoleInfo
      hudDraws            = hrHudDraws
      meshSnapshot        = hrMeshSnapshot
      objectsRaw          = hrObjectsRaw
      hudResolved         = hrHudResolved
      winW                = hrWinW
      winH                = hrWinH
      settleNow           = hrSettleNow
      now                 = hrNow
      frameCount          = hrFrameCount
      freq                = hrFreq
      drawCount           = hrDrawCount
      skinnedDrawCount    = hrSkinnedDrawCount

  -- === HUD ATTACHMENT RENDERING ===
  -- Resolve UUID -> handle on every HUD *content rebuild*. Exact-cache and
  -- pose-only frames never enter this closure, so the steady-state cost remains
  -- zero. Serving the old Map value here was unsafe: texture eviction/re-fit can
  -- replace a generation-validated handle while the UUID stays the same; a drag
  -- then rebuilt a material against that dead handle.
  let lookupTexCached texUUID = do
        h <- BS.useAsCString (uuidBytes texUUID) $ \uuidPtr ->
               rendererLookupTexture (castPtr uuidPtr)
        if h /= 0
          then modifyIORef' hudTexCacheRef (Map.insert texUUID h)
          else modifyIORef' hudTexCacheRef (Map.delete texUUID)
        pure h
  hudMatsUsedRef <- newIORef ([] :: [MaterialHandle])   -- [HUDMATS] the numbers this rebuild draws with
  let getHudMat texH te = do
        -- [TINT-LINEAR] the HUD pass writes the sRGB swapchain and samples _SRGB
        -- texels, so the sRGB-authored tint is decoded too (alpha untouched).
        let faceColor = linearizeTint (teColorR te, teColorG te, teColorB te, teColorA te)
            key = hudMaterialKey texH te
        cache <- readIORef hudMatCacheRef
        num <- case Map.lookup key cache of
          Just mh -> pure mh
          Nothing -> do
            mh <- createTexturedMaterialWithColorUV texH faceColor te
            -- [POOLFULL] none (the card's pool of materials is full): the HUD is not finished, like one that waits for
            -- a texture, so it is built again in the next frame until there is room.
            when (mh == INVALID_MATERIAL) $ modifyIORef' hudPendingRef (+ 1)
            when (mh == INVALID_MATERIAL) sayHudWaitsForRoom
            rememberMaterial hudMatCacheRef key mh
            pure mh
        modifyIORef' hudMatsUsedRef (num :)
        pure num

  pokePhase 44  -- before HUD rendering
  -- === HUD ATTACHMENT RENDERING (cached) ===
  -- Every HUD at the corner of its attachment point, plus the user's drags
  -- 2026-09-13 (ultra-review PR#1 finding): the snap boundaries used to hardcode
  -- the 1.5x geometry while the StatsBar/Toolbar strips scale with the UI scale
  -- (#10), so at scale >1x HUDs snapped INTO the taller bars. Read the engine's
  -- current UI scale (source of truth) and mirror Panels.stripHeight exactly:
  -- StatsBar = ceil(24 * 1.5 * uiScale) px at the top, Toolbar = ceil(23 * 1.5 *
  -- uiScale) px at the bottom (Panels.hs: SetWindowSizeAlways .. (stripHeight 24
  -- uiScale) / barH = stripHeight 23 uiScale at wH - barH).
  -- 2026-09-13 (owner, Discord 13:42): the top of the screen is the MENU BAR plus the
  -- stats strip, not the strip alone -- the morning fix measured only the strip, so at
  -- scale >1x the boundary sat too low and HUDs could snap up BEHIND the bar. The stats
  -- bar is placed at SetWindowPosAlways 0 workAreaTop (Panels.hs renderStatsBar), so its
  -- bottom edge is workAreaTop + stripHeight 24. The snap gap scales with the UI scale so
  -- a HUD keeps the same ratio distance from the bar at every scale.
  --
  -- 2026-09-13 (HUD hit-test fix): the layout, the root-snap deltas and the
  -- root-walk now live in Viewer.HudHit, and the click hit-test calls the SAME
  -- functions. Placement is unchanged — it is the pick paths that had drifted
  -- (their own copy of this arithmetic still assumed a 1.5x GUI scale). Edge-snap
  -- is a LINKSET-level decision, NOT per-prim (2026-07-10 yeuph: a HUD's child
  -- prims — sub-menus — were each snapping to the screen edge on their OWN
  -- position, detaching from the parent and landing in the corner behind it): the
  -- total screen delta is computed ONCE per root prim, keyed by its local id, and
  -- every prim of the linkset rides that same delta.
  hudLay <- hudLayoutIO (fromIntegral winW) (fromIntegral winH)
  unless (null hudResolved) $ hudPlacesSettle hudLay objectsRaw hudResolved hudPosOffsetsRef
  hudOffsets <- hudPlacesNow hudLay objectsRaw hudResolved hudPosOffsetsRef
  let rootDeltaMap = hudRootDeltas hudLay hudOffsets objectsRaw hudResolved
      hudResolved0 = map (\(so, mm, (wcx, wcy, wcz), wr) ->
          let (ddx, ddy) = hudWayOf rootDeltaMap objectsRaw so
              mm' = translateHudMatrix (ddx, ddy) mm
          in (so, mm', (wcx + ddx, wcy + ddy, wcz), wr)
        ) hudResolved
  -- CLICK-FLIP PREDICTION overlay (Viewer.HudPredict, yeuph §7.4): patch each
  -- predicted (lid,face) TE (and its per-face texture id) into the frame's HUD
  -- list ABOVE the teSig/hudFP fold so a prediction changes hudFP and re-renders
  -- the SAME frame the tap happened.  The fold and the draw loop must see the
  -- IDENTICAL patched objects — patch once, here.  Empty overlay = zero cost.
  predictOverlay <- hudPredictOverlay
  hudsHidden <- (||) <$> readIORef hudsHiddenRef <*> uiIsHidden   -- [UIHIDDEN] the HUDs go with the rest
  let hudResolved'
        | hudsHidden = []                       -- hide-all-HUDs toggle (F9 / status bar)
        | Map.null predictOverlay = hudResolved0
        | otherwise = map patchPred hudResolved0
      patchPred (so, mm, wc, wr) =
        let lid = soLocalID so
            hasAny = any (\fi -> Map.member (lid, fi) predictOverlay)
                         [0 .. length (soFaceData so) - 1]
        in if not hasAny then (so, mm, wc, wr)
           else let faces' = [ maybe te id (Map.lookup (lid, fi) predictOverlay)
                             | (fi, te) <- zip [0 ..] (soFaceData so) ]
                    texs'  = [ case Map.lookup (lid, fi) predictOverlay of
                                 Just pte | not (isNull (teID pte)) -> teID pte
                                 _ -> t
                             | (fi, t) <- zip [0 ..] (soTextureIDs so) ]
                in (so { soFaceData = faces', soTextureIDs = texs' }, mm, wc, wr)
  when hudDiagEnabled $ do
    lastN <- readIORef hudDiagLastCountRef
    when (length hudResolved' /= lastN) $ do
      writeIORef hudDiagLastCountRef (length hudResolved')
      putStrLn $ "[HUD-DIAG] hud draw list count " ++ show lastN ++ " -> " ++ show (length hudResolved')
      forM_ hudResolved' $ \(so, mm2, (wcx, wcy, wcz), _wr2) -> do
        let Scale (V3 dsx dsy dsz) = soScale so
        -- ap + client-pixel rect (post-delta: hudResolved' already carries the
        -- linkset delta): lets a leg aim a click at a given HUD (lane B 10-01).
        putStrLn $ "[HUD-DIAG]  lid=" ++ show (soLocalID so)
                ++ " ap=" ++ show (hudFindRootAP objectsRaw so)
                ++ " rect=" ++ showHudRect (hudPrimRect hudLay (0, 0) mm2 (wcx, wcy, wcz)) ++ "px"
                ++ " parent=" ++ show (soParentID so)
                ++ " state=" ++ show (soState so)
                ++ " scale=(" ++ show dsx ++ "," ++ show dsy ++ "," ++ show dsz ++ ")"
                ++ " rawPos=(" ++ show (soPosX so) ++ "," ++ show (soPosY so) ++ "," ++ show (soPosZ so) ++ ")"
                ++ " -> screen=(" ++ show wcx ++ "," ++ show wcy ++ "," ++ show wcz ++ ")"
      -- Drop-reason line for every lid that left the list since the previous
      -- change: says whether the prim is still in the scene snapshot and what
      -- its scale is (the hudRes filter drops max-scale < 0.02), so churn can
      -- be attributed to scale-flicker vs snapshot-tear vs genuine removal.
      lastLids <- readIORef hudDiagLastLidsRef
      let curLids = Set.fromList [ soLocalID so | (so, _, _, _) <- hudResolved' ]
      forM_ (Set.toList (lastLids `Set.difference` curLids)) $ \lidGone ->
        case Map.lookup lidGone objectsRaw of
          Just so' ->
            let Scale (V3 gx gy gz) = soScale so'
            in putStrLn $ "[HUD-DIAG]  DROPPED lid=" ++ show lidGone
                       ++ " still-in-objects scale=(" ++ show gx ++ "," ++ show gy ++ "," ++ show gz ++ ")"
                       ++ " state=" ++ show (soState so') ++ " parent=" ++ show (soParentID so')
          Nothing ->
            putStrLn $ "[HUD-DIAG]  DROPPED lid=" ++ show lidGone ++ " GONE-from-objects"
      writeIORef hudDiagLastLidsRef curLids
  -- [HUD-TE] record-state dump (diag-gated): the colors/textures the render
  -- thread BELIEVES each HUD face has — every 150 frames + on every rebuild.
  -- Decides yeuph's "button colors don't change" upstream-vs-downstream: a
  -- click that changes a button server-side but leaves these lines at the OLD
  -- rgba = stale scene snapshot/parse (upstream); NEW rgba here with a stale
  -- screen = draw/material path (downstream).
  let dumpHudTE tag =
        forM_ hudResolved' $ \(so, _, _, _) ->
          -- ALL faces (2026-07-11: the click-flip TE changes live on faces 4+ —
          -- the old take-4 dump hid exactly the bytes that were changing).
          putStrLn $ "[HUD-TE] " ++ tag ++ " lid=" ++ show (soLocalID so)
            ++ concat
                 [ " f" ++ show i ++ "=rgba(" ++ show (teColorR te) ++ ","
                   ++ show (teColorG te) ++ "," ++ show (teColorB te) ++ ","
                   ++ show (teColorA te) ++ ")tex=" ++ take 8 (uuidToString tex)
                   -- UV transform (2026-07-11 side-menu rotate/squish diag):
                   ++ "rot=" ++ show (teRotation te)
                   ++ "sc=(" ++ show (teScaleS te) ++ "," ++ show (teScaleT te) ++ ")"
                   ++ "off=(" ++ show (teOffsetS te) ++ "," ++ show (teOffsetT te) ++ ")"
                 | (i, te) <- zip [0 :: Int ..] (soFaceData so)
                 , let tex = if i < length (soTextureIDs so)
                               then soTextureIDs so !! i else nullUUID ]
  when (hudDiagEnabled && frameCount `mod` 150 == 0 && not (null hudResolved')) $
    dumpHudTE ("f" ++ show frameCount)
  -- Cache HUD draw commands: skip rebuild when HUD content and
  -- GPU texture uploads unchanged. Uses object-count fingerprint
  -- (HUD objects change via ObjectUpdate which changes hudResolved).
  -- hudDraws retains the previous frame's draw commands in place.
  --
  -- 2026-07-10 (yeuph verdict): a HUD button's texture/alpha swap (llSetTexture
  -- red->green, llSetAlpha to show a sub-panel) arrives as an ObjectUpdate that
  -- changes soTextureIDs / face TE but NOT the lid or count — and if the swapped-to
  -- texture is already resident (gpuUploaded==0), the OLD fingerprint stayed equal
  -- so the cache never rebuilt: the button's colour changed ~3s late (next mod-31
  -- refresh) and could stick for 15-20s. Fold each HUD prim's texture UUIDs + face
  -- colour/alpha into the fingerprint so ANY script-driven visual change busts the
  -- cache and re-renders the SAME frame. (Face TE drives the sub-menu show/hide too.)
  -- [TEXANIM] a HUD prim's texture animation starting, changing or stopping rebuilds the draws (the faces
  -- switch between base material and per-face animated copy); the per-frame motion itself needs no rebuild.
  hudAnimFP <- foldM (\a (so', _, _, _) -> (\s -> a * 1099511628211 `xor` s) <$> textureAnimSerial (soLocalID so'))
                     (0 :: Word64) hudResolved'
  let uHash u = BS.foldl' (\a w -> a * 33 + fromIntegral w) (5381 :: Word64)
                          (uuidBytes u)
      teSig so' =
        let -- Order matters: a multi-face HUD can churn texture slots while
            -- retaining the same UUID multiset. The old XOR-only fold aliased
            -- every permutation and could retain the wrong face bindings.
            texH = foldl' (\a u -> a * 1099511628211 `xor` uHash u)
                          1469598103934665603 (soTextureIDs so')
            q x   = fromIntegral (round (x * 255) :: Int) :: Word64
            -- 2026-07-11: fold UV offset/scale/rotation + glow too — atlas-based
            -- HUD buttons flip green↔red via llOffsetTexture (the wire TE changes
            -- ONLY the offsets), and a fingerprint of colors+texIDs alone serves
            -- the stale cached draws forever ("delivery fixed, still no visual
            -- change" class).  getHudMat already keys materials on these fields;
            -- the fingerprint must see everything the material key sees.
            qk x  = fromIntegral (round (x * 1000) :: Int) :: Word64
            colH  = foldl' (\a te -> a * 1099511628211
                              `xor` (q (teColorA te) * 131 + q (teColorR te) * 137
                                   + q (teColorG te) * 139 + q (teColorB te) * 149
                                   + qk (teOffsetS te) * 151 + qk (teOffsetT te) * 157
                                   + qk (teScaleS te) * 163 + qk (teScaleT te) * 167
                                   + qk (teRotation te) * 173 + qk (teGlow te) * 179
                                   + (if teGetFullbright te then 181 else 0)))
                           0 (soFaceData so')
        in texH `xor` (colH * 2246822519)
      -- Content and pose have separate fingerprints. Shape/mesh/face changes
      -- rebuild the draw list; resolved matrices and bounds can patch its pose
      -- fields without recreating geometry, materials, or texture bindings.
      structureSig so' =
        let vp = soVolume so'
            mix a v = a * 1099511628211 `xor` fromIntegral v
            vpVals = [ fromIntegral (vpPathCurve vp), fromIntegral (vpProfileCurve vp)
                     , fromIntegral (vpPathBegin vp), fromIntegral (vpPathEnd vp)
                     , fromIntegral (vpPathScaleX vp), fromIntegral (vpPathScaleY vp)
                     , vpPathShearX vp, vpPathShearY vp, vpPathTwist vp
                     , vpPathTwistBegin vp, vpPathRadiusOffset vp
                     , vpPathTaperX vp, vpPathTaperY vp
                     , fromIntegral (vpPathRevolutions vp), vpPathSkew vp
                     , fromIntegral (vpProfileBegin vp), fromIntegral (vpProfileEnd vp)
                     , fromIntegral (vpProfileHollow vp) ] :: [Int]
            volH = foldl' mix 1469598103934665603 vpVals
            meshH = maybe 0 uHash (soMeshID so')
        in volH `xor` meshH `xor` fromIntegral (soPCode so') * 40503
             `xor` fromIntegral (length (soTextureIDs so')) * 32452843
             `xor` fromIntegral (length (soFaceData so')) * 49979687
      poseSig mm (wcx, wcy, wcz) wr =
        let qp v = fromIntegral (round (v * 4096) :: Int) :: Word64
            V4 r0 r1 r2 r3 = mm
            V4 m00 m01 m02 m03 = r0
            V4 m10 m11 m12 m13 = r1
            V4 m20 m21 m22 m23 = r2
            V4 m30 m31 m32 m33 = r3
            vals = [m00,m01,m02,m03,m10,m11,m12,m13
                   ,m20,m21,m22,m23,m30,m31,m32,m33
                   ,wcx,wcy,wcz,wr]
        in foldl' (\a v -> a * 1099511628211 `xor` qp v)
                  1469598103934665603 vals
      hudOffsetFP = fromIntegral (Map.size hudOffsets) * 1099511628211 :: Word64
      contentFP = foldl' (\acc (so',_,_,_) ->
        acc * 1099511628211
            `xor` (fromIntegral (soLocalID so') * 2654435761)
            `xor` (teSig so' * 40503)
            `xor` structureSig so'
        ) ((fromIntegral (length hudResolved') :: Word64) `xor` hudAnimFP) hudResolved'
      poseFP = foldl' (\acc (so',mm',wc',wr') ->
        acc * 1099511628211
            `xor` fromIntegral (soLocalID so') * 2654435761
            `xor` poseSig mm' wc' wr'
        ) hudOffsetFP hudResolved'
      hudFP = contentFP `xor` (poseFP * 2246822519)
  cachedHudFP  <- readIORef hudCacheGenRef  -- reused as fingerprint ref
  cachedHudDC  <- readIORef hudCacheCountRef
  cachedContentFP <- readIORef hudCachedContentFPRef
  cachedPoseFP <- readIORef hudCachedPoseFPRef
  cachedOwners <- readIORef hudDrawOwnersRef
  -- Impostor semantics (2026-07-11, yeuph dispatch): the cached HUD draws stay
  -- live until the fingerprint says the HUD itself changed (membership, TE,
  -- shape/mesh/face data) OR a prior rebuild left assets pending. Pose-only
  -- changes (position/rotation/scale/drag offset) patch cached draw poses below.
  -- (hudPendingRef > 0: texture handle 0 / mesh not loaded / volume throttled —
  -- keep rebuilding until everything resident, then freeze). The old gate also
  -- required gpuUploaded == 0, coupling the HUD cache to every texture upload
  -- anywhere in the scene; measured 2026-07-11 (an idle region): that coupling was
  -- the only per-frame miss driver left after the FP fixes, and dropping it costs
  -- nothing because HUD-relevant uploads are exactly the hudPendingRef cases.
  pendingLast <- readIORef hudPendingRef
  let exactHudHit = pendingLast == 0
                 && hudFP == cachedHudFP
                 && cachedHudDC > 0
      poseByLid = Map.fromList
        [ (soLocalID so', (mm', wc', wr'))
        | (so', mm', wc', wr') <- hudResolved' ]
      posePatchReady = not exactHudHit
                    && pendingLast == 0
                    && contentFP == cachedContentFP
                    && poseFP /= cachedPoseFP
                    && cachedHudDC > 0
                    && length cachedOwners == cachedHudDC
                    && all (`Map.member` poseByLid) cachedOwners
      hudCacheHit = exactHudHit || posePatchReady

  -- Cache hit: submit cached draws (engine needs data if secondary
  -- not yet recorded for this frame index) + signal reuse
  when hudCacheHit $ do
    -- Pose-only changes patch only pose fields. Geometry, face ranges,
    -- materials, texture slots, UV transforms, and render layers stay exactly
    -- as they were in the last content rebuild.
    hudDcArray <- hudDrawsPtr hudDraws
    when posePatchReady $ do
      forM_ (zip [0 :: Int ..] cachedOwners) $ \(i, lid) ->
        case Map.lookup lid poseByLid of
          Nothing -> pure ()  -- excluded by posePatchReady's all-member gate
          Just (mm', wc', wr') -> do
            dc <- peekElemOff hudDcArray i
            let dc' = dc
                  { dcModelMatrix = mm'
                  , dcWorldCenter = wc'
                  , dcWorldRadius = wr'
                  }
            pokeElemOff hudDcArray i dc'
      writeIORef hudCacheGenRef hudFP
      writeIORef hudCachedPoseFPRef poseFP
    rendererSubmitHudDraws hudDcArray (fromIntegral cachedHudDC)
    when exactHudHit rendererSkipHudRebuild
    let hudDepth = 2.0 :: Float
        aspect = fromIntegral winW / max 1.0 (fromIntegral winH) :: Float
        hudView = [1,0,0,0, 0,1,0,0, 0,0,1,0, 0,0,hudDepth,1] :: [Float]
        l = -0.5 * aspect; r = 0.5 * aspect
        b' = -0.5 :: Float; t' = 0.5 :: Float
        n' = 0.0 :: Float; f' = hudDepth
        hudProj = [ 2/(r-l), 0, 0, 0
                  , 0, -(2/(t'-b')), 0, 0
                  , 0, 0, -1/(f'-n'), 0
                  , -(r+l)/(r-l), (t'+b')/(t'-b'), f'/(f'-n'), 1 ] :: [Float]
    withArray hudView $ \vp ->
      withArray hudProj $ \pp ->
      -- allocaArray 3, NOT alloca: posPtr is a Ptr Float and we poke indices
      -- 0/1/2 (12 bytes). A bare `alloca` sizes for ONE Float (4 bytes), so the
      -- index-1/2 pokes overran the pinned ByteArray# by 8 bytes every frame —
      -- writing -2.0f (0xC0000000) into adjacent GHC heap. (crash-hunt 2026-07-19)
      allocaArray 3 $ \posPtr -> do
        pokeElemOff posPtr 0 (0 :: Float)
        pokeElemOff posPtr 1 (0 :: Float)
        pokeElemOff posPtr 2 (-hudDepth)
        rendererSetHudCamera vp pp posPtr

  -- Cache miss: build HUD draws from scratch
  when (not hudCacheHit && not (null hudResolved')) $ do
    writeIORef hudPendingRef 0  -- re-counted below; >0 keeps the hit-gate open
    when hudDiagEnabled $ dumpHudTE "rebuild"
    hudDcIdxPtr <- malloc :: IO (Ptr Int)
    poke hudDcIdxPtr (0 :: Int)
    hudOwnersRevRef <- newIORef ([] :: [Word32])
    textureAnimHudBuild False   -- [TEXANIM] copies looked up below belong to this rebuild

    -- Iterate HUD objects and build draw commands
    let meshSnapshot' = meshSnapshot
    forM_ hudResolved' $ \(so, mm, (wcx,wcy,wcz), wr) -> do
      when (soPCode so /= llPcodeAvatar) $ do
        -- Session-43 TAM α-deep S3 (α): per-object lookupMesh fallback for
        -- CEWarm UUIDs (absent from CEReady-only snapshot).
        meshBufs <- case soMeshID so of
          Just mid -> lookupMeshWithSnapshot meshCache meshSnapshot' mid
          Nothing  -> pure Nothing
        case meshBufs of
          Just h -> do
            -- Phase B LRU: HUD-mesh touch (same as scene path).
            forM_ (soMeshID so) $ \mid_ -> do
              touchMesh meshCache mid_
              modifyIORef' visibleThisFrameRef (Set.insert mid_)
            -- Variant B Option 1: fetch HUD draw buffers + ranges
            -- via single select_lod(0,0) call.
            (vb, ib, _totalIdx, faceRanges) <- selectLODBuffers 0 0 h
            -- Emit per-face draw commands for mesh
            let texIDs = soTextureIDs so
                texFaces = soFaceData so
            forM_ (zip [0::Int ..] faceRanges) $ \(fi, (startIdx, idxCount)) -> do
              let alphaHidden = if fi < length texFaces
                    then teColorA (texFaces !! fi) < 0.01
                    else False
                  texHidden = if fi < length texIDs
                    then texIDs !! fi == imgTransparent
                    else False
              when (not alphaHidden && not texHidden) $ do
                let texUUID = if fi < length texIDs then texIDs !! fi else nullUUID
                    te = if fi < length texFaces then texFaces !! fi else defaultTE
                    faceAlpha = teColorA te
                    faceColor = (teColorR te, teColorG te, teColorB te, faceAlpha)
                texH0 <- if isNull texUUID then pure 0
                         else lookupTexCached texUUID
                -- Non-resident face texture: DON'T blank the face (pre-fix a
                -- script llSetTexture swap made the whole HUD vanish while the
                -- new textures streamed — yeuph 2026-07-11: "first click makes
                -- it disappear; other viewers don't"). Fall back to the blank
                -- white texture tinted with the face color (button HUDs are
                -- mostly color tints, so the placeholder is near-correct and
                -- clickable). Still pending → rebuilds retry until resident.
                texH <- if texH0 /= 0 || isNull texUUID then pure texH0 else do
                  modifyIORef' hudPendingRef (+1)
                  lookupTexCached imgWhite
                when (texH /= 0) $ do
                  mat <- getHudMat texH te >>= textureAnimHudMaterial (soLocalID so) (soFullID so) fi
                  hidx <- peek hudDcIdxPtr
                  putHudDraw hudDraws hidx $ defaultDrawCommand
                    { dcVertexBuffer = vb
                    , dcIndexBuffer  = ib
                    , dcFirstIndex   = fromIntegral startIdx
                    , dcIndexCount   = fromIntegral idxCount
                    , dcMaterial     = mat
                    , dcModelMatrix  = mm
                    , dcWorldCenter  = (wcx, wcy, wcz)
                    , dcWorldRadius  = wr
                    , dcRenderLayer  = if faceAlpha < 0.99 then RenderTransparent else RenderOpaque
                    }
                  modifyIORef' hudOwnersRevRef (soLocalID so :)
                  poke hudDcIdxPtr (hidx + 1)
          -- [OVOID-FIX 2026-05-24] HUD mirror — see scene draw loop above.
          -- Mesh-asset HUD object whose mesh hasn't loaded: skip placeholder,
          -- but hold the cache gate open so the prim appears the frame its mesh
          -- lands (pre-fix nothing busted the cache on mesh arrival — the prim
          -- stayed invisible until an unrelated TE/count change).
          Nothing -> if not (isNothing (soMeshID so))
           then modifyIORef' hudPendingRef (+1)  -- mesh asset not loaded yet
           else do
            -- Non-mesh HUD object: try volume mesh (prim geometry)
            let volParams = soVolume so
                texIDs = soTextureIDs so
                texFaces = soFaceData so
            volEntry <- Map.lookup volParams <$> readIORef volCacheRef
            case volEntry of
              Just (volVB, volIB, volIdxCount, volFaces) -> do
                -- Per-face draws with texture lookup (same as mesh path)
                let faces = if null volFaces then [(0, fromIntegral volIdxCount)] else map (\(s,c) -> (s, c)) volFaces
                forM_ (zip [0::Int ..] faces) $ \(fi, (startIdx, idxCount)) -> do
                  let alphaHidden = if fi < length texFaces
                        then teColorA (texFaces !! fi) < 0.01
                        else False
                      texHidden = if fi < length texIDs
                        then texIDs !! fi == imgTransparent
                        else False
                  when (not alphaHidden && not texHidden) $ do
                    let texUUID = if fi < length texIDs then texIDs !! fi else nullUUID
                        te = if fi < length texFaces then texFaces !! fi else defaultTE
                        faceAlpha = teColorA te
                        faceColor = (teColorR te, teColorG te, teColorB te, faceAlpha)
                    texH0 <- if isNull texUUID then pure 0
                             else lookupTexCached texUUID
                    texH <- if texH0 /= 0 || isNull texUUID then pure texH0 else do
                      modifyIORef' hudPendingRef (+1)
                      lookupTexCached imgWhite  -- no-blink placeholder (see mesh path)
                    when (texH /= 0) $ do
                      mat <- getHudMat texH te >>= textureAnimHudMaterial (soLocalID so) (soFullID so) fi
                      hidx <- peek hudDcIdxPtr
                      putHudDraw hudDraws hidx $ defaultDrawCommand
                        { dcVertexBuffer = volVB
                        , dcIndexBuffer  = volIB
                        , dcFirstIndex   = fromIntegral startIdx
                        , dcIndexCount   = fromIntegral idxCount
                        , dcMaterial     = mat
                        , dcModelMatrix  = mm
                        , dcWorldCenter  = (wcx, wcy, wcz)
                        , dcWorldRadius  = wr
                        , dcRenderLayer  = if faceAlpha < 0.99 then RenderTransparent else RenderOpaque
                        }
                      modifyIORef' hudOwnersRevRef (soLocalID so :)
                      poke hudDcIdxPtr (hidx + 1)
              Nothing -> do
                -- Generate volume mesh for this HUD prim (throttled)
                let vp = volParams
                volGens' <- readIORef volGenCountRef
                when (volGens' >= 2) $
                  modifyIORef' hudPendingRef (+1)  -- gen throttled this frame; retry next
                when (volGens' < 2) $ do
                 modifyIORef' volGenCountRef (+1)
                 result <- try $ do
                  let mesh = generatePrim vp
                      vs = vmVertices mesh
                      is = vmIndices mesh
                      fr = vmFaceRanges mesh
                  _ <- evaluate (length vs)
                  _ <- evaluate (length is)
                  return (vs, is, fr, vmCapRange mesh)
                 case (result :: Either SomeException ([PBRVertex],[Word16],[(Int,Int)],(Int,Int))) of
                  Left _ex -> pure ()  -- generation failed, skip
                  Right (vs, is, fr, capR) -> do
                    let nv = length vs
                        ni = length is
                        maxIdx = if null is then 0 else fromIntegral (maximum is) :: Int
                    when (nv > 0 && ni > 0 && maxIdx < nv) $ do
                      -- [PRIMTAN-CPP] tangents filled in C++ at buffer creation (Materials.hs)
                      (vb', ib') <- createPrimBuffers vs is capR
                      let ic' = fromIntegral ni
                      writeIORef volCacheRef . Map.insert vp (vb', ib', ic', fr) =<< readIORef volCacheRef
                      -- Emit draws with texture lookup
                      let faces' = if null fr then [(0, fromIntegral ic')] else fr
                      forM_ (zip [0::Int ..] faces') $ \(fi, (startIdx, idxCount)) -> do
                        let alphaHidden = if fi < length texFaces
                              then teColorA (texFaces !! fi) < 0.01
                              else False
                            texHidden = if fi < length texIDs
                              then texIDs !! fi == imgTransparent
                              else False
                        when (not alphaHidden && not texHidden) $ do
                          let texUUID = if fi < length texIDs then texIDs !! fi else nullUUID
                              te = if fi < length texFaces then texFaces !! fi else defaultTE
                              faceAlpha = teColorA te
                              faceColor = (teColorR te, teColorG te, teColorB te, faceAlpha)
                          texH0 <- if isNull texUUID then pure 0
                                   else lookupTexCached texUUID
                          texH <- if texH0 /= 0 || isNull texUUID then pure texH0 else do
                            modifyIORef' hudPendingRef (+1)
                            lookupTexCached imgWhite  -- no-blink placeholder (see mesh path)
                          when (texH /= 0) $ do
                            mat <- getHudMat texH te >>= textureAnimHudMaterial (soLocalID so) (soFullID so) fi
                            hidx <- peek hudDcIdxPtr
                            putHudDraw hudDraws hidx $ defaultDrawCommand
                              { dcVertexBuffer = vb'
                              , dcIndexBuffer  = ib'
                              , dcFirstIndex   = fromIntegral startIdx
                              , dcIndexCount   = fromIntegral idxCount
                              , dcMaterial     = mat
                              , dcModelMatrix  = mm
                              , dcWorldCenter  = (wcx, wcy, wcz)
                              , dcWorldRadius  = wr
                              , dcRenderLayer  = if faceAlpha < 0.99 then RenderTransparent else RenderOpaque
                              }
                            modifyIORef' hudOwnersRevRef (soLocalID so :)
                            poke hudDcIdxPtr (hidx + 1)

    hudDrawCount <- peek hudDcIdxPtr
    free hudDcIdxPtr
    textureAnimHudBuild True    -- [TEXANIM] retire HUD copies the rebuilt array no longer names
    -- Update HUD cache state
    ownersRev <- readIORef hudOwnersRevRef
    writeIORef hudDrawOwnersRef (reverse ownersRev)
    writeIORef hudCachedContentFPRef contentFP
    writeIORef hudCachedPoseFPRef poseFP
    writeIORef hudCacheGenRef hudFP
    writeIORef hudCacheCountRef hudDrawCount
    when (hudDrawCount > 0) $ do
      -- Submit HUD draw commands
      hudDcArray <- hudDrawsPtr hudDraws
      rendererSubmitHudDraws hudDcArray (fromIntegral hudDrawCount)
      sweepHudMaterials hudMatCacheRef =<< readIORef hudMatsUsedRef

      -- Compute HUD orthographic camera
      -- HUD objects are in SL attachment space: X=depth, Y=left/right, Z=up/down
      -- Camera at SL (+hudDepth, 0, 0) looking toward origin
      -- In engine coords: camera at (0, 0, -hudDepth) looking toward +Z
      let hudDepth = 2.0 :: Float  -- sufficient for most HUDs
          aspect = fromIntegral winW / max 1.0 (fromIntegral winH) :: Float
          -- View matrix: lookAt(eye=(0,0,-hudDepth), target=(0,0,0), up=(0,1,0))
          -- This is a simple translation: identity rotation, translate by (0,0,hudDepth)
          hudView = [ 1, 0, 0, 0
                    , 0, 1, 0, 0
                    , 0, 0, 1, 0
                    , 0, 0, hudDepth, 1 ] :: [Float]
          -- Orthographic projection (Vulkan: Y-flip, reversed-Z)
          l = -0.5 * aspect
          r =  0.5 * aspect
          b = -0.5 :: Float
          t =  0.5 :: Float
          n =  0.0 :: Float
          f =  hudDepth
          -- Reversed-Z ortho: z=n → ndc=1, z=f → ndc=0
          -- M[2][2] = -1/(f-n), M[3][2] = f/(f-n)
          hudProj = [ 2/(r-l),       0,              0, 0
                    , 0,       -(2/(t-b)),           0, 0   -- Y-flip
                    , 0,             0,    -1/(f-n),   0   -- reversed-Z
                    , -(r+l)/(r-l), (t+b)/(t-b), f/(f-n), 1 ] :: [Float]
          hudCamPos = (0, 0, -hudDepth) :: (Float, Float, Float)

      withArray hudView $ \vp ->
        withArray hudProj $ \pp ->
        -- allocaArray 3, NOT alloca (see cache-hit path above): 3 Ptr Float
        -- pokes = 12 bytes; bare alloca sized 4 → 8-byte OOB of -2.0f per frame.
        allocaArray 3 $ \posPtr -> do
          let (px, py, pz) = hudCamPos
          pokeElemOff posPtr 0 px
          pokeElemOff posPtr 1 py
          pokeElemOff posPtr 2 pz
          rendererSetHudCamera vp pp posPtr

      when (settleNow) $ do
        logConsoleInfo $ "[HUD] " ++ show hudDrawCount ++ " draws, " ++ show (length hudResolved') ++ " objs"
        forM_ (take 5 hudResolved') $ \(so, _mm, _wc, _wr) -> do
          let ap = attachmentIDFromState (soState so)
              Scale (V3 sx sy sz) = soScale so
              texIDs' = soTextureIDs so
              texFaces' = soFaceData so
              nFaces = length texFaces'
              nTex = length texIDs'
          volHit <- Map.member (soVolume so) <$> readIORef volCacheRef
          volFR <- case Map.lookup (soVolume so) <$> readIORef volCacheRef of
                     _ -> do vc <- readIORef volCacheRef
                             case Map.lookup (soVolume so) vc of
                               Just (_, _, _, fr) -> pure (length fr)
                               Nothing -> pure 0
          logConsoleInfo $ "  AP=" ++ show ap ++ " s=(" ++ show sx ++ "," ++ show sy ++ "," ++ show sz ++ ") nTex=" ++ show nTex ++ " nFaces=" ++ show nFaces ++ " vol=" ++ show volHit ++ " volFR=" ++ show volFR
          -- Per-face TE detail for first 4 faces
          forM_ (take 4 (zip [0::Int ..] texFaces')) $ \(fi, te) -> do
            let texID = if fi < nTex then texIDs' !! fi else nullUUID
            logConsoleInfo $ "    f" ++ show fi ++ " a=" ++ show (teColorA te) ++ " sS=" ++ show (teScaleS te) ++ " sT=" ++ show (teScaleT te) ++ " oS=" ++ show (teOffsetS te) ++ " oT=" ++ show (teOffsetT te) ++ " tex=" ++ take 8 (uuidToString texID)


  -- Update FPS using a 1-second sliding wall-clock window
  -- (Session-36 Item 1: replaces clamped `1.0/dtClamped`
  -- which capped at 10 fps under heavy load).
  winStart <- readIORef realFpsWinStartRef
  if winStart == 0
    then do
      writeIORef realFpsWinStartRef now
      writeIORef realFpsWinFrameRef frameCount
    else do
      let elapsedTicks = now - winStart
      when (elapsedTicks >= freq) $ do
        winFrame <- readIORef realFpsWinFrameRef
        let elapsedSec = fromIntegral elapsedTicks
                       / fromIntegral freq :: Float
            framesDelta = frameCount - winFrame
            realFps = if elapsedSec > 0
              then fromIntegral framesDelta / elapsedSec
              else 0.0
        writeIORef fpsRef realFps
        writeIORef realFpsWinStartRef now
        writeIORef realFpsWinFrameRef frameCount
  curFps <- readIORef fpsRef

  -- F8 baseline diagnostic dump
  dumpRequested <- readIORef baselineDumpRef
  when dumpRequested $ do
    writeIORef baselineDumpRef False
    now' <- getCurrentTime
    regionName' <- readIORef (ucRegionName udpCfg)
    cppObjCount' <- sceneGetCount
    palCnt' <- Map.size <$> readIORef sgPaletteIdCacheRef
    let line1 = "[BASELINE] " ++ regionName' ++ " | objects=" ++ show cppObjCount'
          ++ " dc=" ++ show drawCount ++ " sdc=" ++ show skinnedDrawCount
          ++ " palettes=" ++ show palCnt' ++ " fps=" ++ showFFloat (Just 1) curFps ""
    putStrLn line1
    let myAgentId = ucAgentId udpCfg
    lid <- sceneFindByUUID myAgentId
    (bakedLines, _gpuBakedCount) <- if lid == 0
      then do
        putStrLn "[BASELINE] self-avatar not in scene graph"
        return (["[BASELINE] self-avatar not in scene graph"], 0)
      else do
        mObj <- sceneGetObject lid
        case mObj of
          Nothing -> do
            putStrLn "[BASELINE] sceneGetObject returned Nothing"
            return (["[BASELINE] sceneGetObject returned Nothing"], 0)
          Just cso -> do
            let so = cToSceneObject cso
                texIds = soTextureIDs so
                nTex = length texIds
                bakedSlots = [(8,"head"),(9,"upper"),(10,"lower"),(11,"eyes")
                             ,(19,"skirt"),(20,"hair")
                             ,(40,"larm"),(41,"lleg"),(42,"aux1"),(43,"aux2"),(44,"aux3")]
            statuses <- forM bakedSlots $ \(idx, name) ->
              if idx >= nTex
                then return ("slot " ++ show idx ++ " (" ++ name ++ "): INVALID", False)
                else do
                  let uuid = texIds !! idx
                  if isNull uuid || isBakedSentinel uuid
                    then return ("slot " ++ show idx ++ " (" ++ name ++ "): INVALID(" ++ take 8 (uuidToString uuid) ++ ")", False)
                    else do
                      texH <- BS.useAsCString (uuidBytes uuid) $ \uuidPtr ->
                        rendererLookupTexture (castPtr uuidPtr)
                      if texH /= INVALID_TEXTURE
                        then return ("slot " ++ show idx ++ " (" ++ name ++ "): VALID", True)
                        else return ("slot " ++ show idx ++ " (" ++ name ++ "): INVALID(" ++ take 8 (uuidToString uuid) ++ ")", False)
            let gpuCount = length (filter snd statuses)
                slotLines = map (\(s, _) -> "[BASELINE] " ++ s) statuses
                l3 = "[BASELINE] GPU baked: " ++ show gpuCount ++ "/11 VALID"
            mapM_ putStrLn slotLines
            putStrLn l3
            return (slotLines ++ [l3], gpuCount)
    -- Attachment tracking (v3 AgentName 2026-04-04 — includes fullID, attach point, child count)
    (attLines, _totalAttCount, totalMeshCount) <- if lid == 0
      then return ([], 0, 0)
      else do
        let roots = filter (\o -> soParentID o == lid && soLocalID o /= lid) (Map.elems objectsRaw)
            rootIDs = Set.fromList (map soLocalID roots)
            children = filter (\o -> Set.member (soParentID o) rootIDs) (Map.elems objectsRaw)
            allAtts = roots ++ children
            meshCount = length [() | o <- allAtts, Just _ <- [soMeshID o]]
            childCountFor rid = length (filter (\o -> soParentID o == rid) children)
        let l0 = "[BASELINE] attachments: " ++ show (length allAtts) ++ " objects (" ++ show (length roots) ++ " roots + " ++ show (length children) ++ " children)"
        putStrLn l0
        details <- forM (zip [1::Int ..] allAtts) $ \(i, att) -> do
          let meshStr = case soMeshID att of
                Just u  -> take 8 (uuidToString u)
                Nothing -> "none"
              texIds' = soTextureIDs att
              nTex = length texIds'
              isRoot = soParentID att == lid
              attPt = if isRoot then attachmentIDFromState (soState att) else 0
              childCnt = if isRoot then childCountFor (soLocalID att) else 0
          gpuOk <- forM texIds' $ \uuid ->
            if isNull uuid then return False
            else do
              texH <- BS.useAsCString (uuidBytes uuid) $ \uuidPtr ->
                rendererLookupTexture (castPtr uuidPtr)
              return (texH /= INVALID_TEXTURE)
          let texOnGpu = length (filter id gpuOk)
              line = "[BASELINE] att#" ++ show i
                    ++ ": uuid=" ++ take 8 (uuidToString (soFullID att))
                    ++ " obj=" ++ show (soLocalID att)
                    ++ " parent=" ++ show (soParentID att)
                    ++ (if isRoot then " ap=" ++ show attPt ++ " children=" ++ show childCnt else " (child)")
                    ++ " mesh=" ++ meshStr
                    ++ " tex=" ++ show texOnGpu ++ "/" ++ show nTex
          putStrLn line
          return (line, texOnGpu, nTex)
        let totalGpu = sum [g | (_, g, _) <- details]
            totalTex = sum [t | (_, _, t) <- details]
            summLine = "[BASELINE] attachment summary: " ++ show meshCount ++ "/" ++ show (length allAtts)
                      ++ " meshes loaded, " ++ show totalGpu ++ "/" ++ show totalTex ++ " textures on GPU"
        putStrLn summLine
        return (l0 : [l | (l, _, _) <- details] ++ [summLine], length allAtts, meshCount)

    -- Texture/mesh/anim cache stats
    (texDec, texFail, texDl) <- textureCacheStats texCache
    (mshDec, mshFail, mshDl, _) <- meshCacheStats meshCache
    (animDec, animFail, animDl) <- animCacheStats animCache
    let cacheLines =
          [ "[BASELINE] tex: " ++ show texDec ++ " decoded, " ++ show texFail ++ " failed, " ++ show texDl ++ " downloading"
          , "[BASELINE] mesh: " ++ show mshDec ++ " decoded, " ++ show mshFail ++ " failed, " ++ show mshDl ++ " downloading"
          , "[BASELINE] anim: " ++ show animDec ++ " decoded, " ++ show animFail ++ " failed, " ++ show animDl ++ " downloading"
          ]
    mapM_ putStrLn cacheLines
    -- (The per-location PASS/FAIL table that stood here keyed on two private regions'
    -- names and had no reader; dropped 2026-12-14, PASS 2.)

    hFlush stdout
    -- Append to persistent log file. [SMALLFILE-WRITER] 2026-11-05: ONE queued append (F8 / AutoTP / shelter run this
    -- on hs-render); the same lines, text mode, locale encoding, as before.
    SFW.swAppend "baseline_snapshot.txt" SFW.EncLocale $ T.pack $ concatMap (++ "\n") $
      [ "--- " ++ show now' ++ " ---", line1 ] ++ bakedLines ++ attLines ++ cacheLines ++ [""]

  pure (hudFP, cachedHudFP, cachedHudDC, hudCacheHit)
-- INLINABLE (not INLINE): ~485-LOC body, 1x/frame; force-inlining into main was
-- a build-OOM driver, ~no perf benefit. HUD/diagnostic, not TP-scene-resolve.
{-# INLINABLE runHudRender #-}
