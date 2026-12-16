{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE BangPatterns #-}
-- | Viewer.Frame.ViewerStateInit
--
-- Phase 0F extraction (2026-05-28) — lift a self-contained cluster of
-- per-session state-ref initializations out of the @app\/OpenGirl.hs@ main
-- do-block. The ~6700-line @main@ do-block OOMs at @-O2@ codegen on
-- memory-constrained machines; lifting coarse once-per-session init blocks
-- out of @main@ and marking them @{-# INLINABLE #-}@ lets GHC decline to
-- re-inline the large bodies back into @main@, which is the build-OOM cause.
--
-- == Scope of this extraction
--
-- This module lifts the state-ref init cluster that begins with the
-- @-- Per-avatar visual param distortions (shape sliders)@ comment
-- (@avatarDistortionsRef@) and ends with @animatedAvatarSetRef@. It is a
-- VERBATIM relocation: every comment, env read, putStrLn, the auto-TP @let@
-- block, and the tour-plan loading @case@ are preserved byte-for-byte. The
-- only change is wrapping the resulting 35 bindings into the 'ViewerStateA'
-- record returned to @main@.
--
-- The env-var temporaries and pure intermediate @let@s (@autoTPEnv@,
-- @autoTPMaxEnv@, @autoTPIntervalEnv@, @autoTPOn@, @autoTPMaxVal@,
-- @autoTPIntervalVal@, @tourJsonEnv@, @tourOutDirEnv@, @tourPlanInit@) remain
-- LOCAL bindings inside 'initViewerStateA' — they are NOT record fields.
module Viewer.Frame.ViewerStateInit
  ( ViewerStateA(..)
  , initViewerStateA
  , ViewerStateB(..)
  , initViewerStateB
  , applySavedGraphicsPreferences
  , ViewerStateC(..)
  , initViewerStateC
  ) where

import Data.IORef
import Text.Read (readMaybe)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Foreign.Ptr (Ptr)
import Linear (M44)
import Data.Int (Int32, Int64)
import Data.Word (Word8, Word32, Word64)
import Data.Time.Clock (getCurrentTime, UTCTime)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import Control.Monad (when, unless)
import qualified Data.Vector as V
import qualified Data.Text as T
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AKey
import qualified Data.Aeson.KeyMap as KM
import Control.Exception (try, SomeException)
import qualified Viewer.DevRoot as DevRoot
import LLCommon.UUID (LLUUID)
import Viewer.MeshCache (MeshBuffersH)
import Viewer.Skinning.PaletteEngine (PalEntry)  -- Stage B
import Viewer.VisualParams (AvatarDistortions)
import Viewer.AnimationState (AvatarAnimState)
import Viewer.AnimationCache (AnimCache, newAnimCache)
import Viewer.HttpThrottle (HttpThrottle)
import Viewer.HudLock (hudLoadLocks)
import Viewer.HudMove (decodeHudPositions)
import Renderer.FFI (rendererSetSSAOEnabled, rendererSetSSAOQuality,
                     rendererSetShadowQuality, rendererGetShadowQuality, rendererSetShadowsOff)
import qualified Viewer.ReplayDriver as ReplayDriver
import Viewer.Camera (CameraState(..), InputState, defaultInput, slToEnginePos, cameraFramingLine)
import Viewer.CameraWall (CamWallState(..), initialCamWallState, cameraWallStartup, cameraWallConfigStamp)
import Viewer.GraphicsPrefs (graphicsPrefsStartup, graphicsConfigStamp)
import Viewer.Win32 (HINSTANCE, HCURSOR, getModuleHandle, loadCursor, queryPerformanceFrequency)
import Viewer.Config (ViewerConfig, vcCamera, vcGraphics, vcPrivacy, PrivacyConfig(pcRlv), CrashConsent(..), firstRunConsentEnv, loadConfigJSON)
import Viewer.ConfigOwner (configOwnerStartup)
import Viewer.UdpCircuit (UdpConfig, ucAttachCache)
import Viewer.AvatarAttachmentCache (newAttachmentCache)
import Viewer.RLVState (RLVStateData(rlvEnabled), newRLVStateData)
import Viewer.Voice (VoiceManager, newVoiceManager)
import Viewer.GUI.AreaSearch (AreaSearchState, newAreaSearchState)
import Viewer.GUI.AvatarEditor (AvatarEditorState, newAvatarEditorState)
import Viewer.GUI.PanelState
  ( GUIState, newGUIState, guiSetOurAgentId, loadPreferences
  , loadIMHistory
  , gsSkyPreset, gsDrawDistance, gsSSAOEnabled, gsSSAOQuality
  , camWallKnobsRef, camWallConfigStampRef
  , gfxKnobsRef, gfxConfigStampRef
  , gsShadowQuality, gsShadowsOff, shadowTierTexels, shadowTexelsToTier
  , gsRTShadowsEnabled, gsRTReflectionsEnabled, gsUpscaleEnabled
  , gsChatMessages, gsIMSessions, gsEllie
  , gsCamDefaults
  , gsWorldSoundMuted, gsParcelMusicMuted, soundMutedByDefault
  )
import Viewer.CameraDefaults (cdAngle, cdDistance, followPitchForViewAngle)
import Viewer.Ellie (initializeEllieProvider)
-- AUTO-TP PLAN (lane-HPSCENE 2026-11-29): startup destination-list check.
import Viewer.Frame.AutoTP (autoTPReportPlan)

-- ================================================================
-- β residue picture-delivery tour entry extraction
-- ================================================================

-- | Pull {uuid, hausdorff, centroid:[x,y,z]} out of a single Aeson Value.
-- Used at startup to decode OPENGIRL_SCREENSHOT_TOUR_JSON into a tour plan.
extractTourEntry :: Aeson.Value -> [(String, Double, (Float, Float, Float))] -> [(String, Double, (Float, Float, Float))]
extractTourEntry v acc = case v of
  Aeson.Object o ->
    case ( KM.lookup (AKey.fromString "uuid") o
         , KM.lookup (AKey.fromString "hausdorff") o
         , KM.lookup (AKey.fromString "centroid") o
         ) of
      (Just (Aeson.String u), Just (Aeson.Number h), Just (Aeson.Array cArr))
        | V.length cArr == 3
        , Aeson.Number nx <- cArr V.! 0
        , Aeson.Number ny <- cArr V.! 1
        , Aeson.Number nz <- cArr V.! 2
        -> (T.unpack u, realToFrac h, (realToFrac nx, realToFrac ny, realToFrac nz)) : acc
      _ -> acc
  _ -> acc

-- | Per-session state refs initialized once in @main@, lifted verbatim out of
-- the main do-block. Field types are derived from the inline @:: Type@
-- annotations at the original binding sites in @app\/OpenGirl.hs@.
data ViewerStateA = ViewerStateA
  { avatarDistortionsRef      :: IORef (Map.Map LLUUID AvatarDistortions)
  , avatarWorldMatsBufRef     :: IORef (Map.Map LLUUID (Ptr Float))
  , perMeshPaletteCache       :: IORef (Map.Map (MeshBuffersH, LLUUID) PalEntry)
    -- OPENGIRL_GPU_SKIN_SPLIT: per-avatar restW-only palette + per-mesh invBind159
    -- (+ cached paired skeleton globalIdxs). Off-heap; restW freed at the per-avatar
    -- lifecycle sites, invBind cleared at TP-clear. See app/OpenGirl.hs.
  , avatarRestWPaletteRef     :: IORef (Map.Map LLUUID (Ptr Float))
  , meshInvBindRef            :: IORef (Map.Map LLUUID (Ptr Float, [Int]))
  , paletteInvalidQueueRef    :: IORef [LLUUID]
  , dedupRemovalQueueRef      :: IORef [Word32]
  , tpClearPalettesRef        :: IORef Bool
  , tpClearGpuCachesRef       :: IORef Bool
  , tpTexSkipRef              :: IORef Int
  , tpDiagCountdownRef        :: IORef Int
  , tpCompletedTimeRef        :: IORef (Maybe UTCTime)
  , tpPostFiredRef            :: IORef (Set.Set String)
    -- Post-TP movement-nudge (2026-06-17) — see app/OpenGirl.hs [TP-NUDGE].
  , tpRegionPeakRef           :: IORef Int
    -- ^ Running max of sceneGetCount in the CURRENT region. Persists across the
    --   loading screen (frame loop paused) so at TP-completion it still holds the
    --   SOURCE region's peak; snapshotted into tpPrevPeakRef then reset to 0.
  , tpPrevPeakRef             :: IORef Int
    -- ^ Snapshot of the prior region's peak object count, taken at TP-completion.
    --   (Kept for logging; the partial-delivery FLOOR uses tpPeaksByRegionRef.)
  , tpPeaksByRegionRef        :: IORef (Map.Map Word64 Int)
    -- ^ regionHandle → peak sceneGetCount observed THIS session. 2026-08-02:
    --   the partial-delivery floor used the SOURCE region's peak, so arriving
    --   at a sparse region from a dense one false-alarmed every time (spaceship
    --   skybox at 323 objects judged against FSI's 10549). The floor now
    --   compares a region only against ITS OWN prior peak — no history, no alarm.
  , tpNudgeActiveRef          :: IORef Bool
    -- ^ True while a bounded post-TP nudge burst is oscillating ucNudgeYaw.
  , tpNudgeStartRef           :: IORef (Maybe UTCTime)
    -- ^ Start time of the active nudge burst (drives the bounded ~5s window).
  , tpNudgeCyclesRef          :: IORef Int
    -- ^ Count of nudge bursts fired for the current TP (cap to avoid compounding).
  , tpDestPosRef              :: IORef (Maybe (Float, Float, Float))
  , loginTimeRef              :: IORef (Maybe UTCTime)
  , loginSnapshotFiredRef     :: IORef Bool
  , autoTPEnabledRef          :: IORef Bool
  , autoTPCountRef            :: IORef Int
  , autoTPMaxRef              :: IORef Int
  , autoTPLastTimeRef         :: IORef (Maybe UTCTime)
  , tourPlanRef               :: IORef [(String, Double, (Float, Float, Float))]
  , tourFrameCountRef         :: IORef Int
  , tourActiveRef             :: IORef Bool
  , tourOutDirRef             :: IORef String
  , tourLogRef                :: IORef [(String, Double, String, Int, String)]
  , deferredDestroyRef        :: IORef [(Int, IO ())]
  , mcAtlasFullSeenRef        :: IORef Word64
  , mcEvictionCumRef          :: IORef Word64
  , mcLastEvictFrameRef       :: IORef Word64
  , mcLastReconcileFrameRef   :: IORef Word64
  , mcLastReconcileTimeRef    :: IORef UTCTime
  , visibleThisFrameRef       :: IORef (Set.Set LLUUID)
  , visibleHistoryRef         :: IORef (Seq.Seq (Set.Set LLUUID))
  , shoulderAnimCache         :: IORef (Map.Map (MeshBuffersH, LLUUID) [(Int, M44 Float)])
  , animCache                 :: AnimCache
  , avatarAnimStateRef        :: IORef (Map.Map LLUUID AvatarAnimState)
  , animatedAvatarSetRef      :: IORef (Set.Set LLUUID)
  }

-- | Initialize the per-session state refs. Lifted verbatim out of the
-- @app\/OpenGirl.hs@ main do-block (the @-- Per-avatar visual param
-- distortions (shape sliders)@ cluster through @animatedAvatarSetRef@).
{-# INLINABLE initViewerStateA #-}
initViewerStateA :: HttpThrottle -> IO ViewerStateA
initViewerStateA httpThrottle = do
          -- Per-avatar visual param distortions (shape sliders)
          avatarDistortionsRef <- newIORef (Map.empty :: Map.Map LLUUID AvatarDistortions)
          -- Per-avatar off-heap world matrices: LLUUID → Ptr Float (numBones * 16 floats, row-major)
          -- Allocated once per avatar, reused across frames. Invisible to GC.
          avatarWorldMatsBufRef <- newIORef (Map.empty :: Map.Map LLUUID (Ptr Float))
          -- Per-avatar bone palette cache: (meshHandle, avatarUUID) → PalEntry.
          -- Ptr-first key order — palMs lever #1, see PaletteEngineCtx in PaletteEngine.hs.
          perMeshPaletteCache <- newIORef (Map.empty :: Map.Map (MeshBuffersH, LLUUID) PalEntry)
          -- OPENGIRL_GPU_SKIN_SPLIT: per-avatar restW-only palette + per-mesh invBind159
          -- (with cached paired globalIdxs). Off-heap; freed render-thread-only.
          avatarRestWPaletteRef <- newIORef (Map.empty :: Map.Map LLUUID (Ptr Float))
          meshInvBindRef <- newIORef (Map.empty :: Map.Map LLUUID (Ptr Float, [Int]))
          -- Queue of avatar UUIDs whose palettes need invalidation (written by UDP, consumed by render)
          paletteInvalidQueueRef <- newIORef ([] :: [LLUUID])
          -- Queue of localIDs for deferred sceneRemove (dedup appends, render thread drains at frame start)
          dedupRemovalQueueRef <- newIORef ([] :: [Word32])
          -- Flag: TP thread signals render thread to free ALL palette buffers (render-thread-only freeing)
          tpClearPalettesRef <- newIORef False
          -- Flag: TP thread signals render thread to free ALL GPU caches (mesh, texture, material)
          tpClearGpuCachesRef <- newIORef False
          -- Skip texture GPU uploads for N frames after TP (engine mip gen crashes on stale queue)
          tpTexSkipRef <- newIORef (0 :: Int)
          tpDiagCountdownRef <- newIORef (0 :: Int)  -- fires skinned visibility diagnostic N frames after TP
          tpCompletedTimeRef <- newIORef (Nothing :: Maybe UTCTime)
          tpPostFiredRef <- newIORef (Set.empty :: Set.Set String)
          -- Post-TP movement-nudge state (2026-06-17) — see app/OpenGirl.hs [TP-NUDGE].
          tpRegionPeakRef <- newIORef (0 :: Int)
          tpPrevPeakRef <- newIORef (0 :: Int)
          tpPeaksByRegionRef <- newIORef (Map.empty :: Map.Map Word64 Int)
          tpNudgeActiveRef <- newIORef False
          tpNudgeStartRef <- newIORef (Nothing :: Maybe UTCTime)
          tpNudgeCyclesRef <- newIORef (0 :: Int)
          -- TP destination coordinates — stored at request time, consumed by TeleportHandler Phase 2
          tpDestPosRef <- newIORef (Nothing :: Maybe (Float, Float, Float))
          loginTimeRef <- getCurrentTime >>= newIORef . Just :: IO (IORef (Maybe UTCTime))
          loginSnapshotFiredRef <- newIORef False
          -- Audio cooldown removed — worker is a separate process, no crash risk.
          -- Auto-TP stress test: cycles OPENGIRL_AUTO_TP_DESTS (REQUIRED since
          -- 2026-11-29; no list = no TP, there is no fallback region).
          -- FPS-independent — works even at 1 FPS.
          -- OPENGIRL_AUTO_TP=1 to enable, OPENGIRL_AUTO_TP_MAX=N,
          -- OPENGIRL_AUTO_TP_INTERVAL=S, and optional account-safety cadence
          -- OPENGIRL_AUTO_TP_JITTER=SEED:MIN:MAX.
          autoTPEnv <- lookupEnv "OPENGIRL_AUTO_TP"
          autoTPMaxEnv <- lookupEnv "OPENGIRL_AUTO_TP_MAX"
          autoTPIntervalEnv <- lookupEnv "OPENGIRL_AUTO_TP_INTERVAL"
          autoTPJitterEnv <- lookupEnv "OPENGIRL_AUTO_TP_JITTER"
          let autoTPOn = autoTPEnv == Just "1"  -- disabled by default, set =1 to enable
              -- env-var hardening: readMaybe, not bare `read` — a non-numeric
              -- OPENGIRL_AUTO_TP_MAX / _INTERVAL otherwise threw "no parse" and aborted
              -- startup (same fix as the OpenGirl.hs autoTPIntervalVal local read).
              autoTPMaxVal = maybe 5 id (autoTPMaxEnv >>= readMaybe) :: Int
              autoTPIntervalVal = maybe 160.0 id (autoTPIntervalEnv >>= readMaybe) :: Double
          -- AUTO-TP PLAN (lane-HPSCENE 2026-11-29, Envy card): one startup line
          -- BEFORE any TP: "[AUTO-TP] PLAN dests=N max=M [i]=h:x:y:z ... order=..."
          -- or "[AUTO-TP] DISABLED — <reason>" (unset / empty / any bad entry),
          -- and then the harness stays off.
          autoTPPlanOK <- if autoTPOn then autoTPReportPlan autoTPMaxVal else pure False
          when autoTPPlanOK $ putStrLn $ "[AUTO-TP] Enabled (" ++ show autoTPMaxVal
            ++ " TPs, " ++ show autoTPIntervalVal ++ "s fallback interval, jitter="
            ++ maybe "off" id autoTPJitterEnv
            ++ "). Set OPENGIRL_AUTO_TP=0 to disable."
          autoTPEnabledRef <- newIORef autoTPPlanOK
          autoTPCountRef <- newIORef (0 :: Int)  -- total TPs completed
          autoTPMaxRef <- newIORef autoTPMaxVal
          autoTPLastTimeRef <- newIORef (Nothing :: Maybe UTCTime)  -- wall-clock of last auto-TP or process start
          -- β residue picture-delivery tour-mode: OPENGIRL_SCREENSHOT_TOUR_JSON
          -- points at a JSON file [{uuid, hausdorff, centroid:[x,y,z]}, ...]; on
          -- scene-settle BG visits each entry, locks camera at centroid, waits
          -- 30 frames, captures PPM to OPENGIRL_SCREENSHOT_TOUR_OUT/bg_<UUID>.ppm,
          -- and exits after the last entry.
          tourJsonEnv  <- lookupEnv "OPENGIRL_SCREENSHOT_TOUR_JSON"
          tourOutDirEnv <- lookupEnv "OPENGIRL_SCREENSHOT_TOUR_OUT"
          tourPlanInit <- case tourJsonEnv of
            Just p -> do
              eRes <- try (LBS.readFile p) :: IO (Either SomeException LBS.ByteString)
              case eRes of
                Left e -> do putStrLn ("[TOUR] read error: " ++ show e); pure []
                Right bs -> case Aeson.eitherDecode bs :: Either String [Aeson.Value] of
                  Left e   -> do putStrLn ("[TOUR] parse error: " ++ e); pure []
                  Right vs -> pure (foldr extractTourEntry [] vs)
            Nothing -> pure []
          unless (null tourPlanInit) $ putStrLn ("[TOUR] " ++ show (length tourPlanInit) ++ " entries loaded; out-dir=" ++ show tourOutDirEnv)
          tourPlanRef       <- newIORef tourPlanInit
          tourFrameCountRef <- newIORef (0 :: Int)
          tourActiveRef     <- newIORef False
          tourDevRoot       <- DevRoot.getDevRoot
          tourOutDirRef     <- newIORef (maybe (tourDevRoot ++ "/tour") id tourOutDirEnv)
          -- Tour log: capture entries with frame + nonzero outcome for sidecar JSON.
          tourLogRef        <- newIORef ([] :: [(String, Double, String, Int, String)])  -- (uuid, hausdorff, ppm_path, frame, status)
          -- Deferred GPU resource destruction queue: [(frameToDestroy, IO action)]
          deferredDestroyRef <- newIORef ([] :: [(Int, IO ())])
          -- Phase B LRU: last-seen value of engine atlas-fullness counter.
          -- Each render frame compares 'rendererGetAtlasFullCount' against this;
          -- on increase, evicts oldest CEReady entries from the mesh cache.
          mcAtlasFullSeenRef <- newIORef (0 :: Word64)
          -- Phase C iter-1a: cumulative eviction count across Tier 1/2/3
          -- triggers. Incremented inside each eviction-trigger block by
          -- `length releases`. Read at the replay-mode trajectory sample
          -- site for [TRAJECTORY] JSONL emit. Word64 to match other engine-
          -- side cumulative counters. Deterministic across N=2 given
          -- sync-replay-processing (single-IORef-modify on main thread).
          mcEvictionCumRef <- newIORef (0 :: Word64)
          -- Session-30 V1: last frame any eviction tier (1 preemptive / 2 reactive)
          -- fired. Tier 1 cooldown gate uses (frame - lastEvict) >= 30 to prevent
          -- double-eviction over-shrink when both tiers would fire close together.
          mcLastEvictFrameRef <- newIORef (0 :: Word64)
          -- Session-44 a3 Path B (periodic reconciliation): trigger window
          -- max(120-frames, 2-sec-wall) per A/'s refinement #1. At low-fps
          -- regimes (FSI DD=128 ~3-5 fps), 120-frame gate alone over-stretches
          -- to 24-40 sec wall — wall-time fallback fires sooner. At 60 fps the
          -- 120-frame gate fires first (at ~2 sec). Implements OR semantics
          -- ("first-to-trigger") via two refs cleared on every reconcile.
          mcLastReconcileFrameRef <- newIORef (0 :: Word64)
          mcLastReconcileTimeRef  <- getCurrentTime >>= newIORef
          -- Phase B LRU refinement: per-frame visibility set populated by
          -- render-iter (touchMesh sites) and consumed by evictOldest as a
          -- protect-list. Lifecycle: populated during frame N's render-iter,
          -- read at frame N+1's start-of-frame eviction trigger, then reset.
          -- Correlates strongly with frame N+1 visibles; combined with the
          -- 60-frame min-age gate this gives defense-in-depth against the
          -- evict-currently-visible-mesh failure mode.
          visibleThisFrameRef <- newIORef (Set.empty :: Set.Set LLUUID)
          -- Phase C iter-1b Candidate D (per C/ dispatch 2026-05-11
          -- 1503364922191642685): visibility-history rolling K-frame window
          -- layered on Cand-A V2.0-BYPASS revert. Protect-set is union of
          -- last K=30 frames' visSets (~5s at 6 fps cold-load; ~0.5s at
          -- 60 fps steady-state). Bounds the camera-rotation-evict-then-
          -- reload "ghosting" failure mode without giving up Cand-A's
          -- always-honor-protect-set discipline.
          visibleHistoryRef <- newIORef (Seq.empty :: Seq.Seq (Set.Set LLUUID))
          -- Per palette key: [(globalIdx, invBind)] for shoulder subtree joints
          shoulderAnimCache <- newIORef (Map.empty :: Map.Map (MeshBuffersH, LLUUID) [(Int, M44 Float)])
          -- Animation cache + per-avatar animation state
          animCache <- newAnimCache httpThrottle
          avatarAnimStateRef <- newIORef (Map.empty :: Map.Map LLUUID AvatarAnimState)
          -- Set of avatars with active animations (updated each frame, read by palette builder)
          animatedAvatarSetRef <- newIORef (Set.empty :: Set.Set LLUUID)
          pure ViewerStateA{..}

-- ================================================================
-- Setup-B: GUI state + agent-module state init
-- ================================================================
--
-- Lifted verbatim out of @app\/OpenGirl.hs@ main do-block (the
-- @-- GUI state@ / @guiState <- newGUIState@ cluster through
-- @viewerConfig <- newIORef cfg0@). The only change from the original
-- is line 847 @guiSetOurAgentId guiState (uuidToString (scAgentId sc))@
-- becomes @guiSetOurAgentId guiState ourAgentIdStr@ — the agent-id String
-- is now passed as the first parameter (the @sc@ SimConnection is not in
-- scope inside this module).
--
-- @attachCache@ stays a LOCAL binding (it is allocated here and written
-- into @ucAttachCache udpCfg@ here); main recovers the SAME instance by
-- reading it back from @udpCfg@ — see the escapee note in @main@.
-- The pure/IO temporaries @mdd@, @d@, @dd@, @ssaoOn@, @ssaoQ@, @prevChat@,
-- @prevIM@, @cfg0@, @attachCache@ remain LOCAL — they are NOT record fields.

-- | GUI + agent-module per-session state, lifted verbatim out of @main@.
data ViewerStateB = ViewerStateB
  { guiState          :: GUIState
  , areaSearchState   :: AreaSearchState
  , rlvStateData      :: RLVStateData
  , voiceManager      :: VoiceManager
  , avatarEditorState :: AvatarEditorState
  , viewerConfig      :: IORef ViewerConfig
  }

-- | Initialize GUI + agent-module state. @ourAgentIdStr@ is the agent-id
-- string (was @uuidToString (scAgentId sc)@ at the original site). @udpCfg@
-- is the UDP config whose @ucAttachCache@ ref receives the attachment cache.
{-# INLINABLE initViewerStateB #-}
initViewerStateB :: String -> UdpConfig -> IO ViewerStateB
initViewerStateB ourAgentIdStr udpCfg = do
          -- GUI state
          guiState <- newGUIState
          initializeEllieProvider (gsEllie guiState)
          guiSetOurAgentId guiState ourAgentIdStr
          loadPreferences guiState "preferences.txt"
          -- [SOUND-DEFAULT] 2026-11-13 (Envy, for Yeuph's 06:27 sound-on ask): one launch line with the effective
          -- mute state after preferences.txt, so a fresh user kit's log shows "unmuted" (the 6a flavor default)
          -- and an old file's forced True shows ignored (6b). Startup only.
          do wmS <- readIORef (gsWorldSoundMuted guiState)
             mmS <- readIORef (gsParcelMusicMuted guiState)
             putStrLn ("[SOUND-DEFAULT] worldSoundMuted=" ++ show wmS ++ " parcelMusicMuted=" ++ show mmS
                       ++ " flavorDefault=" ++ show soundMutedByDefault)
             hFlush stdout
          -- Replay: if --replay-force-time-of-day was supplied, override
          -- the sky-preset IORef once at startup (Hard Problem #2e
          -- mitigation). No-op when replay inactive or flag unset.
          ReplayDriver.applyReplayForceTimeOfDay (gsSkyPreset guiState)
          -- Override draw distance from DRAW_DIST env var (for automated perf runs)
          do mdd <- lookupEnv "DRAW_DIST"
             case mdd of
               Just s | [(d, "")] <- reads s -> do
                 writeIORef (gsDrawDistance guiState) (d :: Float)
                 putStrLn $ "[DD] Draw distance set to " ++ show d ++ "m from DRAW_DIST env"
                 hFlush stdout
               _ -> do
                 dd <- readIORef (gsDrawDistance guiState)
                 putStrLn $ "[DD] Draw distance = " ++ show dd ++ "m (from preferences)"
                 hFlush stdout
          -- Apply renderer-dependent settings after rendererInit; gEngine is absent here.
          -- RT and FSR pipelines are not ready; retain their existing disabled UI state.
          writeIORef (gsRTShadowsEnabled guiState) False
          writeIORef (gsRTReflectionsEnabled guiState) False
          writeIORef (gsUpscaleEnabled guiState) False
          -- IM history persists across sessions; LOCAL CHAT DOES NOT.
          --
          -- yeuph 2026-08-02: per-person IM logs are worth carrying over -- that is
          -- what you want a conversation history to be -- but general/local chat is
          -- ambient and reloading it means every launch opens with a wall of stale
          -- conversation from a place you may no longer even be standing in. So the
          -- local panel starts clean each launch.
          --
          -- Note saveChatHistory in SessionCleanup still WRITES chat_history.txt on
          -- exit, and guiAddChat still appends the dated chat_YYYY-MM-DD.log. The
          -- transcript is preserved on disk either way; it just is not re-displayed.
          writeIORef (gsChatMessages guiState) Seq.empty
          prevIM <- loadIMHistory "im_history.txt"
          writeIORef (gsIMSessions guiState) prevIM
          areaSearchState <- newAreaSearchState

          -- Agent module state init
          rlvStateData <- newRLVStateData
          voiceManager <- newVoiceManager
          avatarEditorState <- newAvatarEditorState
          attachCache <- newAttachmentCache
          writeIORef (ucAttachCache udpCfg) (Just attachCache)
          cfg0 <- loadConfigJSON "viewer_config.json"
          -- [CONFIG-OWNER] (ALPHA MUST R1+R2): this read is the only one; the flushes change this config in memory.
          configOwnerStartup cfg0
          -- [TPV-FIX2 item 4] (TPV 2.j) RLV runs only on the person's own yes (first-run card, RLV Status panel):
          -- its @version reply tells others' scripts what software this is. Set here, before any RLV message is
          -- processed; not asked yet or no = off. OPENGIRL_FIRSTRUN_CONSENT answers for this process only.
          rlvAnswer <- fromMaybe (pcRlv (vcPrivacy cfg0)) <$> firstRunConsentEnv
          writeIORef (rlvEnabled rlvStateData) (rlvAnswer == ConsentAllowed)
          putStrLn ("[RLV] start: answer=" ++ show rlvAnswer ++ " enabled=" ++ show (rlvAnswer == ConsentAllowed))
          cameraWallStartup (vcCamera cfg0) >>= writeIORef (camWallKnobsRef guiState)
          cameraWallConfigStamp >>= writeIORef (camWallConfigStampRef guiState)
          -- ADVANCED GRAPHICS > SHADOWS (2026-09-14). Resolve the knobs here, where the
          -- config is already loaded, but do NOT push them to the engine yet: gEngine
          -- does not exist until rendererInit, which is Setup-C. app/OpenGirl.hs calls
          -- applyGraphicsKnobs right after renderer_init, and that is the only place
          -- the startup value reaches the renderer.
          graphicsPrefsStartup (vcGraphics cfg0) >>= writeIORef (gfxKnobsRef guiState)
          graphicsConfigStamp >>= writeIORef (gfxConfigStampRef guiState)
          viewerConfig <- newIORef cfg0
          pure ViewerStateB{..}

-- | Apply loaded settings only once the renderer exists. PIN_RENDER: the setters
-- take the engine mutation barrier; call on hs-render before its first frame.
-- A missing shadow preference follows the engine (including its startup env
-- override). A saved tier wins, then the UI adopts the actual device-limited tier.
{-# INLINE applySavedGraphicsPreferences #-}
applySavedGraphicsPreferences :: GUIState -> IO ()
applySavedGraphicsPreferences guiState = do
  ssaoOn <- readIORef (gsSSAOEnabled guiState)
  loadedSSAOQ <- readIORef (gsSSAOQuality guiState)
  let ssaoQ = max 0 (min 2 loadedSSAOQ)
  writeIORef (gsSSAOQuality guiState) ssaoQ
  rendererSetSSAOEnabled (if ssaoOn then 1 else 0)
  rendererSetSSAOQuality (fromIntegral ssaoQ)
  shadowQ <- readIORef (gsShadowQuality guiState)
  when (shadowQ >= 0) $
    rendererSetShadowQuality (shadowTierTexels shadowQ)
  live <- rendererGetShadowQuality
  let tier = shadowTexelsToTier live
  writeIORef (gsShadowQuality guiState) tier
  -- [SHADOWS-OFF] a saved "Off" reaches the engine here; absent (default) or False leaves shadows on.
  shadowsOff <- readIORef (gsShadowsOff guiState)
  when (shadowsOff == Just True) $ rendererSetShadowsOff 1
  putStrLn $ "[GRAPHICS-STARTUP] shadowsOff=" ++ maybe "default" show shadowsOff
  putStrLn $ "[GRAPHICS-STARTUP] phase=post-init ssaoEnabled=" ++ show ssaoOn
          ++ " ssaoLoadedQuality=" ++ show loadedSSAOQ
          ++ " ssaoAppliedQuality=" ++ show ssaoQ
          ++ " shadowSource=" ++ (if shadowQ >= 0 then "saved" else "engine")
          ++ " shadowRequestedTier=" ++ show shadowQ
          ++ " shadowEffectiveTier=" ++ show tier
          ++ " shadowTexels=" ++ show live
  hFlush stdout

-- ================================================================
-- Setup-C: Vulkan/window + render-loop state-ref init
-- ================================================================
--
-- Lifted verbatim out of @app\/OpenGirl.hs@ main do-block (the
-- @-- 3. Initialize Vulkan renderer ...@ comment / @hInst <- getModuleHandle@
-- cluster through @oracleDumpRef <- newIORef False@). @loginYaw@ feeds the
-- camera-yaw seed; @guiState@ feeds @guiStateRef@. The camera-tuple @let@
-- intermediates (@avatarSL@, @ex@, @ey@, @ez@, @initYaw@) plus @escFreq@ and
-- @savedOffsets@ remain LOCAL — they are NOT record fields.
--
-- @loadHudOffsets@ was a local binding in @app\/OpenGirl.hs@ used only at
-- the @savedOffsets@ site inside this cluster; it is relocated here as a
-- private helper (verbatim) so the @savedOffsets <- loadHudOffsets ...@
-- line keeps working byte-for-byte.

-- | Vulkan/window handles + the full render-loop state-ref bundle, lifted
-- verbatim out of @main@. All 35 fields are referenced later in @main@.
data ViewerStateC = ViewerStateC
  { hInst              :: HINSTANCE
  , cursor             :: HCURSOR
  , runningRef         :: IORef Bool
  , inputRef           :: IORef InputState
  , cameraRef          :: IORef CameraState
  , camWallStateRef    :: IORef CamWallState
  , yawInitRef         :: IORef Bool
  , predictedPosRef    :: IORef (Float, Float, Float)
  , predBaseRef        :: IORef (Float, Float, Float)
  , corrErrRef         :: IORef (Float, Float, Float)
  , predStaleRef       :: IORef Float
  , measVelRef         :: IORef (Float, Float, Float)
  , selfMotionLogRef   :: IORef (Double, Int, Int, Int, Int, Int, Int)
    -- [RESTART] the region-entry animation-restart window.
    -- (lastSeenEntryGen, Just (openedAtFrame, openedAtSeconds) | Nothing)
  , animRestartRef     :: IORef (Word64, Maybe (Int, Double))
    -- [ANIMRESTART-NEGCTL] one-shot latch for each control arm.
  , animRestartCtlRef  :: IORef (Bool, Int)
  , ctlGraceRef        :: IORef Float
  , ctlHeldRef         :: IORef Float
  , ctlPrevKeysRef     :: IORef Bool
  , ctlSpeedTabRef     :: IORef (Map.Map Word8 Float)
  , ctlTestBaseRef     :: IORef (Float, Float, Float, Float, Float)
  , ctlTestArmRef      :: IORef Int
  , lastServerPosRef   :: IORef (Float, Float, Float)
  , predInitRef        :: IORef Bool
  , lastWPressRef      :: IORef Int64
  , runModeRef         :: IORef Bool
  , prevRunRef         :: IORef Bool
  , sceneGraphModeRef  :: IORef Bool
  , sgPopulatedRef     :: IORef Bool
  , sgAvatarJointsRef  :: IORef (Map.Map Word32 (Ptr Float, Word32))
  , sgPaletteIdCacheRef :: IORef (Map.Map (MeshBuffersH, LLUUID) Word32)
  , curSgPaletteIdRef  :: IORef Word32
  , curSgSdcStartRef   :: IORef Int
  , curSgAvatarLIDRef  :: IORef Word32
  , sgLastGenRef       :: IORef Word64
  , pickRef            :: IORef (Maybe (Int32, Int32))
  , rightPickRef       :: IORef (Maybe (Int32, Int32))
  , rightClickStartRef :: IORef (Maybe (Int32, Int32))
  , rightClickFirstRef :: IORef (Maybe (Int32, Int32, Int64))
  , leftClickFirstRef  :: IORef (Maybe (Int32, Int32, Int64))
  , hudDragRef         :: IORef (Maybe (Word8, Word32, Int32, Float, Float, Int32, Int32, Int32, Int32, Bool))
  , hudPosOffsetsRef   :: IORef (Map.Map Word8 (Float, Float))
  , rendererReadyRef   :: IORef Bool
  , escRef             :: IORef (Int64, Int64)
  , guiStateRef        :: IORef (Maybe GUIState)
  , flyingRef          :: IORef Bool
  , dblClickPickRef    :: IORef (Maybe (Int32, Int32))
  , baselineDumpRef    :: IORef Bool
  , oracleDumpRef      :: IORef Bool
  }

-- | Initialize Vulkan/window handles + render-loop state refs. @loginYaw@
-- seeds the initial camera yaw; @guiState@ seeds @guiStateRef@.
{-# INLINABLE initViewerStateC #-}
initViewerStateC :: Float -> GUIState -> IO ViewerStateC
initViewerStateC loginYaw guiState = do
          -- 3. Initialize Vulkan renderer (shaders resolve relative to exe)

          hInst <- getModuleHandle
          cursor <- loadCursor
          runningRef <- newIORef True
          inputRef   <- newIORef defaultInput

          -- Camera starts at origin — snaps to avatar position once AgentMovementComplete arrives
          let avatarSL = (0, 0, 0) :: (Float, Float, Float)
              (ex, ey, ez) = slToEnginePos avatarSL
              -- SL yaw → engine yaw: SL +X (yaw=0) maps to engine yaw 270°
              initYaw = 270 - (loginYaw * 180 / pi)
          -- Seed the resting pitch/distance from the persisted third-person
          -- camera-default framing (Preferences > Graphics). cdAngle is the TRUE
          -- view tilt; followPitchForViewAngle is the one seam to the orbit pitch.
          -- Built-in: 14.04 deg view (orbit pitch 0) at 3.2 m (owner, 2026-09-28).
          camDef <- readIORef (gsCamDefaults guiState)
          let seedCam = CameraState (ex, ey, ez) initYaw (followPitchForViewAngle (cdAngle camDef)) (cdDistance camDef) (cdDistance camDef) False Nothing 0 0 0 False 0
          cameraRef <- newIORef seedCam
          putStrLn $ "[CAMERA] login seed viewAngle=" ++ show (cdAngle camDef) ++ " dist=" ++ show (cdDistance camDef)
            ++ " (camera_default.json if saved, else the built-in) " ++ cameraFramingLine seedCam
          -- COLLISION CAMERA solver state (Viewer.CameraWall): effective boom,
          -- hysteresis timers and the wheel break-through accumulator. Seeded at
          -- the same resting boom the camera starts on.
          camWallStateRef <- newIORef initialCamWallState { cwsBoom = cdDistance camDef }

          yawInitRef <- newIORef False  -- has camera yaw been initialized from avatar rotation?
          -- Client-side avatar prediction state
          predictedPosRef <- newIORef (0.0, 0.0, 0.0) :: IO (IORef (Float, Float, Float))
          -- Prediction is carried as base + residual: the base is advanced by
          -- server velocity, the residual eases an accumulated correction out
          -- over Viewer.Camera.selfCorrTau. predictedPosRef holds their sum —
          -- the DISPLAYED position every consumer reads.
          predBaseRef <- newIORef (0.0, 0.0, 0.0) :: IO (IORef (Float, Float, Float))
          corrErrRef <- newIORef (0.0, 0.0, 0.0) :: IO (IORef (Float, Float, Float))
          -- Seconds since the last fresh server position; caps extrapolation.
          predStaleRef <- newIORef (0.0 :: Float)
          -- Self velocity DIFFERENTIATED from successive authoritative
          -- positions (Viewer.Camera.selfMeasuredVel). Stands in for the
          -- control-flag 3.2 m/s walk guess whenever the sim's own velocity
          -- field is unusable, so backward walking, running and flying are
          -- predicted at the speed they are actually moving.
          measVelRef <- newIORef (0.0, 0.0, 0.0) :: IO (IORef (Float, Float, Float))
          -- [SELFMOTION] throttle + per-window tallies:
          -- (lastPrintSec, frames, srcServer, srcMeasured, srcControl, srcFrozen,
          --  srcCtlHold)
          selfMotionLogRef <- newIORef (0.0 :: Double, 0, 0, 0, 0, 0, 0)
          -- [RESTART] (2026-08-06 anim-restart arc). The generation of the last
          -- region-entry event this loop has SEEN (Viewer.UdpCircuit's
          -- regionEntryGen is bumped by AgentMovementComplete, i.e. once at
          -- login and once per cross-region teleport), plus the open gap window
          -- if the arrival found self with nothing playing. Starts at gen 0 with
          -- no window; the login AgentMovementComplete moves it to 1, which is
          -- how the login arrival gets measured by the same code as a teleport.
          animRestartRef <- newIORef (0 :: Word64, Nothing :: Maybe (Int, Double))
          -- [ANIMRESTART-NEGCTL] (armed, suppressUntilFrame). Both arms are
          -- one-shot; `armed` latches on first fire so a control can never run
          -- twice in a session and be mistaken for a live event.
          animRestartCtlRef <- newIORef (False, 0 :: Int)
          -- CTL ARM (2026-08-06). Seconds of unconfirmed input integration left
          -- after a fresh movement-key press (Viewer.Camera.selfCtlStartGrace);
          -- the key-held edge detector that refills it; and the per-mode speed
          -- table LEARNED from the sim's own echoes (key =
          -- Viewer.Camera.selfCtlModeKey), so walk/run/backward/fly each
          -- integrate at the speed the sim actually moves us, not a constant.
          ctlGraceRef <- newIORef (0.0 :: Float)
          -- Seconds a translation key has been held, reset on the key-down edge.
          -- Second half of the ctl arm's hard cap. `predStaleRef` alone cannot
          -- serve: a stationary avatar gets no echoes by design, so staleness is
          -- ALREADY past selfCtlHardCap at the instant a key goes down, and a
          -- cap on staleness alone freezes the arm at the start of every walk
          -- from standstill -- exactly the case it exists to fix. (Found by the
          -- [CTLARM-CTL] positive control, run 3: displayed position never moved,
          -- src=SPSFrozen, while the arm was asking for 1.36 m.)
          ctlHeldRef <- newIORef (0.0 :: Float)
          ctlPrevKeysRef <- newIORef False
          ctlSpeedTabRef <- newIORef (Map.empty :: Map.Map Word8 Float)
          -- [CTLARM-CTL] positive control accumulator, per injection phase:
          -- (baseX, baseY, baseZ, armDist, maxExcursion).
          --   armDist      — integral of |ctlVel| dt: the distance the ARM ASKED
          --                  for, independent of the correction machinery.
          --   maxExcursion — furthest the DISPLAYED position ever got from the
          --                  phase base. Needed because a held-still replay self
          --                  echoes ~20/s, and every echo re-anchors + eases the
          --                  residual, so the END-of-window delta saturates near
          --                  v*tau and returns to ~0 once the arm holds. Endpoint
          --                  alone would read "the arm did not move" for the very
          --                  phase that proves the hold guard works.
          ctlTestBaseRef <- newIORef (0.0, 0.0, 0.0, 0.0, 0.0)
                              :: IO (IORef (Float, Float, Float, Float, Float))
          -- Frame at which the [CTLARM-CTL] injection ARMED, or 0 for not yet.
          -- The control arms on the CONDITION it wants to test (a demonstrably
          -- stationary self: the sim's own echoed velocity below eps), not on a
          -- frame number. Two runs indexed by frame both landed in a walking
          -- stretch of the capture, where the confirmed-speed clause wins every
          -- frame and the hold guard is never reached — the control fired and
          -- proved the wrong half.
          ctlTestArmRef <- newIORef (0 :: Int)
          lastServerPosRef <- newIORef (0.0, 0.0, 0.0) :: IO (IORef (Float, Float, Float))
          predInitRef <- newIORef False  -- has prediction been initialized from first ObjectUpdate?
          lastWPressRef <- newIORef (0 :: Int64)
          runModeRef <- newIORef False
          prevRunRef <- newIORef False
          sceneGraphModeRef <- newIORef True  -- engine scene graph (Phase 3+4)
          sgPopulatedRef <- newIORef False     -- scene graph has been populated at least once
          sgAvatarJointsRef <- newIORef (Map.empty :: Map.Map Word32 (Ptr Float, Word32))  -- Phase 4: avatar palette tracking
          -- Phase 4: (meshHandle, avatarUUID) → engine paletteId for scene graph skinned
          sgPaletteIdCacheRef <- newIORef (Map.empty :: Map.Map (MeshBuffersH, LLUUID) Word32)
          -- Phase 4: per-object state passed from rigged handler to scene graph add
          curSgPaletteIdRef <- newIORef (0 :: Word32)
          curSgSdcStartRef <- newIORef (0 :: Int)
          curSgAvatarLIDRef <- newIORef (0 :: Word32)
          sgLastGenRef <- newIORef (0 :: Word64)  -- Phase 5: generation at last scene graph populate

          pickRef <- newIORef Nothing :: IO (IORef (Maybe (Int32, Int32)))
          rightPickRef <- newIORef Nothing :: IO (IORef (Maybe (Int32, Int32)))
          rightClickStartRef <- newIORef Nothing :: IO (IORef (Maybe (Int32, Int32)))
          -- Double-right-click tracking: (x, y, timestamp) of first short right-click
          rightClickFirstRef <- newIORef Nothing :: IO (IORef (Maybe (Int32, Int32, Int64)))
          -- Double-left-click tracking for context menu
          leftClickFirstRef <- newIORef Nothing :: IO (IORef (Maybe (Int32, Int32, Int64)))
          -- HUD dragging: (rootAttachPoint, hitPrimLid, hitFace, hitS, hitT, startMouseX, startMouseY, lastMouseX, lastMouseY, unsnapped)
          -- hitPrimLid + face + (s,t) = the child prim / surface under the press; a tap (never unsnapped) touches it there (M2 2026-07-10)
          hudDragRef <- newIORef Nothing :: IO (IORef (Maybe (Word8, Word32, Int32, Float, Float, Int32, Int32, Int32, Int32, Bool)))
          -- HUD position offsets keyed by attachment point (stable across sessions)
          savedOffsets <- loadHudOffsets "hud_positions.json"
          hudPosOffsetsRef <- newIORef savedOffsets :: IO (IORef (Map.Map Word8 (Float, Float)))
          -- HUD position locks (yeuph 2026-07-11): load the locked-attach-point set
          -- into Viewer.HudLock's module ref so locked HUDs resist drag from frame 1.
          hudLoadLocks
          rendererReadyRef <- newIORef False
          escFreq <- queryPerformanceFrequency
          escRef <- newIORef (0 :: Int64, escFreq)
          guiStateRef <- newIORef (Just guiState) :: IO (IORef (Maybe GUIState))
          flyingRef <- newIORef False
          dblClickPickRef <- newIORef Nothing :: IO (IORef (Maybe (Int32, Int32)))
          baselineDumpRef <- newIORef False
          oracleDumpRef <- newIORef False
          pure ViewerStateC{..}

-- | Load persisted HUD attachment-point offsets from disk. Relocated
-- verbatim from @app\/OpenGirl.hs@ (was a top-level local binding there,
-- used only by the @savedOffsets@ site now inside 'initViewerStateC').
loadHudOffsets :: FilePath -> IO (Map.Map Word8 (Float, Float))
loadHudOffsets path = do
  result <- try (do
    bs <- BS.readFile path
    pure (BS8.unpack bs)
    ) :: IO (Either SomeException String)
  case result of
    Left _ -> pure Map.empty
    Right contents -> pure (decodeHudPositions contents)
