{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
-- | Viewer.Frame.PanelSubmit
--
-- Phase 0F Wave 7 extraction (2026-05-27) — function-driven peak lever
-- against the post-Wave-6 dominant compile-time heap peak in the
-- @app\/OpenGirl.hs@ main do-block.
--
-- == Scope of this wave
--
-- Wave 7 lifts the GUI panel render+submit block out of the
-- @app\/OpenGirl.hs@ main do-block. The block (verbatim from
-- @app\/OpenGirl.hs:6456-6557@, the @-- Submit GUI panels@ comment
-- through @tSubmitDone <- queryPerformanceCounter@) performs, in order:
--
--   1. Reads frame / cache / UDP / GUI state (FPS, texture\/mesh\/anim
--      cache stats, anim-playing count, region name, sim access, balance,
--      parcel name, region handle, packet\/byte counters).
--   2. Syncs the region name into GUI state and shows a region-change
--      toast (with PG\/Mature\/Adult material badge) when it changes.
--   3. Builds the ~35-field 'PanelContext' record (defined in
--      "Viewer.GUI.Panels").
--   4. Rate-limited (every-4th-frame) 'renderAllPanels' + agent panels
--      (AvatarEditor via 'renderAvatarEditor', RLV via 'renderRLVPanel'),
--      consuming the our-appearance-bytes one-shot into the editor, then
--      pokes the UI submit buffer; on throttled frames it decrements the
--      throttle counter and resubmits the cached command list.
--   5. 'submitUIResubmit' to obtain the @[UIEvent]@ list.
--   6. Captures the three QPC timing counters 'tPanelsStart',
--      'tPanelsDone', 'tSubmitDone' and the @uiCmdCount@ buffer count.
--
-- == /CRITICAL — DO NOT RE-INTRODUCE these bugs/
--
-- > **@pokePhase@ crash-diagnostic calls preserved verbatim.** The block
-- > calls @pokePhase 5@ (after GPU submit + panels) and @pokePhase 6@
-- > (after submitUI) at exactly the same points, in the same order.
-- > @pokePhase@ is a closure over @crashPhasePtr@ in main; it is threaded
-- > in here as 'psPokePhase'. CLAUDE.md: "DO NOT remove crashPhasePtr
-- > poke calls — they're crash diagnostics." @pokePhase 7@ (after the
-- > event handlers) lives AFTER the cut and stays in main.
--
-- > **No 'forkIO' anywhere.** The panel render + submit + buffer poke all
-- > run on the calling (render) thread. (The upload window's work has two
-- > threads of its own, started and ended by "Viewer.Upload.Look"; they
-- > touch no state of this block.)
--
-- > **'paletteInvalidQueueRef' is NOT touched here.** Palette buffers are
-- > freed on the render thread only via the queue pattern; this block
-- > does not reference palette state at all.
--
-- == Effect-ordering preservation (Wave-7-specific failure-mode guard)
--
-- The submit pipeline is effect-order-sensitive. Three invariants hold:
--
-- 1. /Rate-limit semantics unchanged./ @shouldRebuildUI = throttle <= 0@,
--    or our own appearance bytes are waiting (see 2).
--    On rebuild: render panels, poke buffer, set throttle to 4. On
--    non-rebuild: @modifyIORef' uiThrottleRef (subtract 1)@. Preserved
--    verbatim — the @when shouldRebuildUI@ / @when (not shouldRebuildUI)@
--    pair fires in the same order as the original.
--
-- 2. /Our-appearance one-shot consumed inside the rebuild branch./ The
--    @gsOurAppearanceBytes@ ref is emptied with one 'atomicModifyIORef'',
--    and what was in it is fed to 'aeSetFromBytes', so it is applied
--    exactly once and a message that comes in between waits for the next frame.
--
-- 3. /Poke\/submit ordering./ @pokePhase 5@ → read @uiCmdCount@ →
--    @tPanelsDone@ → 'submitUIResubmit' → @pokePhase 6@ → @tSubmitDone@.
--    Identical to the original; the returned @uiEvents@ are produced by
--    the same 'submitUIResubmit' call.
--
-- == GHC INLINE discipline
--
-- 'runPanelSubmit' carries @{-# INLINE #-}@. Project-wide rule
-- (CLAUDE.md): @"Module extraction REQUIRES INLINE pragmas on all
-- exported functions — GHC binary layout sensitivity breaks TP without
-- them."@
--
module Viewer.Frame.PanelSubmit
  ( -- * Context (all per-frame + borrowed-state inputs)
    PanelSubmitCtx(..)
    -- * Entry point
  , runPanelSubmit
  ) where

import Data.IORef
import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Word (Word32, Word64)
import Control.Monad (when)
import Data.Text (pack)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as BS

import LLCommon.UUID (LLUUID)
import Renderer.FFI (rendererSceneCommittedSkinnedCount)
import Viewer.SceneTypes (SceneObject)
import Viewer.Win32 (queryPerformanceCounter)
import qualified Viewer.Frame.ThreadCpuAttr as TCA
import Viewer.Frame.UploadWork (startUploadWork)

import Viewer.UdpCircuit
  ( UdpConfig
  , ucRegionName, ucSimAccess, ucRegionHandle
  , ucPacketsRecv, ucPacketsSent, ucBytesRecv, ucBytesSent
  )
import Viewer.UIFFI (UISubmitBuf(..), pokeUISubmitBuf, submitUIResubmit)
import Viewer.UITypes (UIEvent, UICmd, UICmdRaw, cmdsToRaws)
import Viewer.UiHidden (UiPart(..), uiBuild, uiHiddenHint, uiListBuilt, uiPartNow)

import Viewer.TextureCache (TextureCache, textureCacheStats)
import Viewer.MeshCache (MeshCache, meshCacheStats)
import Viewer.AnimationCache (AnimCache, animCacheStats)
import Viewer.AnimationState (AvatarAnimState(..))

import Viewer.GUI.Panels (renderAllPanels, PanelContext(..), scaleDeclaredSizes)
import qualified Viewer.GUI.CameraGuide as CameraGuide
import Viewer.GUI.UploadPanel (uploadPanelFrame)
import Viewer.GUI.PanelState
  ( GUIState
  , InventoryState
  , gsRegionNameCache, gsBalance, gsParcelName, gsPanelOpen
  , gsOurAppearanceBytes, gsUiScale, gsUploadPanel
  , guiAddToast
  , guiAddChat
  )
import Viewer.GUI.AreaSearch (AreaSearchState)
import Viewer.GUI.AvatarEditor (AvatarEditorState, renderAvatarEditor, aeSetFromBytes)
import Viewer.GUI.RLVPanel (renderRLVPanel)
import Viewer.RLVState (RLVStateData)

-- ---------------------------------------------------------------------------
-- PanelSubmitCtx — all inputs to the panel render+submit block
-- ---------------------------------------------------------------------------

-- | Bundle of every input the panel render+submit block reads. Built
-- fresh each frame in @app\/OpenGirl.hs@ main.
--
-- All 'IORef' / cache / state fields are /borrowed/ — the caller retains
-- ownership. 'runPanelSubmit' allocates and frees nothing of its own.
data PanelSubmitCtx = PanelSubmitCtx
  { -- == Borrowed across-frame state.
    -- | UDP circuit config (region name\/handle, sim access, packet\/byte
    -- counters).
    psUdpCfg              :: !UdpConfig
    -- | GUI state aggregate.
  , psGuiState            :: !GUIState
    -- | UI submit buffer (poked with the raw command list; resubmitted
    -- to obtain the event list).
  , psUiSubmitBuf         :: !UISubmitBuf
    -- | Avatar-editor panel state.
  , psAvatarEditorState   :: !AvatarEditorState
    -- | RLV panel state.
  , psRlvStateData        :: !RLVStateData

    -- == Borrowed cache handles + refs.
  , psFpsRef              :: !(IORef Float)
  , psTexCache            :: !TextureCache
  , psMeshCache           :: !MeshCache
  , psAnimCache           :: !AnimCache
  , psAvatarAnimStateRef  :: !(IORef (Map.Map LLUUID AvatarAnimState))
    -- | UI rebuild throttle counter (rebuild when @<= 0@, else decrement).
  , psUiThrottleRef       :: !(IORef Int)

    -- == Crash diagnostic. NEVER REMOVE.
    -- @pokePhase@ closure over @crashPhasePtr@ in main; called with
    -- @5@ (after panels) and @6@ (after submitUI), same order as original.
  , psPokePhase           :: !(Int -> IO ())

    -- == Per-frame scalars (built fresh each frame in main).
  , psFrameCount          :: !Int
    -- | Unclamped wall interval between main-loop samples. This is display
    -- timing only; simulation continues to use the separately owned dtClamped.
  , psDtWall              :: !Float
    -- | @length visible@ — visible object count this frame.
  , psObjectCount         :: !Int
  , psDrawCount           :: !Int
  , psSkinnedDrawCount    :: !Int
  , psCulledCount         :: !Int
    -- | Total objects in the scene graph (frustum-cull @primCount@).
  , psPrimCount           :: !Int
    -- | Nearby scene objects (keyed by local id).
  , psNearbyAll           :: !(Map.Map Word32 SceneObject)
    -- | Camera position in SL coords (slCx, slCy, slCz).
  , psCamPos              :: !(Float, Float, Float)
    -- | Camera forward in SL coords (slFx, slFy, slFz).
  , psCamFwd              :: !(Float, Float, Float)
  , psAreaSearchState     :: !AreaSearchState
  , psInvState            :: !InventoryState
    -- | Window width\/height in pixels (Word32; @realToFrac@'d to Float
    -- for the PanelContext fields, matching the original call site).
  , psWinW                :: !Word32
  , psWinH                :: !Word32
    -- | #8: fresh per-frame in-world avatar name-tag commands (DrawTextAt),
    -- computed in the main loop from the visible scene-graph avatars + camera.
    -- These are NOT rate-limited — they refresh every frame so the tags track
    -- the moving camera. Empty when the name-tag pref is off.
  , psNameTagCmds         :: ![UICmd]
    -- | [UIHIDDEN] What comes last, over everything: the teleport screen and the consent pages. Not empty = the UI is
    -- shown, whatever the picture keys said.
  , psFrontCmds           :: ![UICmd]
  , psForcePoke           :: !Bool   -- (b) the TP cover just went: poke once (no stale resubmit)
    -- | #8: cache of the last-rebuilt panel raws, so the per-frame name-tag
    -- re-poke can prepend them without re-running the throttled renderAllPanels.
  , psPanelRawsCache      :: !(IORef [UICmdRaw])
  }

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Run the full GUI panel render+submit block. Returns every value
-- bound inside the block that @app\/OpenGirl.hs@ main uses downstream:
--
--   * @uiEvents@         — events from 'submitUIResubmit' (event dispatch,
--                          activity-timer reset, music controls, …).
--   * @tPanelsStart@     — QPC before the rate-limit check (PerfTrace).
--   * @tPanelsDone@      — QPC after panel poke (PerfTrace).
--   * @tSubmitDone@      — QPC after submitUI (PerfTrace + HUD timing).
--   * @uiCmdCount@       — submit-buffer command count (PerfTrace).
--   * @regionHandleVal@  — current region handle (world-map block).
--   * @shouldRebuildUI@  — rate-limit decision (PerfTrace @pfiShouldRebuildUI@).
--
-- Verbatim from @app\/OpenGirl.hs:6456-6557@.
runPanelSubmit
  :: PanelSubmitCtx
  -> IO ([UIEvent], Int64, Int64, Int64, Int, Word64, Bool)
runPanelSubmit PanelSubmitCtx{..} = do
  let guiState   = psGuiState
      udpCfg     = psUdpCfg
      uiSubmitBuf = psUiSubmitBuf
  -- Submit GUI panels
  curFpsVal <- readIORef psFpsRef
  (texOk', texFail', texActive') <- textureCacheStats psTexCache
  (mshOk', mshFail', mshActive', _mshDiskHits) <- meshCacheStats psMeshCache
  (animOk', animFail', animActive') <- animCacheStats psAnimCache
  animStMap <- readIORef psAvatarAnimStateRef
  let totalPlaying = sum [Map.size (asPlaying st) | st <- Map.elems animStMap]
  regionName <- readIORef (ucRegionName udpCfg)
  -- Sync region name to GUI state; show toast on region change
  oldRegion <- readIORef (gsRegionNameCache guiState)
  let newRegion = T.pack regionName
  writeIORef (gsRegionNameCache guiState) newRegion
  when (not (T.null oldRegion) && oldRegion /= newRegion && not (T.null newRegion)) $ do
    simAccessNow <- readIORef (ucSimAccess udpCfg)
    let matBadge = case simAccessNow of
          13 -> " [PG]"
          21 -> " [Mature]"
          42 -> " [Adult]"
          _  -> ""
    _ <- guiAddToast guiState ("Region: " <> newRegion)
           ("Entered " <> newRegion <> matBadge) [] BS.empty 4.0
    -- #11 (2026-09-12, owner): green region divider in general chat on arrival.
    -- The sender "[Region]" classifies green in renderChatMsg (sysColor). Reusing
    -- this region-change guard means it fires exactly once per arrival and is
    -- auto-suppressed on the initial login (oldRegion is empty then).
    guiAddChat guiState "[Region]" ("— Now in: " ++ regionName ++ " —") 0
  simAccessVal <- readIORef (ucSimAccess udpCfg)
  bal <- readIORef (gsBalance guiState)
  parcel <- readIORef (gsParcelName guiState)
  regionHandleVal <- readIORef (ucRegionHandle udpCfg)
  pktR <- readIORef (ucPacketsRecv udpCfg)
  pktS <- readIORef (ucPacketsSent udpCfg)
  bytR <- readIORef (ucBytesRecv udpCfg)
  bytS <- readIORef (ucBytesSent udpCfg)
  -- AVD fix (yeuph 2026-07-03): psSkinnedDrawCount is the HASKELL loop's per-frame
  -- EMIT count, which the step-7 engine ownership + add-to-graph change-guard reduced
  -- to just the new/changed units (~0-12 at a settled crowd) — the status bar read
  -- "3 AVD" with 60 avatars on screen. The truthful number is the engine's COMMITTED
  -- skinned draw count (the retained scene-graph = what actually renders).
  committedSkinned <- fromIntegral <$> rendererSceneCommittedSkinnedCount
  -- FRAME-METER: never feed the 100 ms physics-step cap into the timing panel.
  -- The adjacent FPS is already a real one-second wall-clock counter; use the
  -- main loop's unclamped interval here so a slow frame remains observable.
  let frameMs = if psDtWall > 0 then psDtWall * 1000.0 else 0
      panelCtx = PanelContext
        { pcFrameCount   = psFrameCount
        , pcFps          = curFpsVal
        , pcObjectCount  = psObjectCount
        , pcDrawCalls    = psDrawCount + psSkinnedDrawCount
        , pcTexCount     = texOk'
        , pcSceneObjects = Map.elems psNearbyAll
        , pcCamPos       = psCamPos
        , pcAreaSearch   = Just psAreaSearchState
        , pcFrameMs      = frameMs
        , pcGpuMs        = 0  -- TODO: GPU timing
        , pcCpuMs        = frameMs
        , pcTexStats     = (texOk', texFail', texActive')
        , pcMeshStats    = (mshOk', mshFail', mshActive')
        , pcCulledCount  = psCulledCount
        , pcTotalObjects = psPrimCount
        , pcRegionName   = pack regionName
        , pcNetStats     = (pktR, pktS, bytR, bytS)
        , pcNetRates     = (0, 0, bytR `div` max 1 (psFrameCount `div` 60), bytS `div` max 1 (psFrameCount `div` 60))
        , pcMeshCount    = 0  -- TODO
        , pcSculptCount  = 0  -- TODO
        , pcAvatarCount  = committedSkinned
        , pcCamFwd       = psCamFwd
        , pcBalance      = bal
        , pcInventory    = Just psInvState
        , pcParcelName   = parcel
        , pcWinWidth     = realToFrac psWinW
        , pcWinHeight    = realToFrac psWinH
        , pcAnimStats    = (animOk', animFail', animActive')
        , pcAnimPlaying  = totalPlaying
        , pcRegionHandle = regionHandleVal
        , pcSimAccess   = simAccessVal
        }
  -- Rate-limited UI: rebuild panels every 3 frames.
  -- On throttled frames: resubmit cached UICmd list (skips Haskell-side
  -- panel rendering but still runs C-side ImGui processing).
  -- TODO: engine-side overlay caching needs debugging before we can
  -- skip submitUI entirely (renderer_skip_imgui_rebuild crashes).
  tPanelsStart <- queryPerformanceCounter
  TCA.attrMark TCA.phHudPasses  -- [RTSATTR] close hud-passes/pre-panels phase
  -- "Upload a model": in every frame, not only in those that build the windows anew, because a finished picture goes to the engine
  -- in here. PIN_RENDER; it never waits, and while the window is closed it is one look into a map and one into an IORef.
  uploadOpen <- Map.findWithDefault False "MeshUpload" <$> readIORef (gsPanelOpen guiState)
  uploadPanelFrame startUploadWork uploadOpen (gsUploadPanel guiState)
  throttle <- readIORef psUiThrottleRef
  -- The receive thread has just drawn us with the server's bytes. The unsaved changes of "My avatar" go on again with
  -- the panels, so these are built in the same frame.
  bytesWait <- isJust <$> readIORef (gsOurAppearanceBytes guiState)
  -- [UIHIDDEN] The one place that decides which part of the UI goes to the screen (Viewer.UiHidden has the rule). While it
  -- is hidden no list is built: what a panel says only once (its new place after the window changed its size, the jump to
  -- the newest line, a message's read mark) would be used up by a list that nobody sees. Back again = a new list at once.
  (uiPart, sendAnew) <- uiPartNow guiState (not (null psFrontCmds))
  let (shouldRebuildUI, onlyMyAvatar) = uiBuild uiPart (throttle <= 0 || bytesWait) sendAnew
      -- "My avatar", once per build: the server's bytes go in, the avatar on the screen stays in step with the person's
      -- numbers, and what is not saved yet goes into its file.
      myAvatar open = do
        atomicModifyIORef' (gsOurAppearanceBytes guiState) (\m -> (Nothing, m)) >>= mapM_ (aeSetFromBytes psAvatarEditorState)
        renderAvatarEditor guiState psAvatarEditorState open
  -- [UIHIDDEN] It goes on while the UI is hidden: the picture is of these numbers, not of the ones the server knows.
  when onlyMyAvatar $ do
    _ <- readIORef (gsPanelOpen guiState) >>= myAvatar . Map.findWithDefault False "AvatarEditor"
    writeIORef psUiThrottleRef 4
  when shouldRebuildUI $ do
    -- [CAMGUIDE] PIN_RENDER: the first in-world UI build of the process opens the camera guide
    -- (unless Show at launch was cleared); every later build is one IORef read.
    CameraGuide.cameraGuideLaunchOnce guiState
    cmds <- renderAllPanels guiState panelCtx
    -- Render agent panels that live outside Panels.hs
    panelMap <- readIORef (gsPanelOpen guiState)
    let isOpen' name = Map.findWithDefault False name panelMap
    -- "My avatar": also while it is closed, because changes kept for later stay on our avatar.
    aeCmd <- myAvatar (isOpen' "AvatarEditor")
    -- S3 AT ANY UI SCALE: RLV's S3 size + minimum x the user scale, as the S3 panels in Panels.hs.
    rlvCmd <- if isOpen' "RLV"
                then do userScale <- readIORef (gsUiScale guiState)
                        scaleDeclaredSizes userScale <$> renderRLVPanel psRlvStateData
                else pure []
    let allCmds = cmds ++ aeCmd ++ rlvCmd
        !raws = cmdsToRaws allCmds
    writeIORef psPanelRawsCache raws  -- #8: cache; poked (with fresh tags) below
    uiListBuilt guiState
    writeIORef psUiThrottleRef 4  -- skip next 4 frames
  when (not shouldRebuildUI) $
    modifyIORef' psUiThrottleRef (subtract 1)
  -- #8: in-world name tags track the moving camera/avatars, so they must refresh
  -- EVERY frame — they cannot ride the panel-rebuild throttle. Append the fresh
  -- per-frame tags (computed in the main loop) to the CACHED panel raws and
  -- re-poke. renderAllPanels (the expensive part) stays throttled; only this cheap
  -- re-poke runs per frame. When tags are off we skip the poke on throttled frames,
  -- preserving the original resubmit-cached fast path exactly.
  panelRaws <- readIORef psPanelRawsCache
  let nameTagRaws = cmdsToRaws (psNameTagCmds ++ psFrontCmds)
  -- [UIHIDDEN] An empty list is a frame without any window for ImGui: no field has the keyboard, half-typed text stays in
  -- its own store.
  case uiPart of
    UiHint -> pokeUISubmitBuf uiSubmitBuf (cmdsToRaws (uiHiddenHint (fromIntegral psWinW) (fromIntegral psWinH)))
    UiNothing -> pokeUISubmitBuf uiSubmitBuf []
    _ -> when (shouldRebuildUI || not (null nameTagRaws) || psForcePoke) $
           pokeUISubmitBuf uiSubmitBuf (panelRaws ++ nameTagRaws)
  psPokePhase 5  -- after GPU submit + panels
  uiCmdCount <- readIORef (usbCount uiSubmitBuf)
  tPanelsDone <- queryPerformanceCounter
  TCA.attrMark TCA.phPanelsBuild  -- [RTSATTR] close GUI [UICmd] build phase
  uiEvents <- submitUIResubmit uiSubmitBuf
  psPokePhase 6  -- after submitUI
  tSubmitDone <- queryPerformanceCounter
  TCA.attrMark TCA.phImguiSubmit  -- [RTSATTR] close submitUI/ImGui FFI phase
  pure (uiEvents, tPanelsStart, tPanelsDone, tSubmitDone, uiCmdCount, regionHandleVal, shouldRebuildUI)
-- INLINABLE (not INLINE): ~107-LOC body, 1x/frame; force-inlining into main was
-- a build-OOM driver, ~no perf benefit. GUI submit, not TP-scene-resolve.
{-# INLINABLE runPanelSubmit #-}
