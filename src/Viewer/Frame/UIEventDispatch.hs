{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Viewer.Frame.UIEventDispatch
--
-- Phase 0F Wave 8 extraction (2026-05-27) — function-driven peak lever
-- against the @app\/OpenGirl.hs@ main do-block @-O2@ codegen heap peak
-- (the ~6800-line do-block OOMs at codegen on memory-constrained
-- machines; lifting coarse once-per-frame blocks out of @main@ and
-- marking them @{-# INLINABLE #-}@ lets GHC decline to re-inline the
-- large bodies back into @main@, which was the build-OOM cause).
--
-- == Scope of this wave
--
-- Wave 8 lifts the UI-event-dispatch block out of the
-- @app\/OpenGirl.hs@ main do-block. The block (verbatim from
-- @app\/OpenGirl.hs:6491-6610@, the @processUIEvents guiState uiEvents@
-- line through the every-60-frame parcel-music volume sync, ENDING just
-- BEFORE @lastInput <- getLastInputText@ \/ @processAreaSearchEvents@)
-- performs, in order:
--
--   1. 'processUIEvents' + 'handleUIEvents' (general UI events) +
--      'handleAvatarEditorEvent' over each event (agent-panel events).
--   2. @pokePhase 7@ — crash-diagnostic poke (threaded as 'udPokePhase').
--   3. UI-throttle reset on interaction (@uiThrottleRef := 0@).
--   4. Activity-timer reset + clear-away-on-interaction + every-frame
--      auto-AFK check ('gsLastActivity', 'gsAwayMode',
--      'gsAutoAfkMinutes').
--   5. (World-map block fetch: moved to the World Map's render, G5 M5b
--      2026-12-13 - it reset the map centre to our region every fetch.)
--   6. Parcel-music controls (@ButtonClicked 7012\/19100\/19102@,
--      @SliderChanged 19101@) + the every-60-frame volume sync — these
--      use 'udAudioWorker' + 'udParcelStreamRef'.
--
-- The block is purely side-effecting: every binding it introduces is
-- scoped inside a nested @do@\/@when@\/@forM_@ and nothing escapes to
-- @main@ downstream, so 'runUIEventDispatch' returns @()@. (@uiEvents@
-- and @frameCount@ are read-only inputs threaded via the Ctx.)
--
-- == /CRITICAL — DO NOT RE-INTRODUCE these bugs/
--
-- > **@pokePhase 7@ crash-diagnostic call preserved verbatim.** The
-- > block calls @pokePhase 7@ (after the event handlers) at exactly the
-- > same point, in the same order. @pokePhase@ is a closure over
-- > @crashPhasePtr@ in main; it is threaded in here as 'udPokePhase' and
-- > invoked as @udPokePhase 7@. CLAUDE.md: "DO NOT remove crashPhasePtr
-- > poke calls — they're crash diagnostics."
--
-- > **No 'forkIO' anywhere.** The original block contained no 'forkIO';
-- > none is added. All handlers run on the calling (render) thread.
--
-- > **'paletteInvalidQueueRef' is NOT touched here.** This block does
-- > not reference palette state at all.
--
-- == Effect-ordering preservation
--
-- The handler sequence is effect-order-sensitive. The statements fire in
-- exactly the original order: event dispatch → @pokePhase 7@ → throttle
-- reset → activity\/AFK → world-map → music controls → volume sync.
--
-- == GHC INLINE discipline
--
-- 'runUIEventDispatch' carries @{-# INLINABLE #-}@ (NOT @{-# INLINE #-}@).
-- The whole point of this wave is that @INLINABLE@ lets GHC decline to
-- inline the large body back into @main@ (force-inlining was the
-- build-OOM driver); the body runs 1x\/frame so there is ~no perf cost
-- to an out-of-line call.
--
module Viewer.Frame.UIEventDispatch
  ( -- * Context (all per-frame + borrowed-state inputs)
    UIEventDispatchCtx(..)
    -- * Entry point
  , runUIEventDispatch
  ) where

import Data.IORef
import Control.Monad (when, unless, forM_)
import Data.Text (unpack)
import Data.Time.Clock (getCurrentTime, diffUTCTime)

import Audio.WorkerClient
  ( AudioWorker, workerPlayStream, workerStopStream, workerSetVolume
  , workerSetMaster, workerSetSfx )

import Viewer.UITypes (UIEvent(..))

import Viewer.GUI.Panels (processUIEvents)
import Viewer.CommandSurface (CommandSurface)
import Viewer.Ellie (processEllieEvents)
import Viewer.GUI.EventHandlers (ViewerActions, handleUIEvents)
import Viewer.GUI.AvatarEditor (AvatarEditorState, handleAvatarEditorEvent)
import Viewer.GUI.PanelState
  ( GUIState
  , gsLastActivity, gsAwayMode, gsAutoAfkMinutes
  , gsEllie
  , gsParcelMusicMuted, gsParcelMusicURL, gsMusicPlaying, gsMusicVolume
  , gsMasterVolume, gsSfxVolume
  , gsGetUpRequested
  )

-- ---------------------------------------------------------------------------
-- UIEventDispatchCtx — all inputs to the UI-event-dispatch block
-- ---------------------------------------------------------------------------

-- | Bundle of every input the UI-event-dispatch block reads. Built fresh
-- each frame in @app\/OpenGirl.hs@ main.
--
-- All 'IORef' / state fields are /borrowed/ — the caller retains
-- ownership. 'runUIEventDispatch' allocates and frees nothing of its own.
data UIEventDispatchCtx = UIEventDispatchCtx
  { -- == Borrowed across-frame state.
    -- | GUI state aggregate (event processing, activity\/AFK, world map,
    -- music state).
    udGuiState        :: !GUIState
    -- | Viewer action callbacks (for 'handleUIEvents').
  , udViewerActions   :: !ViewerActions
    -- | Opaque validated command surface used by Ellie confirmation dispatch.
  , udCommandSurface  :: !CommandSurface
    -- | Our agent first\/last name (for 'handleUIEvents').
  , udMyFirstName     :: !String
  , udMyLastName      :: !String
    -- | Avatar-editor panel state (for 'handleAvatarEditorEvent').
  , udAvatarEditorState :: !AvatarEditorState
    -- | UI rebuild throttle counter; reset to @0@ on user interaction so
    -- the next frame rebuilds the panel command list for responsiveness.
  , udUiThrottleRef   :: !(IORef Int)
    -- | Active parcel-music stream URL ref (committed alongside worker
    -- play\/stop).
  , udParcelStreamRef :: !(IORef (Maybe String))
    -- | Audio worker (out-of-process); 'Nothing' when audio is disabled.
  , udAudioWorker     :: !(Maybe AudioWorker)

    -- == Crash diagnostic. NEVER REMOVE.
    -- | @pokePhase@ closure over @crashPhasePtr@ in main; called with @7@
    -- (after the event handlers), same point\/order as the original.
  , udPokePhase       :: !(Int -> IO ())

    -- == Per-frame read-only scalars (built fresh each frame in main).
    -- | Frame counter (drives the every-60-frame volume sync).
  , udFrameCount      :: !Int
  }

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Run the full UI-event-dispatch block over @uiEvents@. Purely
-- side-effecting; returns @()@.
--
-- Verbatim from @app\/OpenGirl.hs:6491-6610@.
runUIEventDispatch :: UIEventDispatchCtx -> [UIEvent] -> IO ()
runUIEventDispatch UIEventDispatchCtx{..} uiEvents0 = do
  -- The Get up key (WndProc only sets the request) arrives as a click on the status bar's Get up
  -- button (7019): one action, one handler, and it counts as user activity like a click.
  getUpKey <- atomicModifyIORef' (gsGetUpRequested udGuiState) (\r -> (False, r))
  let uiEvents = [ButtonClicked 7019 | getUpKey] ++ uiEvents0
  let guiState = udGuiState
      mAudioWorker = udAudioWorker
      parcelStreamRef = udParcelStreamRef
      uiThrottleRef = udUiThrottleRef
      avatarEditorState = udAvatarEditorState
      viewerActions = udViewerActions
      commandSurface = udCommandSurface
      myFirstName = udMyFirstName
      myLastName = udMyLastName
      frameCount = udFrameCount
  processUIEvents guiState uiEvents
  processEllieEvents commandSurface (gsEllie guiState) uiEvents
  handleUIEvents guiState viewerActions myFirstName myLastName uiEvents
  -- Agent panel events
  mapM_ (\ev -> handleAvatarEditorEvent avatarEditorState ev >> pure ()) uiEvents
  udPokePhase 7  -- after event handlers
  -- Reset throttle on user interaction for responsive feedback
  when (not (null uiEvents)) $
    writeIORef uiThrottleRef 0

  -- Reset activity timer on user interaction; check auto-AFK
  when (not (null uiEvents)) $ do
    now <- getCurrentTime
    writeIORef (gsLastActivity guiState) now
    -- If user interacts while auto-AFK'd, clear away mode
    away <- readIORef (gsAwayMode guiState)
    autoAfk <- readIORef (gsAutoAfkMinutes guiState)
    when (away && autoAfk > 0) $
      writeIORef (gsAwayMode guiState) False
  -- Check auto-AFK every frame (cheap: just compare times)
  do autoAfk <- readIORef (gsAutoAfkMinutes guiState)
     when (autoAfk > 0) $ do
       now <- getCurrentTime
       lastAct <- readIORef (gsLastActivity guiState)
       away <- readIORef (gsAwayMode guiState)
       let idleSecs = round (diffUTCTime now lastAct) :: Int
       when (not away && idleSecs >= autoAfk * 60) $
         writeIORef (gsAwayMode guiState) True

  -- (World-map block fetch: G5 M5b moved it to Viewer.GUI.WorldMap.renderWorldMapPanel, which fetches
  -- the range it DRAWS. This block reset the map centre to our region on every fetch, so a search hit,
  -- "Show on map" or pan snapped back the next frame.)

  -- Handle parcel music controls (needs audio worker)
  forM_ uiEvents $ \evt -> case evt of
    -- Menu-bar MUS button: PLAY/STOP toggle for parcel music. Turning ON must
    -- actually START the stream (if a URL exists) then restore volume — just
    -- setting the volume does nothing if no stream is running (which is why the
    -- button looked dead). Turning OFF silences it: the worker IGNORES
    -- STOP_STREAM (music is "sticky"), so off = drop the stream volume to 0; the
    -- stream stays running silently (instant, no re-buffer). gsParcelMusicMuted
    -- mirrors the off-state so the button colour (red=off/green=on) stays right,
    -- and the periodic sync below honours it.
    ButtonClicked 7012 -> do
      -- ALWAYS flip the mute flag first, so the button colour responds on every
      -- click (red=off/green=on) even when there's no playable stream. Then act:
      -- OFF = silence (worker ignores STOP, so volume 0); ON = START the stream
      -- (if a URL exists) and restore volume. (No audible result if the parcel's
      -- stream URL is dead, but the toggle still works.)
      modifyIORef' (gsParcelMusicMuted guiState) not
      muted    <- readIORef (gsParcelMusicMuted guiState)
      music    <- readIORef (gsMusicVolume guiState)
      musicUrl <- readIORef (gsParcelMusicURL guiState)
      let url = unpack musicUrl
      case mAudioWorker of
        Nothing -> pure ()
        Just worker ->
          if muted
            then do
              workerSetVolume worker 0.0
              writeIORef (gsMusicPlaying guiState) False
            else do
              unless (null url) $ do
                workerPlayStream worker url
                writeIORef parcelStreamRef (Just url)
              writeIORef (gsMusicPlaying guiState) (not (null url))
              workerSetVolume worker music
    -- Music player panel: Play/Stop
    ButtonClicked 19100 -> case mAudioWorker of
      Nothing -> pure ()
      Just worker -> do
        playing <- readIORef (gsMusicPlaying guiState)
        muted <- readIORef (gsParcelMusicMuted guiState)
        if playing && not muted
          then do
            workerStopStream worker
            writeIORef parcelStreamRef Nothing
            writeIORef (gsMusicPlaying guiState) False
          else do
            musicUrl <- readIORef (gsParcelMusicURL guiState)
            let url = unpack musicUrl
            unless (null url || muted) $ do
              workerPlayStream worker url
              writeIORef parcelStreamRef (Just url)
              writeIORef (gsMusicPlaying guiState) True
    -- Music player panel: Mute toggle
    ButtonClicked 19102 -> case mAudioWorker of
      Nothing -> pure ()
      Just worker -> do
        modifyIORef' (gsParcelMusicMuted guiState) not
        muted <- readIORef (gsParcelMusicMuted guiState)
        if muted
          then do
            workerStopStream worker
            writeIORef parcelStreamRef Nothing
            writeIORef (gsMusicPlaying guiState) False
          else do
            musicUrl <- readIORef (gsParcelMusicURL guiState)
            let url = unpack musicUrl
            unless (null url) $ do
              workerPlayStream worker url
              writeIORef parcelStreamRef (Just url)
              writeIORef (gsMusicPlaying guiState) True
    -- Music player panel: Volume slider
    SliderChanged 19101 val -> case mAudioWorker of
      Nothing -> pure ()
      Just worker -> do
        let vol = max 0.0 (min 1.0 val)
        writeIORef (gsMusicVolume guiState) vol
        workerSetVolume worker vol
    _ -> pure ()
  -- Sync the three volume levels to the audio worker every ~60 frames. This
  -- picks up Preferences-panel slider changes (Master/Music/SFX) and /vol, and
  -- applies the user's saved volumes shortly after the worker spawns. Master is
  -- the engine-wide gain; Music is the parcel-stream per-source gain; SFX is the
  -- one-shot gain — see Audio.WorkerMain.
  when (frameCount `mod` 60 == 0) $ case mAudioWorker of
    Nothing -> pure ()
    Just worker -> do
      master <- readIORef (gsMasterVolume guiState)
      music  <- readIORef (gsMusicVolume guiState)
      sfx    <- readIORef (gsSfxVolume guiState)
      musicMuted <- readIORef (gsParcelMusicMuted guiState)
      workerSetMaster worker master
      workerSetVolume worker (if musicMuted then 0.0 else music)
      workerSetSfx worker sfx
-- INLINABLE (not INLINE): ~120-LOC body, 1x/frame; force-inlining into main was
-- a build-OOM driver, ~no perf benefit. UI event dispatch, not TP-scene-resolve.
{-# INLINABLE runUIEventDispatch #-}
