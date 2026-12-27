{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Viewer.Frame.UIEventTail
--
-- Phase 0F Wave 9 extraction (2026-05-27) — function-driven peak lever
-- against the @app\/OpenGirl.hs@ main do-block @-O2@ codegen heap peak
-- (the ~6700-line do-block OOMs at codegen on memory-constrained
-- machines; lifting coarse once-per-frame blocks out of @main@ and
-- marking them @{-# INLINABLE #-}@ lets GHC decline to re-inline the
-- large bodies back into @main@, which was the build-OOM cause).
--
-- == Scope of this wave
--
-- Wave 9 lifts the UI-event /tail/ block out of the @app\/OpenGirl.hs@
-- main do-block (verbatim from @app\/OpenGirl.hs:6513-6554@, the
-- @lastInput <- getLastInputText@ line through the handler of the old
-- mesh-upload button). It runs, in order:
--
--   1. 'getLastInputText' + 'processAreaSearchEvents' (area-search panel
--      events; derender callback via 'guiDerender').
--   2. 'handleInventoryEvents' (inventory panel events).
--
-- (The old mesh-upload button was here until 2026-12-22. It sent a model
-- without showing a price. The new window has its events in
-- "Viewer.GUI.UploadPanel".)
--
-- The block is purely side-effecting: every binding it introduces is
-- scoped inside a nested @do@\/@case@\/@forM_@ and nothing escapes to
-- @main@ downstream, so 'runUIEventTail' returns @()@. @uiEvents@ is the
-- only per-frame input; everything else is borrowed across-frame state
-- threaded via the Ctx.
--
-- == /CRITICAL — DO NOT RE-INTRODUCE these bugs/
--
-- > **No 'forkIO' anywhere** since the old mesh-upload button is gone.
--
-- > **'paletteInvalidQueueRef' is NOT touched here.** This block does
-- > not reference palette state at all.
--
-- > **No @pokePhase@ inside this block.** @pokePhase 8@ lives at
-- > @~6577@, AFTER this cut, and stays in @main@.
--
-- == Effect-ordering preservation
--
-- The statements fire in exactly the original order: area-search events
-- → inventory events.
--
-- == GHC INLINE discipline
--
-- 'runUIEventTail' carries @{-# INLINABLE #-}@ (NOT @{-# INLINE #-}@).
-- The whole point of this wave is that @INLINABLE@ lets GHC decline to
-- inline the body back into @main@ (force-inlining was the build-OOM
-- driver); the body runs 1x\/frame so there is ~no perf cost to an
-- out-of-line call.
--
module Viewer.Frame.UIEventTail
  ( -- * Context (all borrowed-state inputs)
    UIEventTailCtx(..)
    -- * Entry point
  , runUIEventTail
  ) where

import Data.IORef
import Control.Monad (unless)
import qualified Data.Map.Strict as Map

import Viewer.UITypes (UIEvent(..))
import Viewer.UIFFI (getLastInputText)
import Viewer.UdpCircuit (UdpConfig, sendRequestObjectProperties)
import qualified Viewer.NetworkReplay as NetReplay
import Viewer.Login (SimConnection(..))

import Viewer.GUI.AreaSearch (AreaSearchState(..), processAreaSearchEvents)
import Viewer.InventoryHandler (handleInventoryEvents, InvActions)
import Viewer.GUI.RLVPanel (processRLVEvents)
import Viewer.RLVState (RLVStateData)
import Viewer.GUI.PanelState
  ( GUIState
  , InventoryState
  , guiDerender
  )

-- ---------------------------------------------------------------------------
-- UIEventTailCtx — all inputs to the UI-event-tail block
-- ---------------------------------------------------------------------------

-- | Bundle of every input the UI-event-tail block reads. Built fresh
-- each frame in @app\/OpenGirl.hs@ main.
--
-- All fields are /borrowed/ — the caller retains ownership.
-- 'runUIEventTail' allocates and frees nothing of its own.
data UIEventTailCtx = UIEventTailCtx
  { -- | Area-search panel state (for 'processAreaSearchEvents').
    utAreaSearchState :: !AreaSearchState
    -- | GUI state aggregate (derender callback).
  , utGuiState        :: !GUIState
    -- | Inventory panel state (for 'handleInventoryEvents').
  , utInvState        :: !InventoryState
    -- | UDP circuit config (for 'handleInventoryEvents').
  , utUdpCfg          :: !UdpConfig
    -- | The item menu's Teleport / Play / Stop routes (for 'handleInventoryEvents';
    -- built once in @app\/OpenGirl.hs@, lane-OUTFIT A1).
  , utInvActions      :: !InvActions
    -- | Capability URL map (inventory caps).
  , utCaps            :: !(Map.Map String String)
    -- | Sim connection; only @scAgentId@ is read (our agent UUID, for
    -- 'handleInventoryEvents').
  , utSc              :: !SimConnection
    -- | Our agent first\/last name (for 'handleInventoryEvents').
  , utMyFirstName     :: !String
  , utMyLastName      :: !String
    -- | RLV restriction state — consumer for the relocated RLV panel (B1).
  , utRlvStateData    :: !RLVStateData
  }

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Run the UI-event-tail block over @uiEvents@. Purely side-effecting;
-- returns @()@.
--
-- Verbatim from @app\/OpenGirl.hs:6513-6554@.
runUIEventTail :: UIEventTailCtx -> [UIEvent] -> IO ()
runUIEventTail UIEventTailCtx{..} uiEvents = do
  let areaSearchState = utAreaSearchState
      guiState        = utGuiState
      invState        = utInvState
      udpCfg          = utUdpCfg
      caps            = utCaps
      sc              = utSc
      myFirstName     = utMyFirstName
      myLastName      = utMyLastName

  -- Area Search names: updateSearch fills asNeedNameReq with <= 10 not-yet-requested UUIDs per update (every 10
  -- frames while the panel is open, each UUID once), but nothing ever SENT them, so every row read "(unknown)".
  -- Send RequestObjectPropertiesFamily for that batch; the reply already fills gsObjectNames. Change-driven and
  -- capped by updateSearch; no network under replay (the replay egress guard would VOID the leg).
  pendNames <- readIORef (asNeedNameReq areaSearchState)
  unless (null pendNames) $ do
    writeIORef (asNeedNameReq areaSearchState) []
    replayOn <- NetReplay.isReplayActive
    unless replayOn $ mapM_ (sendRequestObjectProperties udpCfg) pendNames
  lastInput <- getLastInputText
  processAreaSearchEvents areaSearchState uiEvents
    lastInput
    (\localId -> guiDerender guiState localId)
    (\_ -> pure ())

  -- B1: RLV panel consumer (relocated to the 33000 band; previously had none).
  processRLVEvents utRlvStateData uiEvents

  -- Handle inventory events
  handleInventoryEvents guiState invState udpCfg utInvActions caps (scAgentId sc) myFirstName myLastName uiEvents
-- INLINABLE (not INLINE): coarse once-per-frame body; force-inlining into main was
-- a build-OOM driver, ~no perf benefit. UI event tail, not TP-scene-resolve.
{-# INLINABLE runUIEventTail #-}
