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
-- @lastInput <- getLastInputText@ line through the mesh-upload
-- @ButtonClicked 14020@ handler's trailing @_ -> pure ()@). It runs,
-- in order:
--
--   1. 'getLastInputText' + 'processAreaSearchEvents' (area-search panel
--      events; derender callback via 'guiDerender').
--   2. 'handleInventoryEvents' (inventory panel events).
--   3. The mesh-upload button (@ButtonClicked 14020@): reads
--      'gsMeshUpload', and on a loaded model + present
--      @NewFileAgentInventory@ cap builds an 'UploadRequest' and FORKS a
--      thread (via 'forkIO') that runs 'uploadMesh' and writes
--      results back to 'musLoading' \/ 'musError' (+ logs).
--
-- The block is purely side-effecting: every binding it introduces is
-- scoped inside a nested @do@\/@case@\/@forM_@ and nothing escapes to
-- @main@ downstream, so 'runUIEventTail' returns @()@. @uiEvents@ is the
-- only per-frame input; everything else is borrowed across-frame state
-- threaded via the Ctx.
--
-- == /CRITICAL — DO NOT RE-INTRODUCE these bugs/
--
-- > **The mesh-upload 'forkIO' is preserved VERBATIM.** It is an
-- > intentional async upload: the forked thread runs 'uploadMesh' then
-- > writes results to @musLoading@ \/ @musError@ and logs. It captures
-- > @mus@ (from @gsMeshUpload guiState@), @guiState@, @capUrl@ and
-- > @uploadReq@ — all threaded through this Ctx so the closure still
-- > compiles. No /new/ 'forkIO' is added.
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
-- → inventory events → mesh-upload button (per-event @forM_@).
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
import Control.Monad (forM_, unless)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

import Control.Concurrent (forkIO)

import Viewer.UITypes (UIEvent(..))
import Viewer.UIFFI (getLastInputText)
import Viewer.UdpCircuit (UdpConfig, sendRequestObjectProperties)
import qualified Viewer.NetworkReplay as NetReplay
import Viewer.Login (SimConnection(..))

import Viewer.Mesh.Upload (uploadMesh, UploadRequest(..))
import Viewer.Mesh.Types (MeshModel(..), MeshLODSet(..))

import Viewer.GUI.AreaSearch (AreaSearchState(..), processAreaSearchEvents)
import Viewer.InventoryHandler (handleInventoryEvents, InvActions)
import Viewer.GUI.RLVPanel (processRLVEvents)
import Viewer.RLVState (RLVStateData)
import Viewer.GUI.PanelState
  ( GUIState
  , InventoryState
  , guiDerender, guiLog, guiLogInfo, guiLogWarn
  , gsMeshUpload, musModel, musPhysicsShape, musLoading, musError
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
    -- | GUI state aggregate (derender callback, log helpers,
    -- mesh-upload state via 'gsMeshUpload').
  , utGuiState        :: !GUIState
    -- | Inventory panel state (for 'handleInventoryEvents').
  , utInvState        :: !InventoryState
    -- | UDP circuit config (for 'handleInventoryEvents').
  , utUdpCfg          :: !UdpConfig
    -- | The item menu's Teleport / Play / Stop routes (for 'handleInventoryEvents';
    -- built once in @app\/OpenGirl.hs@, lane-OUTFIT A1).
  , utInvActions      :: !InvActions
    -- | Capability URL map (inventory caps + @NewFileAgentInventory@
    -- mesh-upload cap).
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

  -- Handle mesh upload button
  forM_ uiEvents $ \evt -> case evt of
    ButtonClicked 14020 -> do
      let mus = gsMeshUpload guiState
      mModel <- readIORef (musModel mus)
      case mModel of
        Nothing -> guiLogWarn guiState "[MeshUpload] No mesh loaded"
        Just model -> do
          case Map.lookup "NewFileAgentInventory" caps of
            Nothing -> guiLogWarn guiState "[MeshUpload] This region does not offer mesh upload right now"
            Just capUrl -> do
              mPhys <- readIORef (musPhysicsShape mus)
              let uploadReq = UploadRequest
                    { urName = mmName model
                    , urDescription = "Uploaded via OpenGirl"
                    , urLODs = MeshLODSet model Nothing Nothing Nothing Nothing
                    , urPhysics = mPhys
                    }
              guiLogInfo guiState "[MeshUpload] Starting upload..."
              writeIORef (musLoading mus) True
              _ <- forkIO $ do
                result <- uploadMesh capUrl uploadReq
                writeIORef (musLoading mus) False
                case result of
                  Left err -> do
                    writeIORef (musError mus) (Just (T.pack err))
                    guiLogWarn guiState $ "[MeshUpload] " ++ err
                  Right (assetId, invId) -> do
                    writeIORef (musError mus) Nothing
                    guiLogInfo guiState $ "[MeshUpload] Success! Asset: " ++ assetId
                    guiLog guiState $ "[MeshUpload] Inventory item: " ++ invId
              pure ()
    _ -> pure ()
-- INLINABLE (not INLINE): coarse once-per-frame body; force-inlining into main was
-- a build-OOM driver, ~no perf benefit. UI event tail, not TP-scene-resolve.
{-# INLINABLE runUIEventTail #-}
