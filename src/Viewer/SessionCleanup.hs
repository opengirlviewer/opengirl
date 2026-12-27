{-# LANGUAGE BangPatterns #-}
-- | Session cleanup: TP restart (fast path) and normal logout.
-- Extracted from OpenGirl.hs Phase 0E.
module Viewer.SessionCleanup
  ( CleanupContext(..)
  , sessionCleanup
  ) where

import Viewer.LaunchManifest (maskUserPath)
import Data.IORef
import Data.Word (Word8)
import Foreign.Ptr (Ptr)
import Foreign.Marshal.Alloc (free)
import Foreign.C.String (withCWString)
import Control.Exception (SomeException, try)
import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (atomically, readTVar, writeTVar)
import System.IO (hFlush, stdout)
import System.Exit (exitSuccess)
import System.Environment (getExecutablePath)
import Viewer.ReplayProcess (spawnProcess)
import qualified Data.Map.Strict as Map
import qualified Viewer.ReplaySocket as NS
import Linear (M44)

import LLCommon.UUID (LLUUID)
import LLImage.OpenJPEG (stopJ2KDecoding)
import Renderer.MeshBuffersFFI (MeshBuffersH)
import Viewer.Skinning.PaletteEngine (PalEntry, palPtr)  -- Stage B
import Renderer.Types (BufferHandle, MaterialHandle)
import Renderer.FFI (rendererDestroyBuffer, rendererDestroyMaterial, rendererShutdown)
import Viewer.MeshCache (MeshCache, stopShadowDemandWaiter)
import Viewer.TextureCache (TextureCache, dropWaitingTextures)
import Viewer.Win32 (HWND, HINSTANCE, destroyWindow, unregisterClass)
import Viewer.Login (SimConnection(..))
import Viewer.UdpCircuit (UdpConfig(..), sendLogoutRequest, storedRawAtLogout)
import Viewer.EventQueueManager (stopEventQueue)
import Viewer.TeleportFFI (teleportIsActive)
import Viewer.Login (clearCircuitState)
import Viewer.GUI.PanelState (GUIState(..), savePanelState, savePreferences, saveDockLayout,
                              saveHistoriesTold, saveWorldWindowRect)
import Viewer.GUI.UploadPanel (closeUploadPanel)
import Audio.WorkerClient (AudioWorker, workerShutdown)
import Audio.SoundCache (ActiveSounds, stopAllActiveSounds)
import Viewer.SmallFileWriter (swDrainFinal)

-- | All state needed for session cleanup.
data CleanupContext = CleanupContext
  { cuMeshCache           :: !MeshCache
  , cuTextureCache        :: !TextureCache
  , cuTpRestartingRef     :: !(IORef Bool)
  , cuTpLog               :: !(String -> IO ())
  , cuUdpCfg              :: !UdpConfig
  , cuGuiState            :: !GUIState
  , cuHudPosOffsetsRef    :: !(IORef (Map.Map Word8 (Float, Float)))
  , cuSaveHudOffsets      :: !(FilePath -> Map.Map Word8 (Float, Float) -> IO ())
  , cuRemovePidFile       :: !(IO ())
  , cuDcArray             :: !(Ptr ())
  , cuFreeHudDraws        :: !(IO ())
  , cuSdcArray            :: !(Ptr ())
  , cuBonePalettePtr      :: !(Ptr Float)
  , cuPerMeshPaletteCache :: !(IORef (Map.Map (MeshBuffersH, LLUUID) PalEntry))
  , cuDeferredDestroyRef  :: !(IORef [(Int, IO ())])
  , cuActiveSoundsRef     :: !ActiveSounds
  , cuAudioWorker         :: !(Maybe AudioWorker)
  , cuEqgStopRef          :: !(IORef (Maybe (IORef Bool)))
  , cuPrimMat             :: !MaterialHandle
  , cuAvatarMat           :: !MaterialHandle
  , cuGroundMat           :: !MaterialHandle
  , cuCubeVB              :: !BufferHandle
  , cuCubeIB              :: !BufferHandle
  , cuCylVB               :: !BufferHandle
  , cuCylIB               :: !BufferHandle
  , cuSphVB               :: !BufferHandle
  , cuSphIB               :: !BufferHandle
  , cuPriVB               :: !BufferHandle
  , cuPriIB               :: !BufferHandle
  , cuGroundVB            :: !BufferHandle
  , cuGroundIB            :: !BufferHandle
  , cuHwnd                :: !HWND
  , cuHInst               :: !HINSTANCE
  , cuSc                  :: !SimConnection
  }

-- | Run session cleanup: either fast TP restart or full clean logout.
{-# INLINE sessionCleanup #-}
sessionCleanup :: CleanupContext -> IO ()
sessionCleanup ctx = do
  let tpLog = cuTpLog ctx
      udpCfg = cuUdpCfg ctx
      guiState = cuGuiState ctx
  restarting <- readIORef (cuTpRestartingRef ctx)
  tpLog $ "[CLEANUP] restarting=" ++ show restarting

  if restarting
    then do
      -- === FAST PATH: TP restart ===
      -- Don't cleanup engine resources — process is about to exit.
      -- Touching GHC heap (IORef reads, Haskell Map traversals) risks
      -- the same AV crash we're trying to avoid. Keep it minimal.
      tpLog "[CLEANUP] Fast shutdown for TP restart"
      -- Stop recv thread so socket can be closed
      atomically $ writeTVar (ucCircuitAlive udpCfg) False
      threadDelay 50000  -- 50ms
      -- Save GUI state (small, safe)
      _ <- try (do
        savePanelState guiState "gui_state.txt"
        savePreferences guiState "preferences.txt"
        saveDockLayout (gsDockLayout guiState) "dock_layout.txt"
        rawCopiesGo <- storedRawAtLogout udpCfg   -- before the histories are read
        chatMsgs <- readIORef (gsChatMessages guiState)
        imSessions <- readIORef (gsIMSessions guiState)
        saveHistoriesTold chatMsgs "chat_history.txt" imSessions "im_history.txt" >>= rawCopiesGo
        hudOffsets' <- readIORef (cuHudPosOffsetsRef ctx)
        cuSaveHudOffsets ctx "hud_places.json" hudOffsets'
        -- WINDOW RECT (backlog d): the successor process restores this rect (drained below before it spawns).
        saveWorldWindowRect "tp-restart" (cuHwnd ctx)
        ) :: IO (Either SomeException ())
      -- Spawn new process and exit immediately.
      -- Do NOT call rendererShutdown — it touches corrupted heap and AVs.
      -- The OS will reclaim all GPU/window resources when the process exits.
      cuRemovePidFile ctx
      exePath' <- getExecutablePath
      tpLog $ "[TP-RESTART] Spawning: " ++ maskUserPath exePath'
      hFlush stdout
      -- [SMALLFILE-WRITER] 2026-11-05: the successor reads these files at startup: every queued write lands (or
      -- is named as lost, at most 5 s) BEFORE it starts, and this process writes nothing after (sealed; the
      -- "Exiting" line below reaches stdout only).
      swDrainFinal 5000 "tp-restart"
      _ <- spawnProcess exePath' ["--tp-resume", "+RTS", "-xn", "-qg", "-RTS"]
      tpLog "[TP-RESTART] Exiting old process NOW"
      hFlush stdout
      exitSuccess

    else do
      -- === NORMAL PATH: clean logout ===
      -- First of all, so that a decode which has started is over long before the process ends.
      stopJ2KDecoding
      dropWaitingTextures (cuTextureCache ctx)
      tpLog "[LOGOUT] 1-free"
      free (cuDcArray ctx)
      cuFreeHudDraws ctx
      free (cuSdcArray ctx)
      free (cuBonePalettePtr ctx)
      tpLog "[LOGOUT] 2-palettes"
      perMeshPalettes <- readIORef (cuPerMeshPaletteCache ctx)
      mapM_ (free . palPtr) (Map.elems perMeshPalettes)
      deferredQ' <- readIORef (cuDeferredDestroyRef ctx)
      mapM_ snd deferredQ'
      writeIORef (cuDeferredDestroyRef ctx) []
      tpLog "[LOGOUT] 3-audio"
      stopAllActiveSounds (cuActiveSoundsRef ctx)
      case cuAudioWorker ctx of
        Just worker -> do workerShutdown worker
                          tpLog "[LOGOUT] audio done"
        Nothing -> return ()
      tpLog "[LOGOUT] 4-eqg"
      stopEventQueue (cuEqgStopRef ctx)
      tpLog "[LOGOUT] 5-save"
      savePanelState guiState "gui_state.txt"
      savePreferences guiState "preferences.txt"
      saveDockLayout (gsDockLayout guiState) "dock_layout.txt"
      rawCopiesGo <- storedRawAtLogout udpCfg   -- before the histories are read
      chatMsgs <- readIORef (gsChatMessages guiState)
      imSessions <- readIORef (gsIMSessions guiState)
      saveHistoriesTold chatMsgs "chat_history.txt" imSessions "im_history.txt" >>= rawCopiesGo
      hudOffsets' <- readIORef (cuHudPosOffsetsRef ctx)
      cuSaveHudOffsets ctx "hud_places.json" hudOffsets'
      -- WINDOW RECT (backlog d): the window still exists here (destroyed at 10-window below).
      saveWorldWindowRect "exit" (cuHwnd ctx)
      cuRemovePidFile ctx
      tpLog "[LOGOUT] 6-circuit"
      isTp <- teleportIsActive
      alv <- atomically $ readTVar (ucCircuitAlive udpCfg)
      tpLog $ "[LOGOUT] teleporting=" ++ show isTp ++ " alive=" ++ show alv
      tpLog "[LOGOUT] Stopping recv thread..."
      atomically $ writeTVar (ucCircuitAlive udpCfg) False
      threadDelay 100000  -- 100ms for recv loop to exit
      tpLog "[LOGOUT] Sending LogoutRequest..."
      _ <- try (sendLogoutRequest udpCfg) :: IO (Either SomeException ())
      tpLog "[LOGOUT] LogoutRequest done"
      -- Every one of these is a foreign call that `timeout` cannot interrupt,
      -- so the only thing that makes them safe is being able to SAY which one
      -- we are in: one line used to cover this whole block, and the shutdown
      -- watchdog can only name a step that was stamped.
      --
      -- And the last line below is `tpLog`, not `putStrLn`, deliberately.
      -- `LocalDir\tp_diag.log` on the owner's box ends three separate
      -- sessions at "Destroying renderer resources..." — which reads exactly
      -- like a hang in the renderer teardown and is not one: every clean exit
      -- looked that way, because the final "Done." was a bare putStrLn and
      -- never reached the durable log. A completion line is what makes the
      -- absence of one mean something (2026-09-14).
      tpLog "[LOGOUT] Destroying renderer resources..."
      clearCircuitState
      -- The upload window, if it is open: its threads end, and its pictures leave the engine while there is one.
      closeUploadPanel (gsUploadPanel guiState)
      tpLog "[LOGOUT] 7-materials"
      rendererDestroyMaterial (cuPrimMat ctx)
      rendererDestroyMaterial (cuAvatarMat ctx)
      rendererDestroyMaterial (cuGroundMat ctx)
      tpLog "[LOGOUT] 8-buffers"
      rendererDestroyBuffer (cuCubeVB ctx)
      rendererDestroyBuffer (cuCubeIB ctx)
      rendererDestroyBuffer (cuCylVB ctx)
      rendererDestroyBuffer (cuCylIB ctx)
      rendererDestroyBuffer (cuSphVB ctx)
      rendererDestroyBuffer (cuSphIB ctx)
      rendererDestroyBuffer (cuPriVB ctx)
      rendererDestroyBuffer (cuPriIB ctx)
      rendererDestroyBuffer (cuGroundVB ctx)
      rendererDestroyBuffer (cuGroundIB ctx)
      tpLog "[LOGOUT] 9-shadow-demand-join"
      stopShadowDemandWaiter (cuMeshCache ctx)
      tpLog "[LOGOUT] 9-engine-shutdown"
      rendererShutdown
      tpLog "[LOGOUT] 10-window"
      destroyWindow (cuHwnd ctx)
      withCWString "OpenGirlWorld" $ \classNameW2 ->
        unregisterClass classNameW2 (cuHInst ctx)
      tpLog "[LOGOUT] 11-socket"
      NS.close (scUdpSocket (cuSc ctx))
      cuRemovePidFile ctx
      tpLog "[LOGOUT] Done."
      -- [SMALLFILE-WRITER] 2026-11-05 (Envy ruling 1): the last step. At most 5 s for every queued chat / IM / tp_diag
      -- line and HUD cache save; on a timeout the leftovers are printed as LOST by path, and this process writes
      -- nothing after (sealed). Every path after cleanup exits the process (OpenGirl.hs session end).
      swDrainFinal 5000 "logout"
