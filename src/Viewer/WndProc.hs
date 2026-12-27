{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Window procedure: handles Win32 messages for input, camera, and UI.
module Viewer.WndProc
  ( makeWndProc
  , setKey
  , movementKeyAllowed
  , keptFromPanels
  , keyMoveLabel
  , takeOffDue
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Int (Int32, Int64)
import Data.Word (Word8, Word32)
import Data.Bits ((.&.))
import Control.Exception (finally)
import Control.Monad (forM, forM_, when, unless)
import Data.Maybe (catMaybes, isJust)
import Control.Concurrent.STM (atomically, readTVar)
import Foreign.C.String (peekCWStringLen, withCString)
import Foreign.C.Types (CWchar)
import Foreign.Ptr (Ptr, intPtrToPtr, nullPtr, wordPtrToPtr)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Storable (pokeByteOff, peekByteOff)
#ifdef BG_DEV_TOOLS
import System.Environment (lookupEnv)
#endif
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.HudVisibility (toggleHudsHidden)
import Viewer.UiHidden (hideUiFor, keepOpen, keyNeedsUi, showUi, toggleObjectText, uiIsHidden)
import Viewer.AutoRun (toggleAutoRun, stopAutoRun, startAutoRun, wTapCountRef, wTapStep)
import Renderer.FFI (rendererNotifyResize, rendererForwardWndProc, rendererCaptureScreenshot,
  rendererImGuiWantsMouse, rendererImGuiWantsKeyboard,
  rendererImGuiWantsTextInput,
  rendererToggleImGui)
#ifdef BG_DEV_TOOLS
import Renderer.FFI (rendererCaptureGBuffer)   -- [DEVTOOLS] C4: the G-buffer capture is dev flavor only
#endif
import Viewer.Camera (InputState(..), CameraState(..), Vec3,
  camLocked, camPos, camYaw, camPitch, camDist, camFocus, camFirstPerson,
  engineToSLPos, radians, cameraFramingLine)
import Viewer.CameraDefaults (defaultCameraDefaults, cdAngle, cdDistance, followPitchForViewAngle)
import Viewer.UdpCircuit (UdpConfig(..))
import Viewer.Win32
import Viewer.Splash (splashWorldPaint, splashTeleportNoteKey, splashCoversWorld)
import qualified Viewer.NetworkReplay as NetReplay
import qualified Viewer.GUI.Broadcast as Broadcast
import qualified Audio.Broadcast.Client as BroadcastClient
import Viewer.GUI.PanelState
  ( GUIState(..)
  , guiCloseContextMenu
  , guiTogglePanel
  , closeFocusedPanelByToggleId
  )
import Viewer.GUI.UploadPanel (dropFiles)
import Viewer.UIFFI (getFocusedWindowId)
#ifdef BG_DEV_TOOLS
import qualified Viewer.AnnotationTool as Annot
#endif

-- ================================================================
-- FPS mouselook (F4) — cursor capture FFI
-- ================================================================
-- Classic shooter-style capture: hide the OS pointer and snap it back to the
-- client-rect center every WM_MOUSEMOVE so the mouse never leaves the window
-- and the raw delta (mx/my - center) feeds the SAME yaw/pitch path the RMB-drag
-- uses (Camera.updateCamera consumes isMouseDX/DY). These live here (not in
-- Viewer.Win32) so the whole mouselook feature is self-contained.

foreign import ccall "renderer_set_cursor_hidden"
  c_rendererSetCursorHidden :: Word8 -> IO ()

foreign import ccall "SetCursorPos"
  c_SetCursorPos :: Int32 -> Int32 -> IO Int32

foreign import ccall "ClientToScreen"
  c_ClientToScreen :: HWND -> Ptr Int32 -> IO Int32

-- | Client-rect center in client coordinates. Used both as the recenter target
-- (via ClientToScreen → SetCursorPos) and as the delta origin in WM_MOUSEMOVE.
clientCenter :: HWND -> IO (Int32, Int32)
clientCenter hwnd = do
  (_, _, r, b) <- getClientRect hwnd
  return (r `div` 2, b `div` 2)

-- | Warp the OS cursor to the client-rect center (screen coords). Called on
-- mouselook enable and after every captured move so deltas stay window-relative.
recenterCursor :: HWND -> IO ()
recenterCursor hwnd = do
  (cx, cy) <- clientCenter hwnd
  allocaBytes 8 $ \p -> do          -- POINT { LONG x; LONG y; }
    pokeByteOff p 0 cx
    pokeByteOff p 4 cy
    _ <- c_ClientToScreen hwnd p
    sx <- peekByteOff p 0 :: IO Int32
    sy <- peekByteOff p 4 :: IO Int32
    _ <- c_SetCursorPos sx sy
    return ()

-- ================================================================
-- Files dropped on the window (lane-UPLOAD 2026-12-22)
-- ================================================================

foreign import ccall "DragAcceptFiles"
  c_DragAcceptFiles :: HWND -> Int32 -> IO ()

foreign import ccall "DragQueryFileW"
  c_DragQueryFile :: Ptr () -> Word32 -> Ptr CWchar -> Word32 -> IO Word32

foreign import ccall "DragFinish"
  c_DragFinish :: Ptr () -> IO ()

-- | The paths of a WM_DROPFILES, and Windows gets its memory back. They come from outside: at most 2000 of them, and one that is
-- longer than a path of Windows can be (32,767 letters) is left out. Their only way is to the upload window, which opens a .glb
-- or a .gltf and shows the name of anything else.
takeDroppedFiles :: Ptr () -> IO [FilePath]
takeDroppedFiles dropped = named `finally` c_DragFinish dropped
  where
    named = do
      count <- c_DragQueryFile dropped 0xFFFFFFFF nullPtr 0
      -- A whole export folder can be dropped, and the model may be the last file in it. A name costs microseconds.
      catMaybes <$> forM (take (fromIntegral (min 2000 count)) [0 ..]) pathOf
    pathOf n = do
      letters <- c_DragQueryFile dropped n nullPtr 0
      if letters == 0 || letters > 32767
        then return Nothing
        else allocaArray (fromIntegral letters + 1) $ \buf -> do
          got <- c_DragQueryFile dropped n buf (letters + 1)
          if got == 0 then return Nothing else Just <$> peekCWStringLen (buf, fromIntegral (min got letters))

-- ================================================================
-- Window Procedure
-- ================================================================

{-# INLINE makeWndProc #-}
makeWndProc :: IORef Bool -> IORef Bool -> IORef InputState -> IORef (Maybe UdpConfig) -> IORef (Maybe (Int32, Int32)) -> IORef CameraState -> IORef (Int64, Int64) -> IORef (Maybe GUIState) -> IORef Bool -> IORef (Maybe (Int32, Int32)) -> IORef (Maybe (Int32, Int32)) -> IORef (Maybe (Int32, Int32, Int64)) -> IORef (Maybe (Int32, Int32, Int64)) -> IORef Int64 -> IORef Bool -> IORef (Maybe (Int32, Int32)) -> IORef Bool -> IORef Bool -> IORef Bool -> IORef Int -> IORef Int -> Bool -> WNDPROC
makeWndProc rendererReadyRef runningRef inputRef logoutRef pickRef cameraRef escRef guiStateRef flyingRef rightPickRef rightClickStartRef rightClickFirstRef leftClickFirstRef lastWPressRef runModeRef dblClickPickRef baselineDumpRef oracleDumpRef replayPausedRef replayStepRef focusAdvanceRef focusCycleActive hwnd msg wParam lParam = do
  -- Only forward to ImGui after renderer is initialized (ImGui context exists)
  ready <- readIORef rendererReadyRef
  (imguiMouse, imguiKb, imguiText, imguiHandled) <- if ready
    then do
      wk <- rendererImGuiWantsKeyboard
      handled <- if keptFromPanels msg wParam lParam (wk /= 0)
        then return 0
        else rendererForwardWndProc hwnd msg wParam lParam
      wm <- rendererImGuiWantsMouse
      wt <- rendererImGuiWantsTextInput
      return (wm /= 0, wk /= 0, wt /= 0, handled /= 0)
    else return (False, False, False, False)
  -- [TPMIN] a fresh key-down (WM_KEYDOWN / WM_SYSKEYDOWN, not an auto-repeat: lParam bit 30) skips the
  -- teleport screen once its hint shows (Splash decides whether it is up). The key still goes on below.
  when ((msg == 0x0100 || msg == 0x0104) && lParam .&. 0x40000000 == 0) splashTeleportNoteKey
  -- Alt+D is free in our key table. Consume both normal/system key messages
  -- before movement handling; bit 30 suppresses repeat without a second toggle.
  djChord <- if ready && (msg == 0x0100 || msg == 0x0104 || msg == 0x0106) then do
    mgs <- readIORef guiStateRef
    case mgs of
      Nothing -> pure False
      Just gs -> do
        ctrl <- (<0) <$> c_GetKeyState 0x11
        alt <- (<0) <$> c_GetKeyState 0x12
        shift <- (<0) <$> c_GetKeyState 0x10
        let djKey = if msg==0x0106 && wParam>=97 && wParam<=122 then wParam-32 else wParam
        matches <- Broadcast.broadcastHotkey (gsBroadcast gs) (fromIntegral djKey) ctrl alt shift
        when (matches && msg/=0x0106 && lParam .&. 0x40000000 == 0) $
          Broadcast.toggleBroadcastPanel (gsBroadcast gs) (gsPanelOpen gs)
        pure matches
    else pure False
  -- WM_SETCURSOR (0x0020): the engine installs our OS-owned HCURSOR (or NULL
  -- during F4 capture). Consume TRUE so DefWindowProc cannot override it;
  -- non-client title bars/borders retain native Windows cursor handling.
  if djChord then return 0
  else if msg == 0x0020 && imguiHandled then return 1
  -- WM_IME_COMPOSITION (0x010F) with a result string: ImGui's handler already ran DefWindowProcW on it (which
  -- posts the WM_IME_CHARs) and returned TRUE; a second DefWindowProc below would post them again (one pick from
  -- Win+. or one CJK commit typed twice). Emoji fix 0, 2026-11-07.
  else if msg == 0x010F && imguiHandled then return 0
  -- WM_APP+0x6B9 (0x86B9): the dev G-buffer capture for tools that POST messages
  -- (tools/harness.py). A posted key carries no modifier state, so a posted bare F9 now
  -- toggles HUDs; this path is modifier-free and unreachable from the keyboard.
  -- Keyboard: Shift+F9. [DEVTOOLS] C4 (Envy READ 11-13): dev flavor only -- it writes the
  -- G-buffer to a hardcoded LocalDir/oracle on the user's disk, a dev capture, not a
  -- screenshot. In the user flavor the posted message falls through to DefWindowProc.
#ifdef BG_DEV_TOOLS
  else if msg == 0x86B9 then do
    withCString "LocalDir/oracle" $ \cdir -> rendererCaptureGBuffer cdir
    return 0
#endif
  -- WM_SYSCOMMAND / SC_KEYMENU with lParam 0 = a BARE Alt press and release. DefWindowProc would enter the
  -- Windows system-menu modal loop, which stalls the frame pump until Esc (measured 09-27 r4: +0 frames in
  -- 10 s after one bare Alt, +589 after Esc). Swallow only that. Alt+click camera (mouse messages), Alt+F4
  -- (SC_CLOSE), Alt+Enter and Alt+key hotkeys (WM_SYSKEYDOWN) never reach this branch.
  else if msg == 0x0112 && (wParam .&. 0xFFF0) == 0xF100 && lParam == 0 then return 0
  -- WM_WINDOWPOSCHANGED (0x0047) with SWP_FRAMECHANGED (0x0020): the engine just restyled the window (borderless
  -- <-> windowed). A caption that appears after the app icons were set draws none (probed 2026-09-28), so refresh
  -- them; then the usual DefWindowProc path, which still sends WM_SIZE / WM_MOVE. WINDOWPOS.flags is at offset 32.
  else if msg == 0x0047 && lParam /= 0 then do
    flags <- peekByteOff (intPtrToPtr lParam) 32 :: IO Word32
    when (flags .&. 0x0020 /= 0) $ refreshAppIcon hwnd
    handleMsg imguiMouse imguiKb imguiText
  else handleMsg imguiMouse imguiKb imguiText
  where
  -- Enter FPS mouselook: hide the OS pointer, grab capture, snap to center.
  -- Seeds isLastMouseX/Y to the center so the first captured move isn't a jump.
  -- Framing: force a true first-person view at the avatar's eye position by
  -- reusing the F2 first-person camera math (camFirstPerson = True + camDist ~0
  -- => computeCameraParams sits the camera AT camPos, the avatar eye). Level the
  -- pitch on entry so the look starts looking straight ahead. The prior
  -- camFirstPerson/camDist are stashed on InputState and restored on exit so F4
  -- doesn't clobber whatever 3rd-person framing the user had.
  enterMouseLook = do
    (cx, cy) <- clientCenter hwnd
    c_rendererSetCursorHidden 1  -- SetCursor(NULL), independent of rendered frames
    setCapture hwnd
    cam <- readIORef cameraRef
    modifyIORef' inputRef $ \s -> s
      { isMouseLook = True, isLastMouseX = cx, isLastMouseY = cy
      , isSavedFirstPerson = camFirstPerson cam
      , isSavedCamDist      = camDist cam }
    writeIORef cameraRef $ cam
      { camFirstPerson = True   -- camera AT avatar eye (first-person)
      , camDist        = 0.0    -- no orbit offset
      , camPitch       = 0.0 }  -- level look on entry
    recenterCursor hwnd
    putStrLn "[F4] Mouselook: ON (eye-height first-person; move mouse to look; F4/Esc to exit)"
    hFlush stdout
  -- Exit FPS mouselook: restore the pointer + normal ImGui mouse interaction,
  -- and put back the 3rd-person framing (camFirstPerson/camDist) saved on entry.
  exitMouseLook = do
    saved <- readIORef inputRef
    modifyIORef' cameraRef $ \c -> c
      { camFirstPerson = isSavedFirstPerson saved
      , camDist        = isSavedCamDist saved }
    modifyIORef' inputRef $ \s -> s { isMouseLook = False }
    releaseCapture
    c_rendererSetCursorHidden 0  -- restore current scaled HCURSOR; no ShowCursor counter
    putStrLn "[F4] Mouselook: OFF"
    hFlush stdout
  -- 2026-11-10 (review F5): forget an armed first Esc (lastEsc 0 = not armed; the frequency stays).
  disarmEsc = modifyIORef' escRef (\(_, f) -> (0, f))
  -- One log line per Esc decision: the per-key input rows check these, and a "the viewer
  -- quit" report can be read from the log.
  escLog s = putStrLn ("[ESC] " ++ s) >> hFlush stdout
  -- [UIHIDDEN] A key that opens or types into something brings a hidden UI back first, then does its job.
  handleMsg imguiMouse imguiKb imguiText = do
    away <- if msg == WM_KEYDOWN then uiIsHidden else pure False
    bringsBack <- if not away then pure False else do
      ctrlRec <- isCtrlDown <$> readIORef inputRef
      ctrlOS <- (< 0) <$> c_GetKeyState (fromIntegral VK_CONTROL)
      altOS <- (< 0) <$> c_GetKeyState 0x12
      pure (keyNeedsUi (ctrlRec || ctrlOS) altOS (fromIntegral wParam))
    let job = handleShown imguiMouse imguiKb imguiText
    if bringsBack then showUi "a key" >> readIORef guiStateRef >>= maybe job (`keepOpen` job) else job
  handleShown imguiMouse imguiKb imguiText = do
   mouseLookOn <- isMouseLook <$> readIORef inputRef
   uiHidden <- uiIsHidden
   -- 2026-12-11 (alpha 7): the log-out confirm's state, read only for an Enter key-down (the
   -- Enter guard below needs it; no other message pays for the read).
   logoutConfirmUp <- if msg == WM_KEYDOWN && wParam == VK_RETURN
     then readIORef guiStateRef >>= maybe (pure False) (readIORef . gsLogoutConfirmOpen)
     else pure False
   behindPicture <- if msg == WM_KEYDOWN && (wParam == VK_ESCAPE || logoutConfirmUp) then splashCoversWorld else pure False
   let -- [KEYS5] Left / Right outside replay: turn like A / D under the same gate as W / A / S / D
       -- (Envy 12-09 gate A: not imguiText; Ctrl + arrow = caret by word, never movement). In replay
       -- (scrub path not taken) and under that gate the key goes on to the default handler, as before.
       arrowTurnOrDefault replayActive
         | replayActive = defWindowProc hwnd msg wParam lParam
         | otherwise = do
             ctrlRec <- isCtrlDown <$> readIORef inputRef
             if not imguiText && movementKeyAllowed ctrlRec False wParam
               then do
                 modifyIORef' inputRef (setKey wParam True)
                 logKeyMove wParam lParam
                 return 0
               else defWindowProc hwnd msg wParam lParam
       -- Always clear key flags on release, even when ImGui has focus.
       -- Ignoring keyup caused sticky A/D keys (avatar stuck spinning).
       keyReleased = do
         modifyIORef' inputRef (setKey wParam False)
         when (wParam == VK_SHIFT) $ writeIORef shiftHeldRef False
         when (wParam == VK_PRIOR) $ writeIORef pgUpSinceRef 0   -- [KEYS5] the hold ended
         when (wParam == VK_W) $ do
           wasRun <- readIORef runModeRef
           when wasRun $ do
             writeIORef runModeRef False
             putStrLn "[RUN] OFF"
             hFlush stdout
       -- [PICFREE] When the UI comes back: free the camera, if it was the picture key that pinned it ('before' = without it).
       freeAfterPicture before = unless (camLocked before) $ modifyIORef' cameraRef $ \c -> c { camLocked = False }
       -- [F10] Windows sends F10 as a system key, so the F10 line below never saw a real press. Without Alt (lParam bit
       -- 29) it now counts as a plain key, once per press (bit 30 = held down), and Windows doesn't get it: it would go
       -- into menu mode. Every other system key goes to Windows as before, Alt + F10 too (screen recorders use it).
       f10 = msg == WM_SYSKEYDOWN && wParam == 0x79 && lParam .&. 0x20000000 == 0
       -- [ESCHELD] Esc and the F keys act once per press. Windows repeats a key that is held down, about 30 times a second
       -- (bit 30): Esc held for half a second went through the menu and the log-out question and logged the person out.
       oncePerPress = f10 || (msg == WM_KEYDOWN && (wParam == VK_ESCAPE || (wParam >= VK_F1 && wParam <= 0x7B)))   -- F1 to F12
   if oncePerPress && lParam .&. 0x40000000 /= 0 then return 0 else case (if f10 then WM_KEYDOWN else msg) of
    -- From here on Windows lets somebody drop files on this window.
    WM_CREATE -> c_DragAcceptFiles hwnd 1 >> defWindowProc hwnd msg wParam lParam

    -- PIN_RENDER (the message pump runs on the render thread): the window "Upload a model" opens with the first model among them,
    -- or with one line that says what it can read. Before the world is there, nothing happens.
    WM_DROPFILES -> do
      paths <- takeDroppedFiles (wordPtrToPtr wParam)
      mgs <- readIORef guiStateRef
      forM_ mgs $ \gs -> unless (null paths) $ do
        dropFiles (gsUploadPanel gs) paths
        modifyIORef' (gsPanelOpen gs) (Map.insert "MeshUpload" True)
      return 0

    WM_CLOSE -> do
      readIORef guiStateRef >>= maybe (pure ()) (BroadcastClient.close . Broadcast.bcClient . gsBroadcast)
      writeIORef runningRef False
      postQuitMessage
      return 0

    WM_DESTROY -> do
      writeIORef runningRef False
      postQuitMessage
      return 0

    WM_SIZE -> do
      let w = loWord lParam
          h = hiWord lParam
      when (w > 0 && h > 0) $
        rendererNotifyResize w h
      return 0

    WM_KEYDOWN
      -- Exit FPS mouselook first (highest priority) — Esc restores the cursor
      -- before any context-menu close / double-Esc-quit, and consumes the key.
      | wParam == VK_ESCAPE, mouseLookOn -> exitMouseLook >> return 0
      -- [ESC-PICTURE] Behind the teleport picture nobody sees the menu or the log-out question, so Esc opens neither, and
      -- neither Esc nor Enter answers the question: three presses of Esc in a slow teleport logged the person out.
      | behindPicture -> do
          disarmEsc
          escLog "behind the teleport picture: Esc and Enter do nothing"
          return 0
      -- [UIHIDDEN] Esc brings a hidden UI back and does nothing else: no menu, no step towards quitting.
      | wParam == VK_ESCAPE, uiHidden -> do
          disarmEsc
          _ <- showUi "Esc"
          escLog "hidden UI: Esc only brings it back"
          return 0
      -- 2026-11-10 (review F5): Esc while a text field has focus (chat, the outfit name box,
      -- inventory search, a rename box) only leaves the field; ImGui got the key above and
      -- drops the focus. imguiText is last frame's state, i.e. from before this Esc. Consume
      -- it and disarm the double-tap timer, so two quick Esc out of a field never quit.
      | wParam == VK_ESCAPE, imguiText -> do
          disarmEsc
          escLog "text field: Esc only leaves it"
          return 0
      | wParam == VK_ESCAPE -> do
          -- Close context menu on single ESC (if open) — consume the key.
          -- 2026-09-13: likewise the "Camera" / "Avatars" panels (owner: Esc closes them).
          -- Both consume the key WITHOUT arming the double-tap-quit timer.
          -- 2026-11-10 (review F5): likewise the inventory item menu (its own ref) and the
          -- Empty Trash / group Leave confirms (Esc = their Cancel, 13037 / 16262). Each of
          -- these also DISARMS the timer: an Esc that closed something never counts toward
          -- the double-tap quit.
          ctxOpen <- do
            mgs <- readIORef guiStateRef
            case mgs of
              Just gs -> do
                cm <- readIORef (gsContextMenu gs)
                icm <- readIORef (gsInvContextMenu gs)
                trash <- readIORef (gsInvTrashConfirm gs)
                leave <- readIORef (gsGroupLeaveConfirm gs)
                joinAsk <- readIORef (gsGroupJoinAsk gs)       -- Esc = its Cancel (joins nothing)
                debitAsk <- readIORef (gsDebitAsk gs)          -- Esc = its Cancel (grants nothing)
                camGuide <- readIORef (gsCameraGuideOpen gs)   -- [CAMGUIDE] Esc closes the guide alone
                if isJust cm || isJust icm then guiCloseContextMenu gs >> return True
                else if camGuide then writeIORef (gsCameraGuideOpen gs) False >> return True
                else if isJust trash || isJust leave || isJust joinAsk || isJust debitAsk then do
                  writeIORef (gsInvTrashConfirm gs) Nothing
                  writeIORef (gsGroupLeaveConfirm gs) Nothing
                  writeIORef (gsGroupJoinAsk gs) Nothing
                  writeIORef (gsDebitAsk gs) Nothing
                  return True
                else do
                    panelsEsc <- readIORef (gsPanelOpen gs)
                    -- 2026-09-13: generalized from "Camera" alone to the whole family of
                    -- Graphics-tab utility panels (Avatars joined it the same day). All of
                    -- them are non-dockable, centred, opened from a button in Preferences >
                    -- Graphics, and the owner's rule for them is the same: one Esc closes.
                    -- Every open one is closed together, which is also what a user who has
                    -- both up and hits Esc expects.
                    let escPanels = filter (\pn -> Map.findWithDefault False pn panelsEsc)
                                           -- 2026-09-14: AdvancedGraphics joined the family.
                                           [ "Camera", "Avatars", "CollisionCamera"
                                           , "EllieControls", "AdvancedGraphics" ]
                    -- 2026-11-10 (alpha, Help > Controls): Esc closes the Help window too.
                    helpOpen <- readIORef (gsCommandsOpen gs)
                    when helpOpen $ writeIORef (gsCommandsOpen gs) False
                    if not (null escPanels)
                      then do
                        modifyIORef' (gsPanelOpen gs)
                          (\m0 -> foldr (\pn acc -> Map.insert pn False acc) m0 escPanels)
                        return True
                      else return helpOpen
              Nothing -> return False
          if ctxOpen then do
            disarmEsc
            escLog "closed a menu / confirm / panel"
            return 0
          else do
            fg <- getForegroundWindow
            if fg == hwnd
              then do
                now <- queryPerformanceCounter
                (lastEsc, escFreq) <- readIORef escRef
                let elapsed = fromIntegral (now - lastEsc) / fromIntegral escFreq :: Double
                if lastEsc > 0 && elapsed < 1.5
                  then do
                    -- 2026-12-11 (Envy ruling, alpha 7): a quick second Esc no longer quits
                    -- outright (two user "crashes" on 12-11 were this branch). It opens the
                    -- log-out confirm and disarms the timer, so Esc Esc Esc still quits: the
                    -- third Esc lands on the confirm below. A quick Esc while the confirm is
                    -- already up quits exactly as before. With no GUI state there is no
                    -- confirm to show, so that case still quits as before.
                    mgsQ <- readIORef guiStateRef
                    case mgsQ of
                      Just gsQ -> do
                        confirmUp <- readIORef (gsLogoutConfirmOpen gsQ)
                        if confirmUp
                          then do
                            escLog "second Esc within 1.5 s on the log-out confirm: log out"
                            writeIORef runningRef False
                            postQuitMessage
                          else do
                            disarmEsc
                            escLog "second Esc within 1.5 s: open the log-out confirm"
                            writeIORef (gsLogoutConfirmOpen gsQ) True
                            modifyIORef' (gsPanelOpen gsQ) (Map.insert "GameMenu" False)
                      Nothing -> do
                        escLog "second Esc within 1.5 s: quit"
                        writeIORef runningRef False
                        postQuitMessage
                    return 0
                  else do
                    -- #5 (2026-09-12): arm the double-tap timer, then open/advance the
                    -- Escape game menu by which surface is currently showing. Since
                    -- 2026-12-11 a rapid 2nd Esc opens the log-out confirm (branch above)
                    -- instead of quitting.
                    writeIORef escRef (now, escFreq)
                    escLog "armed: a second Esc within 1.5 s opens the log-out confirm"
                    mgs2 <- readIORef guiStateRef
                    case mgs2 of
                      Just gs -> do
                        confirmOpen <- readIORef (gsLogoutConfirmOpen gs)
                        panels <- readIORef (gsPanelOpen gs)
                        let menuOpen = Map.findWithDefault False "GameMenu" panels
                        if confirmOpen
                          then do  -- Esc on the confirm = log out
                            escLog "on the log-out confirm: log out"
                            writeIORef runningRef False
                            postQuitMessage
                          else if menuOpen
                            then do  -- Esc on the menu = open the log-out confirm
                              writeIORef (gsLogoutConfirmOpen gs) True
                              modifyIORef' (gsPanelOpen gs) (Map.insert "GameMenu" False)
                            else     -- Esc with nothing open = open the menu
                              modifyIORef' (gsPanelOpen gs) (Map.insert "GameMenu" True)
                      Nothing -> pure ()
                    return 0
              else return 0
      -- 2026-12-11 (Envy, alpha 7): Enter on the log-out confirm = its "Yes, log out", with the
      -- same two calls as Esc there, so Esc Esc Enter logs out. Only with the confirm open, no
      -- text field focused (an Enter that sends chat never logs out) and the window in front
      -- (as for Esc on the confirm). With no confirm open, Enter takes the branches below as before.
      | wParam == VK_RETURN, logoutConfirmUp, not imguiText -> do
          fgEnter <- getForegroundWindow
          if fgEnter == hwnd
            then do
              escLog "Enter on the log-out confirm: log out"
              writeIORef runningRef False
              postQuitMessage
            else escLog "Enter on the log-out confirm ignored: window not in front"
          return 0
      | wParam == VK_F1 -> do
          -- Controls card (owner-approved): F1 = this card (Help > Controls), Shift+F1 = the
          -- engine debug overlay (was bare F1). Shift = the recorded flag, so a posted Shift counts.
          shiftF1 <- readIORef shiftHeldRef
          if shiftF1
            then do
              rendererToggleImGui
              putStrLn "[F1] Shift+F1: engine overlay toggled"
            else do
              mgs <- readIORef guiStateRef
              case mgs of
                Just gs -> do
                  wasOpen <- readIORef (gsCommandsOpen gs)
                  writeIORef (gsCommandsOpen gs) (not wasOpen)
                  unless wasOpen $ writeIORef (gsHelpTabRequest gs) (Just 0)
                  putStrLn ("[F1] controls card " ++ (if wasOpen then "closed" else "opened"))
                Nothing -> pure ()
          hFlush stdout
          return 0
      | wParam == VK_F2 -> do
          -- Toggle first-person camera (camera AT avatar eye, mouse-look around).
          -- Orbit-cam modes (F10 sky-up / F6 face / F7 body / F5 lock) auto-clear
          -- this on entry so picture poses always use 3rd-person framing.
          cam <- readIORef cameraRef
          let newFP = not (camFirstPerson cam)
          writeIORef cameraRef $ cam { camFirstPerson = newFP }
          putStrLn $ "[F2] First-person mode: " ++ (if newFP then "ON" else "OFF")
          hFlush stdout
          return 0
      | wParam == VK_F3 -> do
          -- 2026-06-10 yeuph: reset to the DEFAULT camera — 3rd-person follow,
          -- no focus/lock/pan/first-person. Pitch/distance come from the
          -- persisted third-person camera-default framing (Preferences >
          -- Graphics); cdAngle is the true view tilt, turned into the orbit pitch
          -- by followPitchForViewAngle. Built-in: 14.04 deg view (pitch 0) at 3.2 m
          -- (owner, 2026-09-28; was pitch 15 at 3.0).
          _ <- showUi "F3"   -- [UIHIDDEN]
          mgsF3 <- readIORef guiStateRef
          camDef <- maybe (pure defaultCameraDefaults) (readIORef . gsCamDefaults) mgsF3
          modifyIORef' cameraRef $ \c -> c
            { camPitch = followPitchForViewAngle (cdAngle camDef), camDist = cdDistance camDef, camLocked = False
            , camFocus = Nothing, camPanX = 0, camPanY = 0, camPanZ = 0
            , camFirstPerson = False }
          camF3 <- readIORef cameraRef
          putStrLn $ "[F3] Camera reset to default follow position (viewAngle="
            ++ show (cdAngle camDef) ++ " dist=" ++ show (cdDistance camDef) ++ ") "
            ++ cameraFramingLine camF3
          hFlush stdout
          return 0
      -- replay-scrubbing-v1: pause/resume + step ±1/±10 frames. Space only
      -- intercepts in replay-mode (otherwise sets isUp for camera-up). ←/→
      -- step only while replay is active; outside replay they turn the avatar
      -- like A / D ([KEYS5], arrowTurnOrDefault).
      | wParam == VK_SPACE -> do
          replayActive <- NetReplay.isReplayActive
          if replayActive
            then do
              p <- readIORef replayPausedRef
              writeIORef replayPausedRef (not p)
              putStrLn $ "[Scrub] " ++ (if not p then "PAUSED" else "RESUMED")
              hFlush stdout
              return 0
            else do
              -- Non-replay: preserve isUp camera-up behavior by setting key.
              unless imguiKb $ modifyIORef' inputRef (setKey wParam True)
              return 0
      | wParam == VK_LEFT -> do
          -- A/-B1: gate on replay-active so cross-mode state leak can't accumulate
          --        steps from a live session into a later replay session.
          -- A/-B2: gate on imguiKb so caret-navigation in chat/note panels works.
          -- [KEYS5] Outside replay Left turns left like A (gate A, Envy 12-09: not imguiText, not Ctrl).
          replayActive <- NetReplay.isReplayActive
          if not replayActive || imguiKb
            then arrowTurnOrDefault replayActive
            else do
              shiftHeld <- (< 0) <$> c_GetKeyState (fromIntegral VK_SHIFT)
              let !magnitude = if shiftHeld then (-10) else (-1)
              modifyIORef' replayStepRef (+ magnitude)
              putStrLn $ "[Scrub] queued step " ++ show magnitude
              hFlush stdout
              return 0
      | wParam == VK_RIGHT -> do
          replayActive <- NetReplay.isReplayActive
          if not replayActive || imguiKb
            then arrowTurnOrDefault replayActive
            else do
              shiftHeld <- (< 0) <$> c_GetKeyState (fromIntegral VK_SHIFT)
              let !magnitude = if shiftHeld then 10 else 1
              modifyIORef' replayStepRef (+ magnitude)
              putStrLn $ "[Scrub] queued step +" ++ show magnitude
              hFlush stdout
              return 0
      | wParam == VK_F4 -> do
          -- FPS mouselook toggle: shooter-style camera — move the mouse (no
          -- button held) to turn the view. Feeds the same yaw/pitch path as the
          -- RMB-drag orbit (updateCamera consumes isMouseDX/DY), so sensitivity
          -- and pitch clamp match. F4 again (or Esc) exits. (Sky-up picture mode
          -- moved to F10.)
          if mouseLookOn then exitMouseLook else enterMouseLook
          return 0
      -- F10 (0x79 — no VK_F10 pattern in Viewer.Win32): SKY-UP picture mode,
      -- relocated off F4. Camera at eye level looking straight up (orbit-cam,
      -- focus 30m above, pitch -89°, locked). F5 to unlock.
      | wParam == 0x79 -> do
          mUdp <- readIORef logoutRef
          cam <- readIORef cameraRef
          case mUdp of
            Just _ -> do
              let (px, py, pz) = camPos cam
              writeIORef cameraRef $ cam
                { camPitch  = -89.0
                , camDist   = 0.1
                , camLocked = True
                , camFocus  = Just (px, py + 30.0, pz)
                , camPanX   = 0, camPanY = 0, camPanZ = 0
                , camFirstPerson = False  -- orbit-cam picture mode
                }
              readIORef guiStateRef >>= mapM_ (hideUiFor (freeAfterPicture cam))   -- [UIHIDDEN]
              putStrLn "[F10] Picture mode: SKY-UP (focus +30m, pitch=-89, locked). F5 to unlock."
              hFlush stdout
            Nothing -> do
              putStrLn "[F10] Not logged in yet"
              hFlush stdout
          return 0
      -- The picture keys (F6, F7, F10) lock the camera and hide the UI for a clean picture (Viewer.UiHidden); F5, F3 and Esc
      -- bring it back, and every way back frees the camera ([PICFREE]).
      -- They used to flip rendererToggleImGui "to hide the UI", but that switch is only the engine's small
      -- "Engine" numbers window (Shift+F1): off at the start, so the first F6 put it INTO the picture.
      | wParam == VK_F5 -> do
          -- [UIHIDDEN] With the UI hidden F5 always goes back: the UI is there again and the camera follows. It never
          -- locks then (the way back has freed it already).
          back <- showUi "F5"
          modifyIORef' cameraRef $ \c -> c { camLocked = not back && not (camLocked c) }
          locked <- camLocked <$> readIORef cameraRef
          putStrLn $ "[Camera] " ++ if locked then "LOCKED (FLIP mode)" else "UNLOCKED (follow avatar)"
          return 0
      | wParam == VK_F6 -> do
          -- Picture mode: face closeup (1.5m, front-facing, eye-level)
          mUdp <- readIORef logoutRef
          cam <- readIORef cameraRef
          case mUdp of
            Just udp -> do
              slYaw <- atomically (readTVar (ucBodyYaw udp))
              let frontYawDeg = 90 - (slYaw * 180 / pi)
              writeIORef cameraRef $ cam
                { camYaw = frontYawDeg
                , camPitch = 0
                , camDist = 0.75
                , camLocked = True
                , camFocus = Just (camPos cam)
                , camPanX = 0, camPanY = 0, camPanZ = 0
                , camFirstPerson = False  -- orbit-cam picture mode
                }
              readIORef guiStateRef >>= mapM_ (hideUiFor (freeAfterPicture cam))   -- [UIHIDDEN]
              putStrLn "[F6] Picture mode: FACE (0.75m, front, locked). F5 to unlock."
              hFlush stdout
            Nothing -> do
              putStrLn "[F6] Not logged in yet"
              hFlush stdout
          return 0
      | wParam == VK_F7 -> do
          -- Picture mode: full body (3m, front-facing, torso-centered)
          mUdp <- readIORef logoutRef
          cam <- readIORef cameraRef
          case mUdp of
            Just udp -> do
              slYaw <- atomically (readTVar (ucBodyYaw udp))
              let frontYawDeg = 90 - (slYaw * 180 / pi)
              writeIORef cameraRef $ cam
                { camYaw = frontYawDeg
                , camPitch = 0
                , camDist = 3.0
                , camLocked = True
                , camFocus = Just (camPos cam)
                , camPanX = 0, camPanY = -0.5, camPanZ = 0
                , camFirstPerson = False  -- orbit-cam picture mode
                }
              readIORef guiStateRef >>= mapM_ (hideUiFor (freeAfterPicture cam))   -- [UIHIDDEN]
              putStrLn "[F7] Picture mode: FULL BODY (3m, front, locked). F5 to unlock."
              hFlush stdout
            Nothing -> do
              putStrLn "[F7] Not logged in yet"
              hFlush stdout
          return 0
      | wParam == VK_F8 -> do
          -- F8 = hide/show floating object text (owner voice 2026-09-30); the baseline
          -- diagnostic dump moved to Shift+F8.
          shiftF8 <- (< 0) <$> c_GetKeyState (fromIntegral VK_SHIFT)
          if shiftF8
            then writeIORef baselineDumpRef True   -- handled in main loop where state is accessible
            else do
              hidden <- toggleObjectText
              putStrLn $ "[F8] object text " ++ (if hidden then "HIDDEN" else "SHOWN")
              hFlush stdout
          return 0
      | wParam == VK_F9 -> do
          -- F9 = hide/show every HUD attachment (owner voice 2026-09-26); the dev G-buffer
          -- capture moved to Shift+F9 ([DEVTOOLS] C4: dev flavor only; in the user flavor
          -- Shift+F9 is the same HUD toggle as F9).
#ifdef BG_DEV_TOOLS
          shiftF9 <- (< 0) <$> c_GetKeyState (fromIntegral VK_SHIFT)
          if shiftF9
            then withCString "LocalDir/oracle" $ \cdir -> rendererCaptureGBuffer cdir
            else toggleHudsHidden
#else
          toggleHudsHidden
#endif
          return 0
      | wParam == VK_F11 -> do
          -- β residue picture: single PPM via swapchain/gbufAlbedo readback, beside the
          -- exe (the cwd). It was LocalDir/screenshot.ppm, a folder only our boxes have.
          withCString "screenshot.ppm" $ \cpath ->
            rendererCaptureScreenshot cpath
          return 0
      | (wParam == VK_NEXT || wParam == VK_PRIOR) && not focusCycleActive -> do
          -- PageUp / PageDown = up / down, the same flags as Space / Shift: fly
          -- altitude while flying (owner, 2026-09-28). Released by WM_KEYUP's
          -- setKey like every movement key. Gated like W/A/S/D: a focused text
          -- field keeps its own PageUp/PageDown.
          unless imguiText $ modifyIORef' inputRef (setKey wParam True)
          -- [KEYS5] Hold Page Up = take off: a fresh press stamps the time; an autorepeat 500 ms or
          -- more later while not flying turns flying on (once). A tap stays a jump. Same gate as above.
          when (wParam == VK_PRIOR && not imguiText) $
            if lParam .&. 0x40000000 == 0
              then queryPerformanceCounter >>= writeIORef pgUpSinceRef
              else do
                since <- readIORef pgUpSinceRef
                flyingNow <- readIORef flyingRef
                now <- queryPerformanceCounter
                freq <- queryPerformanceFrequency
                when (takeOffDue flyingNow since now freq) $ do
                  writeIORef flyingRef True
                  writeIORef pgUpSinceRef 0
                  putStrLn "[Fly] ON (hold Page Up)"
                  hFlush stdout
          return 0
      | wParam == VK_NEXT -> do
          -- OPENGIRL_FOCUS_UUIDS cycling (only when that list is set): PageDown
          -- advances to NEXT UUID.
          -- Render loop reads focusAdvanceRef each frame and applies the delta.
          -- NOT gated on imguiKb — F1/F5/F8/F9/F11 all run unconditionally
          -- on keypress, and an over-deferential gate caused yeuph's first
          -- visual-verify attempt to silently drop every PageDown/PageUp
          -- because ImGui's main window claims keyboard whenever focused.
          modifyIORef' focusAdvanceRef (+1)
          return 0
      | wParam == VK_PRIOR -> do
          -- OPENGIRL_FOCUS_UUIDS cycling: PageUp advances to PREVIOUS UUID.
          modifyIORef' focusAdvanceRef (subtract 1)
          return 0
      | otherwise -> do
          -- Ctrl+key hotkeys always work (panel toggles)
          inp' <- readIORef inputRef
          -- Owner 09-27 / panel-polish scope #6: Ctrl is only RECORDED when no text field holds focus,
          -- so after Enter in chat (the input reclaims focus) Ctrl+H/I/T/... did nothing. The hotkey
          -- dispatch also asks the OS; the movement gate and the Ctrl+Shift chords keep recorded 'ctrl'.
          -- None of these letters is a text-edit chord (A C V X Y Z).
          ctrlOS <- (< 0) <$> c_GetKeyState (fromIntegral VK_CONTROL)
          -- [ALTGR] The right Alt key of most keyboards outside the US is Ctrl + Alt to every program, and its letters
          -- are text: typing the euro sign (AltGr+E) opened Ellie, a Polish l (AltGr+L) Landmarks. No hotkey with Alt.
          altOS <- (< 0) <$> c_GetKeyState 0x12
          -- Shift as a MODIFIER = shiftHeldRef: Shift no longer sets the down flag on the ground
          -- (below), so isDown can't stand in for it (it was also true with Page Down held).
          when (wParam == VK_SHIFT) $ writeIORef shiftHeldRef True
          shiftRec <- readIORef shiftHeldRef
          let ctrl = isCtrlDown inp'
              ctrlAny = ctrl || ctrlOS
              ctrlHot = ctrlAny && not altOS
              shift = shiftRec
#ifdef BG_DEV_TOOLS
          -- [DEVTOOLS] both Ctrl+Shift chords below exist only in the dev flavor (cabal -f
          -- +dev-tools). In the user flavor Ctrl+Shift+O and Ctrl+Shift+A do nothing.
          -- Ctrl+Shift+O: oracle dump (before Ctrl+O panel toggle). Default ON (a dev tool). The dump is
          -- synchronous and grows with the scene (run F v2 11-04: 24.7 MB over ~100 s in a 69-avatar
          -- region, the session was lost), so the friend kit's launcher opts out: OPENGIRL_ORACLE_CHORD=0.
          when (ctrl && shift && wParam == VK_O) $ do
            chordOff <- (== Just "0") <$> lookupEnv "OPENGIRL_ORACLE_CHORD"
            if chordOff
              then putStrLn "[ORACLE-V2] Ctrl+Shift+O ignored (OPENGIRL_ORACLE_CHORD=0)"
              else do
                writeIORef oracleDumpRef True
                putStrLn "[ORACLE-V2] Dump requested (Ctrl+Shift+O)"
            hFlush stdout
          -- Ctrl+Shift+A: toggle annotation mode (mesh-pick annotation tool)
          when (ctrl && shift && wParam == VK_A) $ do
            mgs' <- readIORef guiStateRef
            case mgs' of
              Just gs -> Annot.toggleAnnotationMode (gsAnnotation gs)
              Nothing -> pure ()
#endif
          mgs <- readIORef guiStateRef
          when (ctrlHot && lParam .&. 0x40000000 == 0) $ case mgs of   -- [ESCHELD] once per press, as the F keys
            Just gs -> case wParam of
                VK_I -> guiTogglePanel gs "Inventory"
                VK_T -> guiTogglePanel gs "IM"
                VK_H -> guiTogglePanel gs "Chat"
                VK_M -> guiTogglePanel gs "Minimap"
                -- #7 (2026-09-12, owner): Ctrl+P opens the CENTERED Preferences
                -- overlay (was Perf). Perf is a dev panel and loses its hotkey;
                -- still reachable via the panel list / menu.
                VK_P -> modifyIORef' (gsPrefsCenteredOpen gs) not
                VK_G -> guiTogglePanel gs "Groups"
                VK_N -> guiTogglePanel gs "Nearby"
                VK_O -> unless shift $ guiTogglePanel gs "EventSearch"
                VK_L -> guiTogglePanel gs "Landmarks"
                VK_J -> guiTogglePanel gs "Console"
                VK_K -> guiTogglePanel gs "Network"
                VK_B -> guiTogglePanel gs "AreaSearch"
                VK_F -> guiTogglePanel gs "Search"
                VK_R -> guiTogglePanel gs "Preferences"
                VK_U -> guiTogglePanel gs "Music"
                VK_E -> guiTogglePanel gs "Ellie"
                VK_W -> do
                  -- Close focused panel (Ctrl+W)
                  focusId <- getFocusedWindowId
                  _ <- closeFocusedPanelByToggleId gs focusId
                  pure ()
                _    -> pure ()
            Nothing -> pure ()
          -- Block movement keys only when ImGui has active text input (chat/search).
          -- Using WantTextInput instead of WantCaptureKeyboard so movement works
          -- when panels are merely focused but no text field is active.
          -- Auto-run (owner 2026-09-27): Shift+W toggles hands-free running forward (Viewer.AutoRun). The
          -- toggling W is not a movement key (no walk, no double-tap arm), and autorepeat (lParam bit 30) is
          -- ignored so a held Shift+W toggles once. A FRESH W or S press turns auto-run off, then acts as usual.
          -- Text-field focus never reaches here: without Ctrl this branch needs `not imguiText`.
          let freshPress = lParam .&. 0x40000000 == 0
          if not imguiText && not ctrl && shift && wParam == VK_W then
            when freshPress $ do
              on <- toggleAutoRun
              putStrLn ("[AUTORUN] " ++ (if on then "ON" else "OFF") ++ " (Shift+W)")
              hFlush stdout
          else if not imguiText || ctrl then do
            stoppedAuto <- if freshPress && not ctrl && (wParam == VK_W || wParam == VK_S)
              then do
                was <- stopAutoRun
                when was $ do
                  putStrLn ("[AUTORUN] OFF (" ++ (if wParam == VK_W then "W" else "S") ++ ")")
                  hFlush stdout
                pure was
              else pure False
            -- Double-tap W + hold = run; release W = walk
            -- W three times (taps within 500 ms of each other) = auto-run on, like Shift+W (owner 2026-11-09).
            -- The rule is Viewer.AutoRun.wTapStep; the press that stops auto-run starts no chain.
            -- Skip movement for Ctrl+W (close focused panel)
            when (wParam == VK_W && not ctrl) $ do
              curInp <- readIORef inputRef
              when (not (isForward curInp)) $ do
                now <- queryPerformanceCounter
                freq <- queryPerformanceFrequency
                lastW <- readIORef lastWPressRef
                let elapsedMs = (now - lastW) * 1000 `div` freq
                    chained = lastW > 0 && elapsedMs < 500
                when chained $ do
                  writeIORef runModeRef True
                  putStrLn "[RUN] ON"
                  hFlush stdout
                taps <- readIORef wTapCountRef
                let (taps', autoOn) = wTapStep stoppedAuto chained taps
                writeIORef wTapCountRef taps'
                when autoOn $ do
                  startAutoRun
                  putStrLn "[AUTORUN] ON (W x3)"
                  hFlush stdout
                writeIORef lastWPressRef now
            -- Don't set movement key for Ctrl+W (close focused panel)
            -- or Ctrl+Shift+A (annotation-mode toggle should NOT strafe avatar
            -- left, which causes camera-recenter on avatar via follow behavior)
            -- Shift = down only WHILE FLYING (controls card: "Space / Shift: up / down while flying").
            -- On the ground the down flag is a crouch, and pressing Shift for Shift+W crouched the
            -- avatar for a moment (owner 11-10). Page Down still sets down everywhere; Shift's
            -- release still clears it (setKey on WM_KEYUP).
            shiftDownOk <- if wParam == VK_SHIFT then readIORef flyingRef else pure True
            when (movementKeyAllowed ctrl shift wParam && shiftDownOk) $ do
              modifyIORef' inputRef (setKey wParam True)
              logKeyMove wParam lParam   -- [KEYS5] Up / Down / C: one [KEYMOVE] line per fresh press
            -- Get up key (getUpKey): ask the frame loop for the status bar's Get up action, once per press.
            when (freshPress && not ctrlAny && not shift && Just wParam == getUpKey) $
              case mgs of
                Just gs -> do
                  writeIORef (gsGetUpRequested gs) True
                  putStrLn "[GETUP] key"
                  hFlush stdout
                Nothing -> pure ()
            -- F key toggles fly mode; [KEYS5] Home too (Ctrl+Home is a text chord: not ctrl).
            when ((wParam == VK_F || wParam == VK_HOME) && not ctrl) $ do
              modifyIORef' flyingRef not
              f <- readIORef flyingRef
              putStrLn $ "[Fly] " ++ if f then "ON" else "OFF"
              hFlush stdout
          else pure ()
          return 0

    WM_KEYUP -> keyReleased >> return 0

    -- [ALTKEYS] While Alt is down Windows sends this instead of WM_KEYUP for every key let go, Ctrl and Shift too.
    -- Unread, Up let go under Alt walked on, and Ctrl let go before Alt (Ctrl + Alt camera) stayed held: W closed
    -- panels, bare letters opened them. Windows still gets the message (Alt's own release).
    WM_SYSKEYUP -> keyReleased >> defWindowProc hwnd msg wParam lParam

    WM_KILLFOCUS -> do
      -- Clear held movement/modifier keys + mouse capture when the window loses focus.
      -- Otherwise alt-tabbing (or clicking away) while holding W/A/D/Ctrl leaves the flag
      -- stuck True — the matching WM_KEYUP is delivered to the newly-focused window, not
      -- us — so the avatar keeps walking/spinning or Ctrl "sticks" until the key is
      -- physically re-tapped in-window. (See the sticky-A/D note on WM_KEYUP above.)
      modifyIORef' inputRef $ \s -> s
        { isForward = False, isBack = False, isLeft = False, isRight = False
        , isUp = False, isDown = False, isStrafeLeft = False, isStrafeRight = False
        , isCtrlDown = False
        , isRightMouse = False, isMouseTracking = False, isMiddleMouse = False }
      writeIORef shiftHeldRef False
      writeIORef pgUpSinceRef 0   -- [KEYS5] its key-up goes to the other window
      -- RUN-LATCH FIX (2026-08-06). Run mode is ENTERED by double-tapping W and
      -- LEFT only on W's keyup — the same keyup this handler exists because we
      -- never receive. Alt-tab while running and runModeRef stays True forever:
      -- SetAlwaysRun stays latched at the sim (prevRunRef also still True, so no
      -- further SetAlwaysRun is ever sent to undo it), and the next movement key
      -- of ANY direction transmits AGENT_CONTROL_FAST_AT / FAST_LEFT. The avatar
      -- then moves at run speed while the client believes it is walking — a
      -- silent, sticky mismatch between the speed the predictor assumes and the
      -- speed the sim applies, which is one of the ways "sometimes it hitches,
      -- sometimes it doesn't" gets its aperiodic feel. Clear it with the keys.
      writeIORef runModeRef False
      releaseCapture
      -- Also drop FPS mouselook so the OS cursor isn't left hidden/captured
      -- after an alt-tab; the user re-arms with F4 on refocus.
      when mouseLookOn exitMouseLook
      return 0

    WM_LBUTTONDOWN
      | mouseLookOn -> return 0   -- clicks inert while in FPS mouselook
      | imguiMouse -> return 0
      | otherwise -> do
          -- Close context menu on left-click in 3D viewport
          mgs <- readIORef guiStateRef
          case mgs of
            Just gs -> guiCloseContextMenu gs
            Nothing -> pure ()
          let mx = signedLoWord lParam
              my = signedHiWord lParam
          -- Check if Alt is held (VK_MENU = 0x12)
          altState <- c_GetKeyState 0x12
          if altState < 0
            then do
              -- Alt+LMB: set orbit focus AND start mouse tracking for drag-orbit
              writeIORef pickRef (Just (-(mx + 1), my))
              modifyIORef' inputRef $ \s -> s
                { isRightMouse = True  -- reuse right-mouse orbit tracking
                , isLastMouseX = mx
                , isLastMouseY = my
                , isMouseTracking = True
                }
              setCapture hwnd
            else do
              writeIORef pickRef (Just (mx, my))
              -- Double-left-click detection: check if second click within 500ms / 10px
              now <- queryPerformanceCounter
              freq <- queryPerformanceFrequency
              maybeFirst <- readIORef leftClickFirstRef
              case maybeFirst of
                Just (fx, fy, ft)
                  | abs (mx - fx) < 10 && abs (my - fy) < 10
                  , (now - ft) * 1000 `div` freq < 500 -> do
                    -- Double-left-click ALWAYS sets the orbit point (same path as
                    -- Alt+click: exact G-buffer pixel, no bounding-sphere guess).
                    -- Owner bug 09-30: the old avatar-sphere test turned some
                    -- double-clicks into an IM window instead. IM is now Ctrl+double-click.
                    ctrlState <- c_GetKeyState 0x11
                    if ctrlState < 0
                      then do
                        writeIORef dblClickPickRef (Just (mx, my))
                        putStrLn $ "[DBLCLICK] ctrl -> IM request at " ++ show (mx, my)
                      else do
                        writeIORef pickRef (Just (-(mx + 1), my))
                        putStrLn $ "[DBLCLICK] orbit at " ++ show (mx, my)
                    writeIORef leftClickFirstRef Nothing
                _ -> writeIORef leftClickFirstRef (Just (mx, my, now))
          return 0

    WM_RBUTTONDOWN
      | mouseLookOn -> return 0   -- clicks inert while in FPS mouselook
      | imguiMouse -> return 0
      | otherwise -> do
          -- Close context menu on right-click elsewhere
          mgs <- readIORef guiStateRef
          case mgs of
            Just gs -> guiCloseContextMenu gs
            Nothing -> pure ()
          let mx = signedLoWord lParam
              my = signedHiWord lParam
          modifyIORef' inputRef $ \s -> s
            { isRightMouse = True
            , isLastMouseX = mx
            , isLastMouseY = my
            , isMouseTracking = True
            }
          writeIORef rightClickStartRef (Just (mx, my))
          setCapture hwnd
          return 0

    WM_RBUTTONUP
      | imguiMouse -> return 0
      | otherwise -> do
          let mx = signedLoWord lParam
              my = signedHiWord lParam
          modifyIORef' inputRef $ \s -> s
            { isRightMouse = False
            , isMouseTracking = False
            }
          releaseCapture
          -- Double-right-click detection: short click (no drag) counts
          maybeStart <- readIORef rightClickStartRef
          case maybeStart of
            Just (sx, sy) | abs (mx - sx) < 10 && abs (my - sy) < 10 -> do
              -- This was a short right-click (not a drag)
              now <- queryPerformanceCounter
              freq <- queryPerformanceFrequency
              maybeFirst <- readIORef rightClickFirstRef
              case maybeFirst of
                Just (fx, fy, ft)
                  | abs (mx - fx) < 10 && abs (my - fy) < 10
                  , (now - ft) * 1000 `div` freq < 500 -> do
                    -- Double-right-click → set orbit focus (same as Alt+LMB)
                    writeIORef pickRef (Just (-(mx + 1), my))
                    writeIORef rightClickFirstRef Nothing
                _ -> do
                  -- Single right-click → open context menu
                  writeIORef rightPickRef (Just (mx, my))
                  -- Record position and time for double-right-click detection
                  writeIORef rightClickFirstRef (Just (mx, my, now))
            _ -> pure ()
          writeIORef rightClickStartRef Nothing
          return 0

    WM_LBUTTONUP
      | imguiMouse -> return 0
      | otherwise -> do
          -- Stop alt+LMB drag-orbit tracking
          inp <- readIORef inputRef
          when (isMouseTracking inp) $ do
            modifyIORef' inputRef $ \s -> s
              { isRightMouse = False
              , isMouseTracking = False
              }
            releaseCapture
          return 0

    WM_MBUTTONDOWN
      | mouseLookOn -> return 0   -- clicks inert while in FPS mouselook
      | imguiMouse -> return 0
      | otherwise -> do
          let mx = signedLoWord lParam
              my = signedHiWord lParam
          modifyIORef' inputRef $ \s -> s
            { isMiddleMouse = True
            , isMiddleLastX = mx
            , isMiddleLastY = my
            }
          setCapture hwnd
          return 0

    WM_MBUTTONUP
      | imguiMouse -> return 0
      | otherwise -> do
          modifyIORef' inputRef $ \s -> s { isMiddleMouse = False }
          releaseCapture
          return 0

    WM_MOUSEMOVE
      -- FPS mouselook: accumulate the delta from the client-center and warp the
      -- cursor back to center every move (classic capture). Takes priority over
      -- imguiMouse so an invisible centered pointer over a docked panel can't
      -- swallow the look. isLastMouseX/Y hold the center between moves, so
      -- (mx - center) is the raw delta — fed into the SAME isMouseDX/DY that
      -- updateCamera consumes (identical sensitivity/clamp as the RMB path).
      | mouseLookOn -> do
          let mx = signedLoWord lParam
              my = signedHiWord lParam
          modifyIORef' inputRef $ \s -> s
            { isMouseDX = isMouseDX s + fromIntegral (mx - isLastMouseX s)
            , isMouseDY = isMouseDY s + fromIntegral (my - isLastMouseY s)
            }
          (cx, cy) <- clientCenter hwnd
          recenterCursor hwnd
          modifyIORef' inputRef $ \s -> s { isLastMouseX = cx, isLastMouseY = cy }
          return 0
      | imguiMouse -> return 0
      | otherwise -> do
          inp <- readIORef inputRef
          let mx = signedLoWord lParam
              my = signedHiWord lParam
          -- v2 hover-highlight: always update isLastMouseX/Y so annotation-mode
          -- per-frame hover can read cursor position without RMB-tracking.
          -- DX/DY accumulation still gated on isMouseTracking (preserves camera-orbit semantics).
          modifyIORef' inputRef $ \s ->
            let track = isMouseTracking s
                dx' = if track then isMouseDX s + fromIntegral (mx - isLastMouseX s) else isMouseDX s
                dy' = if track then isMouseDY s + fromIntegral (my - isLastMouseY s) else isMouseDY s
            in s { isMouseDX = dx', isMouseDY = dy'
                 , isLastMouseX = mx, isLastMouseY = my }
          when (isMiddleMouse inp) $
            modifyIORef' inputRef $ \s -> s
              { isMiddleDX = isMiddleDX s + fromIntegral (mx - isMiddleLastX s)
              , isMiddleDY = isMiddleDY s + fromIntegral (my - isMiddleLastY s)
              , isMiddleLastX = mx
              , isMiddleLastY = my
              }
          return 0

    WM_MOUSEWHEEL
      | imguiMouse -> return 0
      | otherwise -> do
          modifyIORef' inputRef $ \s -> s
            { isScrollDelta = isScrollDelta s + getWheelDelta wParam }
          return 0

    -- NO-BLACK (owner rule 2026-09-29): until the world presents its first frame, the world
    -- window paints the OpenGirl loading screen itself (Viewer.Splash.splashWorldPaint), so no
    -- gap in the splash cover, and no ghost of a busy window, can ever show unpainted black.
    0x000F -> do   -- WM_PAINT
      painted <- splashWorldPaint hwnd
      if painted then return 0 else defWindowProc hwnd msg wParam lParam

    _ -> defWindowProc hwnd msg wParam lParam

{-# INLINE setKey #-}
setKey :: WPARAM -> Bool -> InputState -> InputState
setKey k v s = case k of
  VK_W       -> s { isForward     = v }
  VK_S       -> s { isBack        = v }
  VK_A       -> s { isLeft        = v }
  VK_D       -> s { isRight       = v }
  VK_Q       -> s { isStrafeLeft  = v }
  VK_E       -> s { isStrafeRight = v }
  VK_SPACE   -> s { isUp          = v }
  VK_SHIFT   -> s { isDown        = v }
  VK_PRIOR   -> s { isUp          = v }   -- PageUp = up (fly altitude)
  VK_NEXT    -> s { isDown        = v }   -- PageDown = down
  VK_CONTROL -> s { isCtrlDown    = v }
  -- [KEYS5] the arrows = W / S / A / D (the controls card always said so); C = down like Page Down.
  VK_UP      -> s { isForward     = v }
  VK_DOWN    -> s { isBack        = v }
  VK_LEFT    -> s { isLeft        = v }
  VK_RIGHT   -> s { isRight       = v }
  VK_C       -> s { isDown        = v }
  _          -> s

-- | Ctrl shortcuts that share movement keys must never mutate movement state.
-- Kept pure and exported so the gate can prove Ctrl+E does not strafe.
-- [KEYS5] Ctrl + an arrow / Home / C is never movement either (caret by word, Ctrl+Home, copy).
movementKeyAllowed :: Bool -> Bool -> WPARAM -> Bool
movementKeyAllowed ctrl shift key =
  not (ctrl && (key == VK_W || key == VK_E)
       || ctrl && shift && key == VK_A
       || ctrl && (key == VK_UP || key == VK_DOWN || key == VK_LEFT || key == VK_RIGHT
                   || key == VK_HOME || key == VK_C))

-- | A press that the panels must not see. The arrows, Page Up, Page Down and Home walk, turn and fly, and ImGui moves its
-- keyboard cursor with them; Esc after a click in a scroll area shows that cursor. Space then pressed what it stood on
-- instead of jumping. These keys reach the panels only while those use a key (renderer_imgui_wants_keyboard; an open
-- menu does). A held key stays where its press went: a repeat (lParam bit 30) is never passed on, ImGui repeats a held
-- key itself. Every release goes to both, so no key sticks.
-- The login screen has its own window procedure: nobody walks there, and every key always reaches it.
{-# INLINE keptFromPanels #-}
keptFromPanels :: Word32 -> WPARAM -> LPARAM -> Bool -> Bool
keptFromPanels msg key lParam panelsUseKeys =
  (msg == 0x0100 || msg == 0x0104)   -- WM_KEYDOWN, WM_SYSKEYDOWN (with Alt)
  && key `elem` [VK_LEFT, VK_UP, VK_RIGHT, VK_DOWN, VK_PRIOR, VK_NEXT, VK_HOME, VK_ESCAPE]
  && (not panelsUseKeys || lParam .&. 0x40000000 /= 0)

-- | [KEYS5] The @[KEYMOVE] @ log label of a new movement key (the live leg's observable), Nothing for
-- every other key. Logged once per FRESH press (lParam bit 30 clear), never per autorepeat.
{-# INLINE keyMoveLabel #-}
keyMoveLabel :: WPARAM -> Maybe String
keyMoveLabel k = case k of
  VK_UP    -> Just "Up -> isForward"
  VK_DOWN  -> Just "Down -> isBack"
  VK_LEFT  -> Just "Left -> isLeft"
  VK_RIGHT -> Just "Right -> isRight"
  VK_C     -> Just "C -> isDown"
  _        -> Nothing

-- | [KEYS5] Hold Page Up = take off: an autorepeat Page Up while NOT flying, at least 500 ms after the
-- fresh press that stamped @since@ (QPC ticks; 0 = no stamp), turns flying on. A tap stays a jump.
-- @takeOffDue flying since now freq@.
{-# INLINE takeOffDue #-}
takeOffDue :: Bool -> Int64 -> Int64 -> Int64 -> Bool
takeOffDue flying since now freq =
  not flying && since > 0 && freq > 0 && (now - since) * 1000 `div` freq >= 500

-- | [KEYS5] The QPC tick of the fresh Page Up press now held (0 = none). Stamped on a fresh press,
-- cleared on its WM_KEYUP, on focus loss and once the hold has taken off. UI thread only.
{-# NOINLINE pgUpSinceRef #-}
pgUpSinceRef :: IORef Int64
pgUpSinceRef = unsafePerformIO (newIORef 0)

-- | [KEYS5] One @[KEYMOVE]@ line for a fresh press of a new movement key.
logKeyMove :: WPARAM -> LPARAM -> IO ()
logKeyMove key lp =
  when (lp .&. 0x40000000 == 0) $ case keyMoveLabel key of
    Just label -> putStrLn ("[KEYMOVE] " ++ label) >> hFlush stdout
    Nothing -> pure ()

-- | Shift as a MODIFIER (Shift+W autorun, Ctrl+Shift chords, the not-Shift gates), recorded from our
-- own key messages like Ctrl ('isCtrlDown'), so a POSTED Shift counts too (the KEYS leg harness posts
-- keys; GetKeyState would not see them). Set on Shift's WM_KEYDOWN, cleared on its WM_KEYUP and on
-- focus loss. UI thread only.
{-# NOINLINE shiftHeldRef #-}
shiftHeldRef :: IORef Bool
shiftHeldRef = unsafePerformIO (newIORef False)

-- | The "Get up" key: a fresh bare press runs the status bar's Get up button (stand, then stop all
-- animations). Which key is a controls-card ruling: Yeuph 2026-11-09 = G (Nothing = no key).
-- At 799afb27a bare G is unbound here: the bare letters taken are W/A/S/D/Q/E
-- (movement, setKey) and F (fly); Ctrl+G is Groups, which the not-Ctrl gate below keeps.
getUpKey :: Maybe WPARAM
getUpKey = Just VK_G
