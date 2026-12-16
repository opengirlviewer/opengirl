{-# LANGUAGE CPP #-}
-- | Platform-agnostic windowing abstraction.
-- On Windows delegates to Viewer.Win32, on Linux to Viewer.XCB.
-- OpenGirl uses this module instead of direct Win32/XCB calls.
module Viewer.Platform
  ( -- * Window handle
    PlatformWindow
    -- * Events
  , PlatformEvent(..)
  , Key(..)
  , MouseButton(..)
    -- * Window lifecycle
  , createPlatformWindow
  , showPlatformWindow
  , destroyPlatformWindow
    -- * Renderer integration
  , bindForRenderer
  , rendererWindowHandle
    -- * Event polling
  , pollPlatformEvents
    -- * Window state
  , platformWindowSize
    -- * Mouse capture
  , platformCapturePointer
  , platformReleasePointer
    -- * Timer
  , platformTimerFreq
  , platformTimerCount
  ) where

import Data.Word
import Data.Int
import Data.IORef
import Foreign

#if defined(mingw32_HOST_OS)
import qualified Viewer.Win32 as W
import Data.Bits ((.&.), shiftR, (.|.))
import Control.Monad (when)
#else
import qualified Viewer.XCB as X
#endif

-- ================================================================
-- Common types
-- ================================================================

data Key
  = KeyW | KeyA | KeyS | KeyD
  | KeyQ | KeyE | KeyR | KeyF
  | KeyZ | KeyX | KeyC | KeyV
  | KeyI | KeyM | KeyG | KeyH
  | KeyJ | KeyK | KeyL | KeyN
  | KeyO | KeyP | KeyT | KeyU
  | KeyY | KeyB
  | KeySpace | KeyShift | KeyEscape
  | KeyLeft | KeyRight | KeyUp | KeyDown
  | KeyF1 | KeyF2 | KeyF3 | KeyF4 | KeyF5
  | KeyF6 | KeyF7 | KeyF8 | KeyF9 | KeyF10
  | KeyF11 | KeyF12
  | KeyEnter | KeyTab | KeyBackspace | KeyDelete
  | KeyLCtrl | KeyRCtrl | KeyLAlt | KeyRAlt
  | KeyNum0 | KeyNum1 | KeyNum2 | KeyNum3 | KeyNum4
  | KeyNum5 | KeyNum6 | KeyNum7 | KeyNum8 | KeyNum9
  | KeyOther
  deriving (Show, Eq)

data MouseButton = ButtonLeft | ButtonMiddle | ButtonRight
  deriving (Show, Eq)

data PlatformEvent
  = EvClose
  | EvQuit
  | EvResize  !Word32 !Word32
  | EvKeyDown !Key
  | EvKeyUp   !Key
  | EvMouseButtonDown !MouseButton !Int32 !Int32
  | EvMouseButtonUp   !MouseButton !Int32 !Int32
  | EvMouseMove !Int32 !Int32 !Int32 !Int32  -- x y dx dy
  | EvMouseWheel !Float
  deriving (Show)

-- ================================================================
-- Platform window (opaque)
-- ================================================================

#if defined(mingw32_HOST_OS)

data PlatformWindow = PlatformWindow
  { pwHwnd      :: !W.HWND
  , pwHInst     :: !W.HINSTANCE
  , pwClassName :: !String
  , pwEvents    :: !(IORef [PlatformEvent])
  , pwWidth     :: !(IORef Word32)
  , pwHeight    :: !(IORef Word32)
  , pwLastMouseX :: !(IORef Int32)
  , pwLastMouseY :: !(IORef Int32)
  }

#else

data PlatformWindow = PlatformWindow
  { pwXcb :: !X.XcbWindowState
  }

#endif

-- ================================================================
-- Window lifecycle
-- ================================================================

#if defined(mingw32_HOST_OS)

createPlatformWindow :: String -> Int32 -> Int32 -> IO PlatformWindow
createPlatformWindow title w h = do
  hInst <- W.getModuleHandle
  cursor <- W.loadCursor
  eventsRef <- newIORef []
  widthRef  <- newIORef (fromIntegral w)
  heightRef <- newIORef (fromIntegral h)
  mouseXRef <- newIORef 0
  mouseYRef <- newIORef 0

  -- We'll fill in hwnd after creating, but need the ref for wndproc
  hwndRef <- newIORef nullPtr

  let wndProc hwnd msg wParam lParam = do
        let ev = translateWin32Event msg wParam lParam
        case ev of
          Just e  -> modifyIORef' eventsRef (e :)
          Nothing -> return ()
        -- Handle mouse delta tracking inline
        when (msg == W.WM_MOUSEMOVE) $ do
          let mx = W.signedLoWord lParam
              my = W.signedHiWord lParam
          lastX <- readIORef mouseXRef
          lastY <- readIORef mouseYRef
          let dx = fromIntegral (mx - lastX)
              dy = fromIntegral (my - lastY)
          writeIORef mouseXRef mx
          writeIORef mouseYRef my
          modifyIORef' eventsRef (EvMouseMove (fromIntegral mx) (fromIntegral my) dx dy :)
        when (msg == W.WM_SIZE) $ do
          let nw = W.loWord lParam
              nh = W.hiWord lParam
          writeIORef widthRef nw
          writeIORef heightRef nh
        W.defWindowProc hwnd msg wParam lParam

  wndProcPtr <- W.mkWndProc wndProc
  W.withWideString "OpenGirlPlatform" $ \classNameW ->
    W.withWideString title $ \titleW -> do
      _ <- W.registerClassEx (0x0002 .|. 0x0001) wndProcPtr hInst cursor classNameW
      hwnd <- W.createWindow classNameW titleW w h hInst
      W.setAppIcon hwnd hInst
      writeIORef hwndRef hwnd
      return $ PlatformWindow hwnd hInst "OpenGirlPlatform" eventsRef widthRef heightRef mouseXRef mouseYRef

showPlatformWindow :: PlatformWindow -> IO ()
showPlatformWindow pw = do
  W.showWindow (pwHwnd pw) W.SW_SHOW
  W.updateWindow (pwHwnd pw)

destroyPlatformWindow :: PlatformWindow -> IO ()
destroyPlatformWindow pw = do
  W.destroyWindow (pwHwnd pw)
  W.withWideString (pwClassName pw) $ \cn ->
    W.unregisterClass cn (pwHInst pw)

bindForRenderer :: PlatformWindow -> IO ()
bindForRenderer _ = return ()  -- no-op on Windows

rendererWindowHandle :: PlatformWindow -> WordPtr
rendererWindowHandle pw = ptrToWordPtr (pwHwnd pw)

pollPlatformEvents :: PlatformWindow -> IO [PlatformEvent]
pollPlatformEvents pw = do
  writeIORef (pwEvents pw) []
  -- Pump Win32 message queue
  let pump = allocaBytes 48 $ \msgPtr -> do
        let go = do
              got <- W.peekMessage msgPtr
              when got $ do
                m <- peek msgPtr
                when (W.msgMessage m == W.WM_QUIT) $
                  modifyIORef' (pwEvents pw) (EvQuit :)
                W.translateMessage msgPtr
                W.dispatchMessage msgPtr
                go
        go
  pump
  evs <- readIORef (pwEvents pw)
  return (reverse evs)

platformWindowSize :: PlatformWindow -> IO (Word32, Word32)
platformWindowSize pw = do
  (_, _, r, b) <- W.getClientRect (pwHwnd pw)
  return (fromIntegral (max 1 r), fromIntegral (max 1 b))

platformCapturePointer :: PlatformWindow -> IO ()
platformCapturePointer pw = W.setCapture (pwHwnd pw)

platformReleasePointer :: PlatformWindow -> IO ()
platformReleasePointer _ = W.releaseCapture

platformTimerFreq :: IO Int64
platformTimerFreq = W.queryPerformanceFrequency

platformTimerCount :: IO Int64
platformTimerCount = W.queryPerformanceCounter

translateWin32Event :: W.UINT -> W.WPARAM -> W.LPARAM -> Maybe PlatformEvent
translateWin32Event msg wParam lParam = case msg of
  W.WM_CLOSE    -> Just EvClose
  W.WM_DESTROY  -> Just EvQuit
  W.WM_SIZE     -> let w' = W.loWord lParam
                       h' = W.hiWord lParam
                   in if w' > 0 && h' > 0
                      then Just (EvResize w' h')
                      else Nothing
  W.WM_KEYDOWN  -> Just (EvKeyDown (win32Key wParam))
  W.WM_KEYUP    -> Just (EvKeyUp   (win32Key wParam))
  W.WM_RBUTTONDOWN -> Just (EvMouseButtonDown ButtonRight
                              (W.signedLoWord lParam) (W.signedHiWord lParam))
  W.WM_RBUTTONUP   -> Just (EvMouseButtonUp ButtonRight
                              (W.signedLoWord lParam) (W.signedHiWord lParam))
  W.WM_MOUSEWHEEL  -> Just (EvMouseWheel (W.getWheelDelta wParam))
  _ -> Nothing

win32Key :: W.WPARAM -> Key
win32Key k
  | k == W.VK_W      = KeyW
  | k == W.VK_A      = KeyA
  | k == W.VK_S      = KeyS
  | k == W.VK_D      = KeyD
  | k == W.VK_SPACE  = KeySpace
  | k == W.VK_SHIFT  = KeyShift
  | k == W.VK_ESCAPE = KeyEscape
  | k == W.VK_LEFT   = KeyLeft
  | k == W.VK_RIGHT  = KeyRight
  | k == W.VK_UP     = KeyUp
  | k == W.VK_DOWN   = KeyDown
  | k == W.VK_F1     = KeyF1
  | otherwise         = KeyOther

#else
-- ================================================================
-- Linux implementation
-- ================================================================

createPlatformWindow :: String -> Int32 -> Int32 -> IO PlatformWindow
createPlatformWindow title w h = do
  xw <- X.xcbCreateWindow title w h
  return (PlatformWindow xw)

showPlatformWindow :: PlatformWindow -> IO ()
showPlatformWindow _ = return ()  -- XCB maps window during create

destroyPlatformWindow :: PlatformWindow -> IO ()
destroyPlatformWindow pw = X.xcbDestroyWindow (pwXcb pw)

bindForRenderer :: PlatformWindow -> IO ()
bindForRenderer pw = X.xcbBindForVulkan (pwXcb pw)

rendererWindowHandle :: PlatformWindow -> WordPtr
rendererWindowHandle _ = 0  -- not used on Linux (engine reads g_xcb* globals)

pollPlatformEvents :: PlatformWindow -> IO [PlatformEvent]
pollPlatformEvents pw = do
  xevs <- X.xcbPollEvents (pwXcb pw)
  return (map convertEvent xevs)

convertEvent :: X.XcbEvent -> PlatformEvent
convertEvent X.XEvClose = EvClose
convertEvent (X.XEvResize w h) = EvResize w h
convertEvent (X.XEvKeyDown k) = EvKeyDown (xcbKey k)
convertEvent (X.XEvKeyUp k) = EvKeyUp (xcbKey k)
convertEvent (X.XEvMouseButtonDown b x y) = EvMouseButtonDown (xcbMB b) x y
convertEvent (X.XEvMouseButtonUp b x y) = EvMouseButtonUp (xcbMB b) x y
convertEvent (X.XEvMouseMove x y dx dy) = EvMouseMove x y dx dy
convertEvent (X.XEvMouseWheel d) = EvMouseWheel d

xcbKey :: X.XcbKey -> Key
xcbKey X.XKeyW      = KeyW
xcbKey X.XKeyA      = KeyA
xcbKey X.XKeyS      = KeyS
xcbKey X.XKeyD      = KeyD
xcbKey X.XKeyQ      = KeyQ
xcbKey X.XKeyE      = KeyE
xcbKey X.XKeyR      = KeyR
xcbKey X.XKeyF      = KeyF
xcbKey X.XKeyZ      = KeyZ
xcbKey X.XKeyX      = KeyX
xcbKey X.XKeyC      = KeyC
xcbKey X.XKeyV      = KeyV
xcbKey X.XKeyI      = KeyI
xcbKey X.XKeyM      = KeyM
xcbKey X.XKeyG      = KeyG
xcbKey X.XKeyH      = KeyH
xcbKey X.XKeyJ      = KeyJ
xcbKey X.XKeyK      = KeyK
xcbKey X.XKeyL      = KeyL
xcbKey X.XKeyN      = KeyN
xcbKey X.XKeyO      = KeyO
xcbKey X.XKeyP      = KeyP
xcbKey X.XKeyT      = KeyT
xcbKey X.XKeyU      = KeyU
xcbKey X.XKeyY      = KeyY
xcbKey X.XKeyB      = KeyB
xcbKey X.XKeySpace  = KeySpace
xcbKey X.XKeyLShift = KeyShift
xcbKey X.XKeyEscape = KeyEscape
xcbKey X.XKeyLeft   = KeyLeft
xcbKey X.XKeyRight  = KeyRight
xcbKey X.XKeyUp     = KeyUp
xcbKey X.XKeyDown   = KeyDown
xcbKey X.XKeyF1     = KeyF1
xcbKey X.XKeyF2     = KeyF2
xcbKey X.XKeyF3     = KeyF3
xcbKey X.XKeyF4     = KeyF4
xcbKey X.XKeyF5     = KeyF5
xcbKey X.XKeyF6     = KeyF6
xcbKey X.XKeyF7     = KeyF7
xcbKey X.XKeyF8     = KeyF8
xcbKey X.XKeyF9     = KeyF9
xcbKey X.XKeyF10    = KeyF10
xcbKey X.XKeyF11    = KeyF11
xcbKey X.XKeyF12    = KeyF12
xcbKey X.XKeyEnter     = KeyEnter
xcbKey X.XKeyTab       = KeyTab
xcbKey X.XKeyBackspace = KeyBackspace
xcbKey X.XKeyDelete    = KeyDelete
xcbKey X.XKeyLCtrl     = KeyLCtrl
xcbKey X.XKeyRCtrl     = KeyRCtrl
xcbKey X.XKeyLAlt      = KeyLAlt
xcbKey X.XKeyRAlt      = KeyRAlt
xcbKey X.XKeyUnknown   = KeyOther

xcbMB :: X.XcbMouseButton -> MouseButton
xcbMB X.XButtonLeft   = ButtonLeft
xcbMB X.XButtonMiddle = ButtonMiddle
xcbMB X.XButtonRight  = ButtonRight

platformWindowSize :: PlatformWindow -> IO (Word32, Word32)
platformWindowSize pw = X.xcbWindowSize (pwXcb pw)

platformCapturePointer :: PlatformWindow -> IO ()
platformCapturePointer pw = X.xcbGrabPointer (pwXcb pw)

platformReleasePointer :: PlatformWindow -> IO ()
platformReleasePointer pw = X.xcbUngrabPointer (pwXcb pw)

platformTimerFreq :: IO Int64
platformTimerFreq = X.xcbTimerFrequency

platformTimerCount :: IO Int64
platformTimerCount = X.xcbTimerCounter

#endif
