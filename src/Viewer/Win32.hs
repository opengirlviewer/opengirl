-- | Minimal Win32 FFI for window creation, message pump, and timers.
-- x64 only. All calling conventions are equivalent on x64.
module Viewer.Win32
  ( -- * Types
    HWND, HINSTANCE, HCURSOR, WPARAM, LPARAM, LRESULT, UINT
  , WNDPROC, MSG(..)
    -- * Callback wrapper
  , mkWndProc
    -- * Win32 functions
  , getModuleHandle, loadCursor
  , registerClassEx, registerClassExBg, setAppIcon, refreshAppIcon, adjustWindowRect
  , createWindowEx, createWindowCentered, createWindowWorkFraction, showWindow, updateWindow
  , getWorkArea, workFractionRect, createWindowAt, getMonitorWorkAreas, captureWindowedRect
  , destroyWindow, unregisterClass
  , peekMessage, translateMessage, dispatchMessage
  , defWindowProc, postQuitMessage
  , getClientRect, isIconic, restoreBeforeVulkanInit, setCapture, releaseCapture
  , queryPerformanceFrequency, queryPerformanceCounter
  , setCurrentDirectoryW, getForegroundWindow, c_GetKeyState
  , c_GetCursorPos, c_ScreenToClient
  , setDpiAwareness, getScreenSize, getSystemDpiScale
  , showErrorMessage
  , openFileDialog, openFileDialogIn
  , setClipboardText, getClipboardText
    -- * Constants
  , pattern WM_CREATE, pattern WM_CLOSE, pattern WM_DESTROY, pattern WM_SIZE, pattern WM_DROPFILES
  , pattern WM_KEYDOWN, pattern WM_KEYUP, pattern WM_SYSKEYDOWN, pattern WM_SYSKEYUP, pattern WM_QUIT, pattern WM_KILLFOCUS
  , pattern WM_LBUTTONDOWN, pattern WM_LBUTTONUP
  , pattern WM_RBUTTONDOWN, pattern WM_RBUTTONUP
  , pattern WM_MBUTTONDOWN, pattern WM_MBUTTONUP
  , pattern WM_MOUSEMOVE, pattern WM_MOUSEWHEEL
  , pattern WS_OVERLAPPEDWINDOW, pattern WS_POPUP, pattern CW_USEDEFAULT
  , pattern SW_SHOW, pattern SW_SHOWMAXIMIZED, pattern SW_RESTORE, pattern PM_REMOVE
  , pattern CS_HREDRAW, pattern CS_VREDRAW
  , pattern VK_ESCAPE, pattern VK_RETURN, pattern VK_W, pattern VK_A
  , pattern VK_S, pattern VK_D, pattern VK_Q, pattern VK_E
  , pattern VK_SPACE, pattern VK_SHIFT, pattern VK_CONTROL
  , pattern VK_LEFT, pattern VK_RIGHT
  , pattern VK_UP, pattern VK_DOWN, pattern VK_PRIOR, pattern VK_NEXT, pattern VK_F1, pattern VK_F2, pattern VK_F3, pattern VK_F4, pattern VK_F5, pattern VK_F6, pattern VK_F7, pattern VK_F8, pattern VK_F9, pattern VK_F11
  , pattern VK_B, pattern VK_F, pattern VK_G, pattern VK_H
  , pattern VK_I, pattern VK_J, pattern VK_K, pattern VK_L
  , pattern VK_M, pattern VK_N, pattern VK_O, pattern VK_P, pattern VK_R
  , pattern VK_T, pattern VK_U
  , pattern VK_HOME, pattern VK_C
    -- * Helpers
  , withWideString, loWord, hiWord
  , signedLoWord, signedHiWord, getWheelDelta
  , createWindow, createWindowBorderless
  ) where

import Foreign
import Foreign.C
import Data.Word
import Data.Int
import Data.Bits
import Data.IORef (newIORef, modifyIORef', readIORef)
import Control.Exception (finally)
import Control.Monad (when, forM_)
import Control.Concurrent (threadDelay)
import System.IO (hFlush, stdout)

-- ================================================================
-- Types
-- ================================================================

type HWND      = Ptr ()
type HINSTANCE = Ptr ()
type HCURSOR   = Ptr ()
type HMENU     = Ptr ()
type WPARAM    = WordPtr
type LPARAM    = IntPtr
type LRESULT   = IntPtr
type UINT      = Word32

type WNDPROC = HWND -> UINT -> WPARAM -> LPARAM -> IO LRESULT

-- | MSG struct (48 bytes on x64)
data MSG = MSG
  { msgHwnd    :: !HWND
  , msgMessage :: !UINT
  , msgWParam  :: !WPARAM
  , msgLParam  :: !LPARAM
  , msgTime    :: !Word32
  , msgPtX     :: !Int32
  , msgPtY     :: !Int32
  } deriving Show

instance Storable MSG where
  sizeOf    _ = 48
  alignment _ = 8
  peek p = MSG
    <$> peekByteOff p 0
    <*> peekByteOff p 8
    <*> peekByteOff p 16
    <*> peekByteOff p 24
    <*> peekByteOff p 32
    <*> peekByteOff p 36
    <*> peekByteOff p 40
  poke p (MSG hw m wp lp t px py) = do
    pokeByteOff p 0  hw
    pokeByteOff p 8  m
    pokeByteOff p 16 wp
    pokeByteOff p 24 lp
    pokeByteOff p 32 t
    pokeByteOff p 36 px
    pokeByteOff p 40 py

-- ================================================================
-- Constants
-- ================================================================

-- Window messages
pattern WM_CREATE, WM_DROPFILES :: UINT
pattern WM_CREATE      = 0x0001
pattern WM_DROPFILES   = 0x0233

pattern WM_CLOSE, WM_DESTROY, WM_SIZE :: UINT
pattern WM_CLOSE       = 0x0010
pattern WM_DESTROY     = 0x0002
pattern WM_SIZE        = 0x0005

pattern WM_KEYDOWN, WM_KEYUP, WM_SYSKEYDOWN, WM_SYSKEYUP, WM_QUIT, WM_KILLFOCUS :: UINT
pattern WM_KEYDOWN     = 0x0100
pattern WM_KEYUP       = 0x0101
pattern WM_SYSKEYDOWN  = 0x0104
pattern WM_SYSKEYUP    = 0x0105
pattern WM_QUIT        = 0x0012
pattern WM_KILLFOCUS   = 0x0008

pattern WM_LBUTTONDOWN, WM_LBUTTONUP :: UINT
pattern WM_LBUTTONDOWN = 0x0201
pattern WM_LBUTTONUP   = 0x0202

pattern WM_RBUTTONDOWN, WM_RBUTTONUP :: UINT
pattern WM_RBUTTONDOWN = 0x0204
pattern WM_RBUTTONUP   = 0x0205

pattern WM_MBUTTONDOWN, WM_MBUTTONUP :: UINT
pattern WM_MBUTTONDOWN = 0x0207
pattern WM_MBUTTONUP   = 0x0208

pattern WM_MOUSEMOVE, WM_MOUSEWHEEL :: UINT
pattern WM_MOUSEMOVE   = 0x0200
pattern WM_MOUSEWHEEL  = 0x020A

-- Window styles
pattern WS_OVERLAPPEDWINDOW :: Word32
pattern WS_OVERLAPPEDWINDOW = 0x00CF0000

-- | Borderless top-level window: no caption, no border, no sizing frame.
--
-- STALL348 rung #13. This is the style that lets a fullscreen-sized swapchain
-- qualify for DWM independent flip / MPO on Win10+, which takes the compositor
-- out of the swapchain-image *release* path. Rung #12 proved the ~350 ms severe
-- stall is a wait for a swapchain image whose cadence is set by the image owner
-- (IMG4 was null on rate, so it is not slot count) — and for a windowed
-- swapchain that owner is DWM.
--
-- Deliberately paired with exStyle 0, NOT 'WS_EX_TOPMOST': a topmost window
-- stays over other applications and wrecks alt-tab, and Win11 promotes a
-- foreground borderless fullscreen window to iFlip without it. Usability first.
pattern WS_POPUP :: Word32
pattern WS_POPUP = 0x80000000

-- CW_USEDEFAULT (0x80000000 as signed int32)
pattern CW_USEDEFAULT :: Int32
pattern CW_USEDEFAULT = -2147483648

-- ShowWindow
pattern SW_SHOW :: Int32
pattern SW_SHOW = 5
pattern SW_SHOWMAXIMIZED :: Int32
pattern SW_SHOWMAXIMIZED = 3
-- [RECKIT] Bug 2: restore a window the launch started minimized.
pattern SW_RESTORE :: Int32
pattern SW_RESTORE = 9

-- PeekMessage
pattern PM_REMOVE :: UINT
pattern PM_REMOVE = 0x0001

-- Class styles
pattern CS_HREDRAW, CS_VREDRAW :: UINT
pattern CS_HREDRAW = 0x0002
pattern CS_VREDRAW = 0x0001

-- Virtual key codes (compared against WPARAM)
pattern VK_ESCAPE :: WPARAM
pattern VK_ESCAPE = 0x1B

-- Enter (main and keypad: both send 0x0D; the keypad sets only the extended-key bit)
pattern VK_RETURN :: WPARAM
pattern VK_RETURN = 0x0D

pattern VK_W, VK_A, VK_S, VK_D :: WPARAM
pattern VK_W = 0x57
pattern VK_A = 0x41
pattern VK_S = 0x53
pattern VK_D = 0x44

pattern VK_SPACE, VK_SHIFT :: WPARAM
pattern VK_SPACE = 0x20
pattern VK_SHIFT = 0x10

pattern VK_LEFT, VK_RIGHT, VK_UP, VK_DOWN :: WPARAM
pattern VK_LEFT  = 0x25
pattern VK_RIGHT = 0x27
pattern VK_UP    = 0x26
pattern VK_DOWN  = 0x28

pattern VK_PRIOR, VK_NEXT :: WPARAM
pattern VK_PRIOR = 0x21
pattern VK_NEXT  = 0x22

-- [KEYS5] Home = fly on / off (beside F); C = down (crouch on the ground, descend while flying).
pattern VK_HOME, VK_C :: WPARAM
pattern VK_HOME = 0x24
pattern VK_C    = 0x43

pattern VK_Q, VK_E :: WPARAM
pattern VK_Q = 0x51
pattern VK_E = 0x45

pattern VK_CONTROL :: WPARAM
pattern VK_CONTROL = 0x11

pattern VK_F, VK_G, VK_H, VK_I, VK_J, VK_K, VK_L, VK_M, VK_N, VK_O, VK_P, VK_T, VK_B :: WPARAM
pattern VK_F = 0x46; pattern VK_G = 0x47; pattern VK_H = 0x48
pattern VK_I = 0x49; pattern VK_J = 0x4A; pattern VK_K = 0x4B
pattern VK_L = 0x4C; pattern VK_M = 0x4D; pattern VK_N = 0x4E
pattern VK_O = 0x4F; pattern VK_P = 0x50; pattern VK_T = 0x54
pattern VK_B = 0x42; pattern VK_R = 0x52; pattern VK_U = 0x55

pattern VK_F1, VK_F2, VK_F3, VK_F4, VK_F5, VK_F6, VK_F7, VK_F8, VK_F9, VK_F11 :: WPARAM
pattern VK_F1 = 0x70
pattern VK_F2 = 0x71
pattern VK_F3 = 0x72
pattern VK_F4 = 0x73
pattern VK_F5 = 0x74
pattern VK_F6 = 0x75
pattern VK_F7 = 0x76
pattern VK_F8 = 0x77
pattern VK_F9 = 0x78
pattern VK_F11 = 0x7A

-- ================================================================
-- Callback wrapper
-- ================================================================

foreign import ccall "wrapper"
  mkWndProc :: WNDPROC -> IO (FunPtr WNDPROC)

-- ================================================================
-- Win32 FFI imports
-- ================================================================

foreign import ccall "GetModuleHandleW"
  c_GetModuleHandle :: Ptr CWchar -> IO HINSTANCE

foreign import ccall "LoadCursorW"
  c_LoadCursor :: HINSTANCE -> Ptr CWchar -> IO HCURSOR

foreign import ccall "RegisterClassExW"
  c_RegisterClassEx :: Ptr Word8 -> IO Word16

foreign import ccall "AdjustWindowRect"
  c_AdjustWindowRect :: Ptr Int32 -> Word32 -> Int32 -> IO Int32

foreign import ccall "CreateWindowExW"
  c_CreateWindowEx :: Word32 -> Ptr CWchar -> Ptr CWchar -> Word32
                   -> Int32 -> Int32 -> Int32 -> Int32
                   -> HWND -> HMENU -> HINSTANCE -> Ptr () -> IO HWND

foreign import ccall "ShowWindow"
  c_ShowWindow :: HWND -> Int32 -> IO Int32

foreign import ccall "UpdateWindow"
  c_UpdateWindow :: HWND -> IO Int32

foreign import ccall "MessageBoxW"
  c_MessageBox :: HWND -> Ptr CWchar -> Ptr CWchar -> Word32 -> IO Int32

foreign import ccall "DestroyWindow"
  c_DestroyWindow :: HWND -> IO Int32

foreign import ccall "UnregisterClassW"
  c_UnregisterClass :: Ptr CWchar -> HINSTANCE -> IO Int32

foreign import ccall "PeekMessageW"
  c_PeekMessage :: Ptr MSG -> HWND -> UINT -> UINT -> UINT -> IO Int32

foreign import ccall "TranslateMessage"
  c_TranslateMessage :: Ptr MSG -> IO Int32

foreign import ccall "DispatchMessageW"
  c_DispatchMessage :: Ptr MSG -> IO LRESULT

foreign import ccall "DefWindowProcW"
  c_DefWindowProc :: HWND -> UINT -> WPARAM -> LPARAM -> IO LRESULT

foreign import ccall "PostQuitMessage"
  c_PostQuitMessage :: Int32 -> IO ()

foreign import ccall "GetClientRect"
  c_GetClientRect :: HWND -> Ptr Int32 -> IO Int32

foreign import ccall "SetCapture"
  c_SetCapture :: HWND -> IO HWND

foreign import ccall "ReleaseCapture"
  c_ReleaseCapture :: IO Int32

foreign import ccall "QueryPerformanceFrequency"
  c_QueryPerformanceFrequency :: Ptr Int64 -> IO Int32

foreign import ccall "QueryPerformanceCounter"
  c_QueryPerformanceCounter :: Ptr Int64 -> IO Int32

foreign import ccall "SetCurrentDirectoryW"
  c_SetCurrentDirectory :: Ptr CWchar -> IO Int32

foreign import ccall "GetForegroundWindow"
  getForegroundWindow :: IO HWND

foreign import ccall "GetKeyState"
  c_GetKeyState :: Int32 -> IO Int16

foreign import ccall "GetCursorPos"
  c_GetCursorPos :: Ptr Int32 -> IO Int32

foreign import ccall "ScreenToClient"
  c_ScreenToClient :: HWND -> Ptr Int32 -> IO Int32

foreign import ccall "SetProcessDpiAwarenessContext"
  c_SetProcessDpiAwarenessContext :: Ptr () -> IO Int32

foreign import ccall "GetSystemMetrics"
  c_GetSystemMetrics :: Int32 -> IO Int32

foreign import ccall "GetDpiForSystem"
  c_GetDpiForSystem :: IO Word32

foreign import ccall "SystemParametersInfoW"
  c_SystemParametersInfoW :: Word32 -> Word32 -> Ptr Int32 -> Word32 -> IO Int32

-- LoadImageW(hInst, name, type, cx, cy, fuLoad) -> HANDLE (the app icon; see 'loadAppIcon')
foreign import ccall "CreateSolidBrush"
  c_CreateSolidBrush :: Word32 -> IO (Ptr ())

foreign import ccall "LoadImageW"
  c_LoadImageW :: HINSTANCE -> Ptr CWchar -> UINT -> Int32 -> Int32 -> UINT -> IO (Ptr ())

foreign import ccall "SendMessageW"
  c_SendMessageW :: HWND -> UINT -> WPARAM -> LPARAM -> IO LRESULT

-- Window rect save / restore (backlog d, 2026-12-08).
foreign import ccall "GetWindowRect"
  c_GetWindowRect :: HWND -> Ptr Int32 -> IO Int32

foreign import ccall "GetWindowLongPtrW"
  c_GetWindowLongPtrW :: HWND -> Int32 -> IO IntPtr

foreign import ccall "IsWindow"
  c_IsWindow :: HWND -> IO Int32

foreign import ccall "IsZoomed"
  c_IsZoomed :: HWND -> IO Int32

foreign import ccall "IsIconic"
  c_IsIconic :: HWND -> IO Int32

foreign import ccall "GetWindowPlacement"
  c_GetWindowPlacement :: HWND -> Ptr Word8 -> IO Int32

foreign import ccall "MonitorFromWindow"
  c_MonitorFromWindow :: HWND -> Word32 -> IO (Ptr ())

foreign import ccall "GetMonitorInfoW"
  c_GetMonitorInfoW :: Ptr () -> Ptr Word8 -> IO Int32

-- MONITORENUMPROC: (HMONITOR, HDC, LPRECT, LPARAM) -> BOOL
type MonitorEnumProc = Ptr () -> Ptr () -> Ptr Int32 -> LPARAM -> IO Int32

foreign import ccall "wrapper"
  mkMonitorEnumProc :: MonitorEnumProc -> IO (FunPtr MonitorEnumProc)

-- Safe (the default): it calls back into Haskell through the wrapper above.
foreign import ccall "EnumDisplayMonitors"
  c_EnumDisplayMonitors :: Ptr () -> Ptr Int32 -> FunPtr MonitorEnumProc -> LPARAM -> IO Int32

-- ================================================================
-- Wrapped functions
-- ================================================================

getModuleHandle :: IO HINSTANCE
getModuleHandle = c_GetModuleHandle nullPtr

loadCursor :: IO HCURSOR
loadCursor = c_LoadCursor nullPtr (intPtrToPtr 32512)  -- IDC_ARROW

-- | The application icon (owner-approved B badge, 2026-09-28): icon resource ID 1, linked into opengirl.exe from
-- assets/icon/opengirl_icon.o (opengirlH.cabal ld-options), at the system's big or small icon size. LR_SHARED: the
-- system owns the handle. NULL when the module carries no such resource (e.g. the demo executables), which is exactly
-- the old behaviour.
loadAppIcon :: HINSTANCE -> Bool -> IO (Ptr ())
loadAppIcon hInst small = do
  cx <- c_GetSystemMetrics (if small then 49 else 11)   -- SM_CXSMICON / SM_CXICON
  cy <- c_GetSystemMetrics (if small then 50 else 12)   -- SM_CYSMICON / SM_CYICON
  c_LoadImageW hInst (intPtrToPtr 1) 1 cx cy 0x8000      -- MAKEINTRESOURCE(1), IMAGE_ICON, LR_SHARED

-- | Register a window class. Takes: style, wndProc, hInstance, cursor, className. Every window class the viewer
-- registers (world, PreSession login/menu, Splash, Platform) comes through here, so all of them carry the app icon.
registerClassEx :: UINT -> FunPtr WNDPROC -> HINSTANCE -> HCURSOR -> Ptr CWchar -> IO Word16
registerClassEx = registerClassExBg Nothing

-- | 'registerClassEx' with an optional solid class background (COLORREF 0x00BBGGRR). Without one a new window shows
-- blank white until its first present; the login chooser passes its own dark backdrop so no white frame is visible.
registerClassExBg :: Maybe Word32 -> UINT -> FunPtr WNDPROC -> HINSTANCE -> HCURSOR -> Ptr CWchar -> IO Word16
registerClassExBg bg style wndProc hInst cursor className = do
  brush  <- maybe (pure nullPtr) c_CreateSolidBrush bg
  icon   <- loadAppIcon hInst False
  iconSm <- loadAppIcon hInst True
  allocaBytes 80 $ \p -> do
    fillBytes p 0 80
    pokeByteOff p 0  (80 :: UINT)       -- cbSize
    pokeByteOff p 4  style              -- style
    pokeByteOff p 8  wndProc            -- lpfnWndProc
    -- cbClsExtra(16), cbWndExtra(20) = 0
    pokeByteOff p 24 hInst              -- hInstance
    pokeByteOff p 32 icon               -- hIcon (app icon; NULL if the module has none)
    pokeByteOff p 40 cursor             -- hCursor
    pokeByteOff p 48 brush              -- hbrBackground (NULL unless a backdrop colour was given)
    -- lpszMenuName(56) = NULL
    pokeByteOff p 64 className          -- lpszClassName
    pokeByteOff p 72 iconSm             -- hIconSm (app icon, small size)
    c_RegisterClassEx p

-- | Give a window its OWN big and small app icon (WM_SETICON), on top of the class icons, at creation (alt-tab,
-- WM_GETICON). The world and login windows are created borderless (WS_POPUP) and only later restyled to a captioned
-- window, whose title bar then draws no icon from these alone (probed 2026-09-28: the taskbar showed the B, the title
-- bar did not) -- see 'refreshAppIcon'. A no-op when the module carries no icon resource.
setAppIcon :: HWND -> HINSTANCE -> IO ()
setAppIcon hwnd hInst = do
  icon   <- loadAppIcon hInst False
  iconSm <- loadAppIcon hInst True
  when (hwnd /= nullPtr && icon /= nullPtr) $ do
    _ <- c_SendMessageW hwnd 0x0080 1 (ptrToIntPtr icon)        -- WM_SETICON, ICON_BIG
    pure ()
  when (hwnd /= nullPtr && iconSm /= nullPtr) $ do
    _ <- c_SendMessageW hwnd 0x0080 0 (ptrToIntPtr iconSm)      -- WM_SETICON, ICON_SMALL
    pure ()

-- | Re-apply the app icons once a window has gained a caption (WndProc: WM_WINDOWPOSCHANGED with SWP_FRAMECHANGED).
-- The caption only picks the icon up on a CHANGE: re-sending the handle already stored does nothing (probed
-- 2026-09-28), so clear both first, then set them again.
refreshAppIcon :: HWND -> IO ()
refreshAppIcon hwnd = do
  hInst <- getModuleHandle
  _ <- c_SendMessageW hwnd 0x0080 0 0      -- WM_SETICON, ICON_SMALL, NULL
  _ <- c_SendMessageW hwnd 0x0080 1 0      -- WM_SETICON, ICON_BIG, NULL
  setAppIcon hwnd hInst

-- | AdjustWindowRect. Takes width, height, style. Returns (left, top, right, bottom).
adjustWindowRect :: Int32 -> Int32 -> Word32 -> IO (Int32, Int32, Int32, Int32)
adjustWindowRect w h style =
  allocaBytes 16 $ \p -> do
    pokeByteOff p 0  (0 :: Int32)   -- left
    pokeByteOff p 4  (0 :: Int32)   -- top
    pokeByteOff p 8  w              -- right
    pokeByteOff p 12 h              -- bottom
    _ <- c_AdjustWindowRect p style 0
    l <- peekByteOff p 0 :: IO Int32
    t <- peekByteOff p 4 :: IO Int32
    r <- peekByteOff p 8 :: IO Int32
    b <- peekByteOff p 12 :: IO Int32
    return (l, t, r, b)

createWindowEx :: Word32 -> Ptr CWchar -> Ptr CWchar -> Word32
               -> Int32 -> Int32 -> Int32 -> Int32
               -> HWND -> HMENU -> HINSTANCE -> Ptr () -> IO HWND
createWindowEx = c_CreateWindowEx

-- | Convenience: create a resizable window.
--
-- ⛔ Do NOT "simplify" this into 'createWindowBorderless' — it is the NEGCTL arm
-- of rung #13's A/B and must stay byte-identical to the pre-#13 shipped path.
createWindow :: Ptr CWchar -> Ptr CWchar -> Int32 -> Int32
             -> HINSTANCE -> IO HWND
createWindow className title w h hInst = do
  (l, t, r, b) <- adjustWindowRect w h WS_OVERLAPPEDWINDOW
  c_CreateWindowEx 0 className title WS_OVERLAPPEDWINDOW
    CW_USEDEFAULT CW_USEDEFAULT (r - l) (b - t)
    nullPtr nullPtr hInst nullPtr

-- | Create a borderless top-level window at an exact screen rect (STALL348 #13).
--
-- No 'adjustWindowRect' here, and that is the point: 'WS_POPUP' has no
-- non-client area, so the requested rect IS the client rect. Pass the monitor's
-- full extent and the swapchain comes out exactly monitor-sized, which is the
-- condition DWM checks before promoting to independent flip. Passing an
-- adjusted rect would make it monitor-size-plus-frame and silently disqualify.
--
-- exStyle is 0 on purpose (see 'WS_POPUP'): unowned, non-topmost, so the window
-- keeps a normal alt-tab entry and normal z-order against other applications.
createWindowBorderless :: Ptr CWchar -> Ptr CWchar
                       -> Int32 -> Int32 -> Int32 -> Int32
                       -> HINSTANCE -> IO HWND
createWindowBorderless className title x y w h hInst =
  c_CreateWindowEx 0 className title WS_POPUP
    x y w h
    nullPtr nullPtr hInst nullPtr

-- | Primary-monitor work area (excludes the taskbar) as (left, top, width, height).
getWorkArea :: IO (Int32, Int32, Int32, Int32)
getWorkArea =
  allocaBytes 16 $ \p -> do
    ok <- c_SystemParametersInfoW 0x0030 0 p 0    -- SPI_GETWORKAREA
    if ok == 0
      then do
        w <- c_GetSystemMetrics 0
        h <- c_GetSystemMetrics 1
        return (0, 0, w, h)
      else do
        l <- peekByteOff p 0 :: IO Int32
        t <- peekByteOff p 4 :: IO Int32
        r <- peekByteOff p 8 :: IO Int32
        b <- peekByteOff p 12 :: IO Int32
        return (l, t, r - l, b - t)

-- | System DPI / 96 (1.0 at 96 dpi).
getSystemDpiScale :: IO Float
getSystemDpiScale = do
  dpi <- c_GetDpiForSystem
  return (fromIntegral (max 96 dpi) / 96)
{-# INLINE getSystemDpiScale #-}

-- | Captioned, resizable window whose OUTER rect is 80 % of the primary work area,
-- centred: the same first-use rect the engine gives a runtime switch to windowed.
createWindowWorkFraction :: Ptr CWchar -> Ptr CWchar -> HINSTANCE -> IO HWND
createWindowWorkFraction className title hInst = do
  (x, y, w, h) <- workFractionRect <$> getWorkArea
  c_CreateWindowEx 0 className title WS_OVERLAPPEDWINDOW
    x y w h
    nullPtr nullPtr hInst nullPtr

-- | The rect 'createWindowWorkFraction' opens: OUTER (x, y, w, h), 80 % of the given work area
-- (left, top, width, height), centred. Pure, so the window-rect fallback (backlog d,
-- 'Viewer.GUI.PanelState.chooseLaunchRect') IS this rule; m31 WINDOW_RECT_GATE pins the numbers.
workFractionRect :: (Int32, Int32, Int32, Int32) -> (Int32, Int32, Int32, Int32)
workFractionRect (wl, wt, ww, wh) =
  let w = ww * 4 `div` 5
      h = wh * 4 `div` 5
  in (wl + (ww - w) `div` 2, wt + (wh - h) `div` 2, w, h)

-- | Captioned, resizable window at an exact OUTER rect in screen px: the saved window rect
-- (backlog d, window_rect.txt). PIN_RENDER (the HWND owner creates it).
createWindowAt :: Ptr CWchar -> Ptr CWchar -> (Int32, Int32, Int32, Int32) -> HINSTANCE -> IO HWND
createWindowAt className title (x, y, w, h) hInst =
  c_CreateWindowEx 0 className title WS_OVERLAPPEDWINDOW
    x y w h
    nullPtr nullPtr hInst nullPtr

-- | (work area, monitor rect) of one monitor, each (left, top, width, height) in screen px.
monitorRects :: Ptr () -> IO (Maybe ((Int32, Int32, Int32, Int32), (Int32, Int32, Int32, Int32)))
monitorRects hmon
  | hmon == nullPtr = return Nothing
  | otherwise = allocaBytes 40 $ \p -> do          -- MONITORINFO: cbSize, rcMonitor @4, rcWork @20, dwFlags
      pokeByteOff p 0 (40 :: Word32)
      ok <- c_GetMonitorInfoW hmon p
      if ok == 0
        then return Nothing
        else do
          let rectAt off = do
                l <- peekByteOff p off        :: IO Int32
                t <- peekByteOff p (off + 4)  :: IO Int32
                r <- peekByteOff p (off + 8)  :: IO Int32
                b <- peekByteOff p (off + 12) :: IO Int32
                return (l, t, r - l, b - t)
          m <- rectAt 4
          w <- rectAt 20
          return (Just (w, m))

-- | Every current monitor's work area (left, top, width, height) in screen px, in enumeration order.
getMonitorWorkAreas :: IO [(Int32, Int32, Int32, Int32)]
getMonitorWorkAreas = do
  acc <- newIORef []
  cb <- mkMonitorEnumProc $ \hmon _ _ _ -> do
    r <- monitorRects hmon
    forM_ r $ \(work, _) -> modifyIORef' acc (work :)
    return 1
  _ <- c_EnumDisplayMonitors nullPtr nullPtr cb 0 `finally` freeHaskellFunPtr cb
  reverse <$> readIORef acc

-- | The world window's NORMAL outer rect in screen px and whether it is maximized, for
-- window_rect.txt (backlog d). Nothing unless the window exists and is windowed (no WS_POPUP), so a
-- fullscreen exit writes nothing. Maximized / minimized: rcNormalPosition from GetWindowPlacement,
-- moved from workspace to screen coordinates with the same work-minus-monitor offset the engine's
-- setWindowed uses (engine/vk_engine.cpp); maximized = zoomed, or minimized with
-- WPF_RESTORETOMAXIMIZED. PIN_RENDER (the HWND owner).
captureWindowedRect :: HWND -> IO (Maybe (Int32, Int32, Int32, Int32, Bool))
captureWindowedRect hwnd
  | hwnd == nullPtr = return Nothing
  | otherwise = do
      alive <- c_IsWindow hwnd
      style <- if alive == 0 then return 0 else c_GetWindowLongPtrW hwnd (-16)   -- GWL_STYLE
      if alive == 0 || (fromIntegral style .&. (0x80000000 :: Word32)) /= 0      -- WS_POPUP = fullscreen
        then return Nothing
        else do
          zoomed <- (/= 0) <$> c_IsZoomed hwnd
          iconic <- (/= 0) <$> c_IsIconic hwnd
          if not (zoomed || iconic)
            then allocaBytes 16 $ \p -> do
              ok <- c_GetWindowRect hwnd p
              if ok == 0
                then return Nothing
                else do
                  l <- peekByteOff p 0  :: IO Int32
                  t <- peekByteOff p 4  :: IO Int32
                  r <- peekByteOff p 8  :: IO Int32
                  b <- peekByteOff p 12 :: IO Int32
                  return (Just (l, t, r - l, b - t, False))
            else allocaBytes 44 $ \wp -> do      -- WINDOWPLACEMENT: length, flags @4, rcNormalPosition @28
              pokeByteOff wp 0 (44 :: Word32)
              ok <- c_GetWindowPlacement hwnd wp
              if ok == 0
                then return Nothing
                else do
                  flags <- peekByteOff wp 4  :: IO Word32
                  l <- peekByteOff wp 28 :: IO Int32
                  t <- peekByteOff wp 32 :: IO Int32
                  r <- peekByteOff wp 36 :: IO Int32
                  b <- peekByteOff wp 40 :: IO Int32
                  mr <- c_MonitorFromWindow hwnd 2 >>= monitorRects   -- MONITOR_DEFAULTTONEAREST
                  let (dx, dy) = case mr of
                        Just ((wl, wt, _, _), (ml, mt, _, _)) -> (wl - ml, wt - mt)
                        Nothing                               -> (0, 0)
                      maxed = zoomed || (flags .&. 0x2) /= 0          -- WPF_RESTORETOMAXIMIZED
                  return (Just (l + dx, t + dy, r - l, b - t, maxed))

-- | Create a captioned, resizable window whose client area is about the
-- requested size (clamped to fit the work area) and which is centred on the
-- primary monitor.
createWindowCentered :: Ptr CWchar -> Ptr CWchar -> Int32 -> Int32
                     -> HINSTANCE -> IO HWND
createWindowCentered className title baseW baseH hInst = do
  (wl, wt, ww, wh) <- getWorkArea
  dpi <- c_GetDpiForSystem
  let dpiScale = fromIntegral (max 96 dpi) / 96 :: Double
      scaled n = round (fromIntegral n * dpiScale) :: Int32
  (l, t, r, b) <- adjustWindowRect (scaled baseW) (scaled baseH) WS_OVERLAPPEDWINDOW
  let frameW = (r - l) - scaled baseW
      frameH = (b - t) - scaled baseH
      -- The requested size is in 96-dpi pixels: scale it to the monitor, then
      -- keep the whole window inside 90 % of the work area.
      clientW = max 640 (min (scaled baseW) (ww * 9 `div` 10 - frameW))
      clientH = max 480 (min (scaled baseH) (wh * 9 `div` 10 - frameH))
      outerW = min (clientW + frameW) ww
      outerH = min (clientH + frameH) wh
      x = wl + (ww - outerW) `div` 2
      y = wt + (wh - outerH) `div` 2
  c_CreateWindowEx 0 className title WS_OVERLAPPEDWINDOW
    x y outerW outerH
    nullPtr nullPtr hInst nullPtr

showWindow :: HWND -> Int32 -> IO ()
showWindow hwnd cmd = c_ShowWindow hwnd cmd >> return ()

updateWindow :: HWND -> IO ()
updateWindow hwnd = c_UpdateWindow hwnd >> return ()

destroyWindow :: HWND -> IO ()
destroyWindow hwnd = c_DestroyWindow hwnd >> return ()

unregisterClass :: Ptr CWchar -> HINSTANCE -> IO ()
unregisterClass cls hInst = c_UnregisterClass cls hInst >> return ()

peekMessage :: Ptr MSG -> IO Bool
peekMessage msgPtr = do
  r <- c_PeekMessage msgPtr nullPtr 0 0 PM_REMOVE
  return (r /= 0)

translateMessage :: Ptr MSG -> IO ()
translateMessage p = c_TranslateMessage p >> return ()

dispatchMessage :: Ptr MSG -> IO ()
dispatchMessage p = c_DispatchMessage p >> return ()

defWindowProc :: HWND -> UINT -> WPARAM -> LPARAM -> IO LRESULT
defWindowProc = c_DefWindowProc

postQuitMessage :: IO ()
postQuitMessage = c_PostQuitMessage 0

-- | [RECKIT] Bug 2: is the window minimized ('restoreBeforeVulkanInit' waits for a non-zero client).
isIconic :: HWND -> IO Bool
isIconic hwnd = (/= 0) <$> c_IsIconic hwnd
{-# INLINE isIconic #-}

-- | [RECKIT] Bug 2 r2 (PIN_RENDER, startup only; call it on the thread that owns @hwnd@, before
-- rendererInit). A launch started minimized (a "Run: Minimized" shortcut) turns the first
-- ShowWindow into a minimize, so the client is 0x0, the swapchain skips creation and VkInit 18/20
-- aborts on a 0-size allocation. Restore the window and wait for a non-zero client: never Vulkan
-- init on 0x0. Both first windows call it: the login menu (Viewer.PreSession) and the in-world
-- window (OpenGirl.hs). A window that is not minimized costs one IsIconic call: no line, no wait.
-- Re-restores every 10 s in case the person minimizes it again. @pumpStep@ is the caller's own
-- message pump, run once per 50 ms step while it waits.
restoreBeforeVulkanInit :: HWND -> IO () -> IO ()
restoreBeforeVulkanInit hwnd pumpStep = do
  startIconic <- isIconic hwnd
  when startIconic $ do
    putStrLn "[WINDOW] started minimized: restored before Vulkan init"
    hFlush stdout
    waitClient 0
    (rl, rt, rr, rb) <- getClientRect hwnd
    putStrLn ("[WINDOW] client " ++ show (rr - rl) ++ "x" ++ show (rb - rt)
              ++ " after the restore: Vulkan init goes on")
    hFlush stdout
  where
    clientEmpty = do
      (cl, ct, cr, cb) <- getClientRect hwnd
      pure (cr - cl <= 0 || cb - ct <= 0)
    waitClient :: Int -> IO ()
    waitClient waitedMs = do
      iconicNow <- isIconic hwnd
      emptyNow <- clientEmpty
      when (iconicNow || emptyNow) $ do
        when (iconicNow && waitedMs `mod` 10000 == 0) $ showWindow hwnd SW_RESTORE
        when (waitedMs > 0 && waitedMs `mod` 10000 == 0) $ do
          putStrLn ("[WINDOW] client still 0x0 after " ++ show (waitedMs `div` 1000)
                    ++ " s: waiting (never Vulkan init on 0x0)")
          hFlush stdout
        pumpStep
        threadDelay 50000
        waitClient (waitedMs + 50)
{-# INLINE restoreBeforeVulkanInit #-}

getClientRect :: HWND -> IO (Int32, Int32, Int32, Int32)
getClientRect hwnd =
  allocaBytes 16 $ \p -> do
    _ <- c_GetClientRect hwnd p
    l <- peekByteOff p 0  :: IO Int32
    t <- peekByteOff p 4  :: IO Int32
    r <- peekByteOff p 8  :: IO Int32
    b <- peekByteOff p 12 :: IO Int32
    return (l, t, r, b)

setCapture :: HWND -> IO ()
setCapture hwnd = c_SetCapture hwnd >> return ()

releaseCapture :: IO ()
releaseCapture = c_ReleaseCapture >> return ()

queryPerformanceFrequency :: IO Int64
queryPerformanceFrequency =
  alloca $ \p -> do
    _ <- c_QueryPerformanceFrequency p
    peek p

queryPerformanceCounter :: IO Int64
queryPerformanceCounter =
  alloca $ \p -> do
    _ <- c_QueryPerformanceCounter p
    peek p

setCurrentDirectoryW :: String -> IO Bool
setCurrentDirectoryW dir =
  withWideString dir $ \p -> do
    r <- c_SetCurrentDirectory p
    return (r /= 0)

-- | Enable per-monitor DPI awareness V2 (must be called before window creation).
-- This ensures the window gets physical pixels, not DPI-scaled logical pixels.
setDpiAwareness :: IO ()
setDpiAwareness = do
  -- DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2 = (HANDLE)-4
  let ctx = intPtrToPtr (-4)
  r <- c_SetProcessDpiAwarenessContext ctx
  if r /= 0
    then putStrLn "[DPI] Per-monitor DPI awareness V2 enabled"
    else putStrLn "[DPI] SetProcessDpiAwarenessContext failed (may already be set via manifest)"

-- | Get primary monitor resolution in physical pixels.
-- Must be called AFTER setDpiAwareness for accurate results.
getScreenSize :: IO (Int32, Int32)
getScreenSize = do
  w <- c_GetSystemMetrics 0   -- SM_CXSCREEN
  h <- c_GetSystemMetrics 1   -- SM_CYSCREEN
  return (w, h)

-- | Show a process-modal native error that remains visible until the person
-- acknowledges it.  SETFOREGROUND + TOPMOST keeps it above the launch splash.
showErrorMessage :: String -> String -> IO ()
showErrorMessage title message =
  withWideString message $ \messageW ->
    withWideString title $ \titleW -> do
      let mbIconError = 0x00000010
          mbSetForeground = 0x00010000
          mbTopmost = 0x00040000
      _ <- c_MessageBox nullPtr messageW titleW
        (mbIconError .|. mbSetForeground .|. mbTopmost)
      pure ()

-- ================================================================
-- Helpers
-- ================================================================

withWideString :: String -> (Ptr CWchar -> IO a) -> IO a
withWideString = withCWString

loWord :: IntPtr -> Word32
loWord x = fromIntegral x .&. 0xFFFF

hiWord :: IntPtr -> Word32
hiWord x = fromIntegral (shiftR (fromIntegral x :: Word64) 16) .&. 0xFFFF

signedLoWord :: IntPtr -> Int32
signedLoWord x = fromIntegral (fromIntegral (fromIntegral x .&. (0xFFFF :: WordPtr)) :: Int16)

signedHiWord :: IntPtr -> Int32
signedHiWord x = fromIntegral (fromIntegral (shiftR (fromIntegral x :: Word64) 16 .&. 0xFFFF) :: Int16)

-- | GET_WHEEL_DELTA_WPARAM: signed high word of WPARAM
getWheelDelta :: WPARAM -> Float
getWheelDelta w = fromIntegral (fromIntegral (shiftR (fromIntegral w :: Word64) 16 .&. 0xFFFF) :: Int16) / 120.0

-- ================================================================
-- File dialogs (comdlg32)
-- ================================================================

foreign import ccall "GetOpenFileNameW"
  c_GetOpenFileName :: Ptr Word8 -> IO Int32

-- | Show a native Windows file open dialog. Returns Nothing if cancelled.
-- Filter string uses embedded nulls: "Desc\0*.ext;*.ext2\0Desc2\0*.*\0"
-- (withCWString adds final null for double-null termination)
openFileDialog :: HWND -> String -> String -> IO (Maybe String)
openFileDialog hwnd title filterStr = openFileDialogIn hwnd title filterStr Nothing

-- | 'openFileDialog' opening in @initialDir@ when given ([SUITE] rule 7's @start_dir@).
openFileDialogIn :: HWND -> String -> String -> Maybe String -> IO (Maybe String)
openFileDialogIn hwnd title filterStr initialDir = maybe ($ nullPtr) withWideString initialDir $ \pDir -> do
  -- OPENFILENAMEW is 152 bytes on x64
  let ofnSize = 152 :: Int
  allocaBytes ofnSize $ \ofn -> do
    -- File name buffer (MAX_PATH = 260 wide chars)
    allocaBytes (260 * 2) $ \fileBuf -> do
      -- Zero everything
      fillBytes ofn 0 ofnSize
      fillBytes fileBuf 0 (260 * 2)
      withWideString filterStr $ \pFilter ->
        withWideString title $ \pTitle -> do
          -- OPENFILENAMEW layout on x64:
          --   0: lStructSize (DWORD + 4 pad)
          --   8: hwndOwner (HWND)
          --  16: hInstance
          --  24: lpstrFilter (LPCWSTR)
          --  32: lpstrCustomFilter
          --  40: nMaxCustFilter + nFilterIndex (two DWORDs)
          --  48: lpstrFile (LPWSTR)
          --  56: nMaxFile (DWORD + 4 pad)
          --  64: lpstrFileTitle
          --  72: nMaxFileTitle (DWORD + 4 pad)
          --  80: lpstrInitialDir
          --  88: lpstrTitle (LPCWSTR)
          --  96: Flags (DWORD)
          pokeByteOff ofn 0 (fromIntegral ofnSize :: Word32)
          pokeByteOff ofn 8 hwnd
          pokeByteOff ofn 24 pFilter
          pokeByteOff ofn 48 fileBuf
          pokeByteOff ofn 56 (260 :: Word32)
          pokeByteOff ofn 80 pDir
          pokeByteOff ofn 88 pTitle
          -- OFN_FILEMUSTEXIST | OFN_PATHMUSTEXIST | OFN_NOCHANGEDIR
          pokeByteOff ofn 96 (0x00001000 .|. 0x00000800 .|. 0x00000008 :: Word32)
          r <- c_GetOpenFileName ofn
          if r /= 0
            then Just <$> peekCWString fileBuf
            else return Nothing

-- ================================================================
-- Clipboard (user32)
-- ================================================================

foreign import ccall "OpenClipboard"
  c_OpenClipboard :: HWND -> IO Int32

foreign import ccall "CloseClipboard"
  c_CloseClipboard :: IO Int32

foreign import ccall "EmptyClipboard"
  c_EmptyClipboard :: IO Int32

foreign import ccall "SetClipboardData"
  c_SetClipboardData :: Word32 -> Ptr () -> IO (Ptr ())

foreign import ccall "GetClipboardData"
  c_GetClipboardData :: Word32 -> IO (Ptr ())

foreign import ccall "GlobalAlloc"
  c_GlobalAlloc :: Word32 -> CSize -> IO (Ptr ())

foreign import ccall "GlobalLock"
  c_GlobalLock :: Ptr () -> IO (Ptr ())

foreign import ccall "GlobalUnlock"
  c_GlobalUnlock :: Ptr () -> IO Int32

foreign import ccall "GlobalFree"
  c_GlobalFree :: Ptr () -> IO (Ptr ())

-- | UTF-16-encode a Char as 1 or 2 CWchar code units. M29: code points above
-- U+FFFF (astral plane — emoji, etc.) become a surrogate pair; the old
-- @map (toEnum . fromEnum)@ truncated them to 16 bits, corrupting the text.
charToUtf16 :: Char -> [CWchar]
charToUtf16 c =
  let n = fromEnum c
  in if n <= 0xFFFF
       then [fromIntegral n]
       else let n' = n - 0x10000
                hi = 0xD800 + (n' `shiftR` 10)
                lo = 0xDC00 + (n' .&. 0x3FF)
            in [fromIntegral hi, fromIntegral lo]

-- | Copy text to the Windows clipboard.
setClipboardText :: String -> IO Bool
setClipboardText str = do
  let wchars = concatMap charToUtf16 str :: [CWchar]  -- M29: proper UTF-16, was 16-bit truncation
      byteLen = (length wchars + 1) * sizeOf (undefined :: CWchar)
  -- GMEM_MOVEABLE = 0x0002
  hMem <- c_GlobalAlloc 0x0002 (fromIntegral byteLen)
  if hMem == nullPtr then return False
  else do
    pLock <- c_GlobalLock hMem
    if pLock == nullPtr
      then c_GlobalFree hMem >> return False  -- M29: free on GlobalLock failure (was leaked)
      else do
        pokeArray (castPtr pLock :: Ptr CWchar) (wchars ++ [0])
        _ <- c_GlobalUnlock hMem
        r <- c_OpenClipboard nullPtr
        if r == 0
          then c_GlobalFree hMem >> return False  -- M29: free on OpenClipboard failure (was leaked)
          else do
            _ <- c_EmptyClipboard
            -- CF_UNICODETEXT = 13
            ok <- c_SetClipboardData 13 hMem
            _ <- c_CloseClipboard
            -- M29: the clipboard takes ownership of hMem only on success; on
            -- failure (null) we still own it, so free it to avoid the leak.
            if ok == nullPtr then c_GlobalFree hMem >> return False else return True

-- | Get text from the Windows clipboard. Returns Nothing if empty or not text.
getClipboardText :: IO (Maybe String)
getClipboardText = do
  r <- c_OpenClipboard nullPtr
  if r == 0 then return Nothing
  else do
    -- CF_UNICODETEXT = 13
    hData <- c_GetClipboardData 13
    if hData == nullPtr
      then c_CloseClipboard >> return Nothing
      else do
        pLock <- c_GlobalLock hData
        if pLock == nullPtr
          then c_CloseClipboard >> return Nothing
          else do
            s <- peekCWString (castPtr pLock)
            _ <- c_GlobalUnlock hData
            _ <- c_CloseClipboard
            return (Just s)
