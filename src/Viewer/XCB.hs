{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | XCB windowing FFI for Linux. Mirrors Viewer.Win32 interface.
-- Provides window creation, event polling, keycode translation,
-- and POSIX high-resolution timer via clock_gettime.
module Viewer.XCB
  ( -- * Types
    XcbConnection
  , XcbWindow
  , XcbWindowState(..)
    -- * Window lifecycle
  , xcbCreateWindow
  , xcbDestroyWindow
  , xcbBindForVulkan
    -- * Event polling
  , XcbEvent(..)
  , XcbKey(..)
  , XcbMouseButton(..)
  , xcbPollEvents
    -- * Mouse capture
  , xcbGrabPointer
  , xcbUngrabPointer
    -- * Timer
  , xcbTimerFrequency
  , xcbTimerCounter
    -- * Window state
  , xcbWindowSize
  ) where

import Foreign
import Foreign.C
import Data.Word
import Data.Int
import Data.Bits
import Data.IORef

-- ================================================================
-- Types
-- ================================================================

type XcbConnection = Ptr ()
type XcbWindow     = Word32

data XcbWindowState = XcbWindowState
  { xwConnection  :: !XcbConnection
  , xwWindow      :: !XcbWindow
  , xwDeleteAtom  :: !Word32
  , xwWidth       :: !(IORef Word32)
  , xwHeight      :: !(IORef Word32)
  , xwLastMouseX  :: !(IORef Int32)
  , xwLastMouseY  :: !(IORef Int32)
  }

-- ================================================================
-- Events
-- ================================================================

data XcbKey
  = XKeyW | XKeyA | XKeyS | XKeyD
  | XKeyQ | XKeyE | XKeyR | XKeyF
  | XKeyZ | XKeyX | XKeyC | XKeyV
  | XKeyI | XKeyM | XKeyG | XKeyH
  | XKeyJ | XKeyK | XKeyL | XKeyN
  | XKeyO | XKeyP | XKeyT | XKeyU
  | XKeyY | XKeyB
  | XKeySpace | XKeyLShift | XKeyEscape
  | XKeyLeft | XKeyRight | XKeyUp | XKeyDown
  | XKeyF1 | XKeyF2 | XKeyF3 | XKeyF4 | XKeyF5
  | XKeyF6 | XKeyF7 | XKeyF8 | XKeyF9 | XKeyF10
  | XKeyF11 | XKeyF12
  | XKeyEnter | XKeyTab | XKeyBackspace | XKeyDelete
  | XKeyLCtrl | XKeyRCtrl | XKeyLAlt | XKeyRAlt
  | XKeyUnknown
  deriving (Show, Eq)

data XcbMouseButton = XButtonLeft | XButtonMiddle | XButtonRight
  deriving (Show, Eq)

data XcbEvent
  = XEvClose
  | XEvResize  !Word32 !Word32
  | XEvKeyDown !XcbKey
  | XEvKeyUp   !XcbKey
  | XEvMouseButtonDown !XcbMouseButton !Int32 !Int32
  | XEvMouseButtonUp   !XcbMouseButton !Int32 !Int32
  | XEvMouseMove !Int32 !Int32 !Int32 !Int32  -- x y dx dy
  | XEvMouseWheel !Float
  deriving (Show)

-- ================================================================
-- XCB FFI imports
-- ================================================================

foreign import ccall "xcb_connect"
  c_xcb_connect :: CString -> Ptr CInt -> IO XcbConnection

foreign import ccall "xcb_connection_has_error"
  c_xcb_connection_has_error :: XcbConnection -> IO CInt

foreign import ccall "xcb_disconnect"
  c_xcb_disconnect :: XcbConnection -> IO ()

foreign import ccall "xcb_get_setup"
  c_xcb_get_setup :: XcbConnection -> IO (Ptr ())

foreign import ccall "xcb_generate_id"
  c_xcb_generate_id :: XcbConnection -> IO Word32

-- xcb_create_window: conn depth wid parent x y w h border class visual mask values
foreign import ccall "xcb_create_window"
  c_xcb_create_window :: XcbConnection -> Word8 -> Word32 -> Word32
                      -> Int16 -> Int16 -> Word16 -> Word16
                      -> Word16 -> Word16 -> Word32
                      -> Word32 -> Ptr Word32 -> IO ()

foreign import ccall "xcb_map_window"
  c_xcb_map_window :: XcbConnection -> Word32 -> IO ()

foreign import ccall "xcb_flush"
  c_xcb_flush :: XcbConnection -> IO CInt

foreign import ccall "xcb_poll_for_event"
  c_xcb_poll_for_event :: XcbConnection -> IO (Ptr ())

foreign import ccall "xcb_destroy_window"
  c_xcb_destroy_window :: XcbConnection -> Word32 -> IO ()

foreign import ccall "xcb_intern_atom"
  c_xcb_intern_atom :: XcbConnection -> Word8 -> Word16 -> CString -> IO Word32

foreign import ccall "xcb_intern_atom_reply"
  c_xcb_intern_atom_reply :: XcbConnection -> Word32 -> Ptr (Ptr ()) -> IO (Ptr ())

foreign import ccall "xcb_change_property"
  c_xcb_change_property :: XcbConnection -> Word8 -> Word32 -> Word32 -> Word32
                        -> Word8 -> Word32 -> Ptr () -> IO ()

foreign import ccall "xcb_grab_pointer"
  c_xcb_grab_pointer :: XcbConnection -> Word8 -> Word32 -> Word16
                     -> Word8 -> Word8 -> Word32 -> Word32 -> Word32 -> IO Word32

foreign import ccall "xcb_ungrab_pointer"
  c_xcb_ungrab_pointer :: XcbConnection -> Word32 -> IO ()

-- Engine globals for Vulkan surface creation
foreign import ccall "&g_xcbConnection"
  ptr_g_xcbConnection :: Ptr XcbConnection

foreign import ccall "&g_xcbWindow"
  ptr_g_xcbWindow :: Ptr Word32

-- POSIX clock_gettime
foreign import ccall "clock_gettime"
  c_clock_gettime :: CInt -> Ptr () -> IO CInt

-- ================================================================
-- XCB constants
-- ================================================================

xcbCopyFromParent :: Word8
xcbCopyFromParent = 0

xcbWindowClassInputOutput :: Word16
xcbWindowClassInputOutput = 1

xcbCwBackPixel, xcbCwEventMask :: Word32
xcbCwBackPixel  = 2
xcbCwEventMask  = 2048

xcbEventMaskKeyPress, xcbEventMaskKeyRelease :: Word32
xcbEventMaskButtonPress, xcbEventMaskButtonRelease :: Word32
xcbEventMaskPointerMotion, xcbEventMaskStructureNotify :: Word32
xcbEventMaskExposure :: Word32
xcbEventMaskKeyPress        = 0x00000001
xcbEventMaskKeyRelease      = 0x00000002
xcbEventMaskButtonPress     = 0x00000004
xcbEventMaskButtonRelease   = 0x00000008
xcbEventMaskPointerMotion   = 0x00000040
xcbEventMaskStructureNotify = 0x00020000
xcbEventMaskExposure        = 0x00008000

xcbPropModeReplace :: Word8
xcbPropModeReplace = 0

-- XCB event response types
xcbKeyPress, xcbKeyRelease :: Word8
xcbButtonPress, xcbButtonRelease :: Word8
xcbMotionNotify, xcbConfigureNotify, xcbClientMessage :: Word8
xcbKeyPress        = 2
xcbKeyRelease      = 3
xcbButtonPress     = 4
xcbButtonRelease   = 5
xcbMotionNotify    = 6
xcbConfigureNotify = 22
xcbClientMessage   = 33

-- CLOCK_MONOTONIC
clockMonotonic :: CInt
clockMonotonic = 1

-- ================================================================
-- Screen access (manual parsing, avoids struct-by-value return)
-- ================================================================

-- | Get the first screen from the XCB setup.
-- xcb_setup_t layout: 40-byte fixed header, then vendor (padded to 4),
-- then pixmap formats (8 bytes each), then screens.
getFirstScreen :: XcbConnection -> IO (Ptr ())
getFirstScreen conn = do
  setup <- c_xcb_get_setup conn
  vendorLen <- peekByteOff setup 24 :: IO Word16
  formatLen <- peekByteOff setup 29 :: IO Word8
  let vendorPadded = (fromIntegral vendorLen + 3) .&. complement 3
      formatBytes  = fromIntegral formatLen * 8
      screenOffset = 40 + vendorPadded + formatBytes
  return (setup `plusPtr` screenOffset)

-- xcb_screen_t fields:
--   offset  0: root (uint32)
--   offset 12: black_pixel (uint32)
--   offset 32: root_visual (uint32)
--   offset 38: root_depth (uint8)
screenRoot :: Ptr () -> IO Word32
screenRoot p = peekByteOff p 0

screenBlackPixel :: Ptr () -> IO Word32
screenBlackPixel p = peekByteOff p 12

screenRootVisual :: Ptr () -> IO Word32
screenRootVisual p = peekByteOff p 32

screenRootDepth :: Ptr () -> IO Word8
screenRootDepth p = peekByteOff p 38

-- ================================================================
-- Keycode translation (from platform_window_xcb.cpp)
-- ================================================================

translateKeycode :: Word8 -> XcbKey
translateKeycode kc = case kc of
  25  -> XKeyW;      38  -> XKeyA;      39  -> XKeyS;      40  -> XKeyD
  24  -> XKeyQ;      26  -> XKeyE;      27  -> XKeyR;      41  -> XKeyF
  52  -> XKeyZ;      53  -> XKeyX;      54  -> XKeyC;      55  -> XKeyV
  65  -> XKeySpace;  50  -> XKeyLShift; 9   -> XKeyEscape
  113 -> XKeyLeft;   114 -> XKeyRight;  111 -> XKeyUp;     116 -> XKeyDown
  67  -> XKeyF1;     68  -> XKeyF2;     69  -> XKeyF3;     70  -> XKeyF4
  71  -> XKeyF5;     72  -> XKeyF6;     73  -> XKeyF7;     74  -> XKeyF8
  75  -> XKeyF9;     76  -> XKeyF10;    95  -> XKeyF11;    96  -> XKeyF12
  36  -> XKeyEnter;  23  -> XKeyTab;    22  -> XKeyBackspace; 119 -> XKeyDelete
  37  -> XKeyLCtrl;  105 -> XKeyRCtrl;  64  -> XKeyLAlt;   108 -> XKeyRAlt
  31  -> XKeyI;      58  -> XKeyM;      42  -> XKeyG;      43  -> XKeyH
  44  -> XKeyJ;      45  -> XKeyK;      46  -> XKeyL;      57  -> XKeyN
  32  -> XKeyO;      33  -> XKeyP;      28  -> XKeyT;      30  -> XKeyU
  29  -> XKeyY;      56  -> XKeyB
  _   -> XKeyUnknown

-- ================================================================
-- Window creation
-- ================================================================

xcbCreateWindow :: String -> Int32 -> Int32 -> IO XcbWindowState
xcbCreateWindow title w h = do
  conn <- c_xcb_connect nullPtr nullPtr
  err <- c_xcb_connection_has_error conn
  if err /= 0
    then error "XCB: Failed to connect to X server"
    else do
      screen <- getFirstScreen conn
      root <- screenRoot screen
      rootVis <- screenRootVisual screen
      blackPx <- screenBlackPixel screen
      rootDp <- screenRootDepth screen

      wid <- c_xcb_generate_id conn
      let eventMask = xcbEventMaskKeyPress .|. xcbEventMaskKeyRelease
                  .|. xcbEventMaskButtonPress .|. xcbEventMaskButtonRelease
                  .|. xcbEventMaskPointerMotion .|. xcbEventMaskStructureNotify
                  .|. xcbEventMaskExposure
          valueMask = xcbCwBackPixel .|. xcbCwEventMask
      allocaArray 2 $ \valPtr -> do
        pokeElemOff valPtr 0 blackPx
        pokeElemOff valPtr 1 eventMask
        c_xcb_create_window conn rootDp wid root
          0 0 (fromIntegral w) (fromIntegral h)
          0 xcbWindowClassInputOutput rootVis
          valueMask valPtr

      -- Set window title
      withCStringLen title $ \(titlePtr, titleLen) ->
        c_xcb_change_property conn xcbPropModeReplace wid
          39 31 8 (fromIntegral titleLen) (castPtr titlePtr)
          -- 39 = XCB_ATOM_WM_NAME, 31 = XCB_ATOM_STRING

      -- Set up WM_DELETE_WINDOW protocol
      protoCookie <- withCString "WM_PROTOCOLS" $ \s ->
        c_xcb_intern_atom conn 1 12 s
      protoReply <- c_xcb_intern_atom_reply conn protoCookie nullPtr
      protoAtom <- peekByteOff protoReply 8 :: IO Word32

      delCookie <- withCString "WM_DELETE_WINDOW" $ \s ->
        c_xcb_intern_atom conn 0 16 s
      delReply <- c_xcb_intern_atom_reply conn delCookie nullPtr
      delAtom <- peekByteOff delReply 8 :: IO Word32

      alloca $ \atomPtr -> do
        poke atomPtr delAtom
        c_xcb_change_property conn xcbPropModeReplace wid
          protoAtom 4 32 1 (castPtr atomPtr)

      free protoReply
      free delReply

      c_xcb_map_window conn wid
      _ <- c_xcb_flush conn

      widthRef  <- newIORef (fromIntegral w)
      heightRef <- newIORef (fromIntegral h)
      mouseXRef <- newIORef 0
      mouseYRef <- newIORef 0

      return $ XcbWindowState conn wid delAtom widthRef heightRef mouseXRef mouseYRef

-- ================================================================
-- Window destruction
-- ================================================================

xcbDestroyWindow :: XcbWindowState -> IO ()
xcbDestroyWindow xw = do
  c_xcb_destroy_window (xwConnection xw) (xwWindow xw)
  c_xcb_disconnect (xwConnection xw)

-- ================================================================
-- Bind for Vulkan (set engine globals)
-- ================================================================

xcbBindForVulkan :: XcbWindowState -> IO ()
xcbBindForVulkan xw = do
  poke ptr_g_xcbConnection (xwConnection xw)
  poke ptr_g_xcbWindow (xwWindow xw)

-- ================================================================
-- Event polling
-- ================================================================

xcbPollEvents :: XcbWindowState -> IO [XcbEvent]
xcbPollEvents xw = go []
  where
    conn = xwConnection xw
    go !acc = do
      evPtr <- c_xcb_poll_for_event conn
      if evPtr == nullPtr
        then return (reverse acc)
        else do
          responseType <- peekByteOff evPtr 0 :: IO Word8
          let rt = responseType .&. 0x7F  -- mask off send_event bit
          ev <- parseEvent rt evPtr
          free evPtr
          case ev of
            Just e  -> go (e : acc)
            Nothing -> go acc

    parseEvent :: Word8 -> Ptr () -> IO (Maybe XcbEvent)
    parseEvent rt p
      | rt == xcbKeyPress = do
          kc <- peekByteOff p 1 :: IO Word8
          return $ Just (XEvKeyDown (translateKeycode kc))

      | rt == xcbKeyRelease = do
          kc <- peekByteOff p 1 :: IO Word8
          return $ Just (XEvKeyUp (translateKeycode kc))

      | rt == xcbButtonPress = do
          detail <- peekByteOff p 1 :: IO Word8
          ex <- peekByteOff p 24 :: IO Int16
          ey <- peekByteOff p 26 :: IO Int16
          case detail of
            4 -> return $ Just (XEvMouseWheel 1.0)     -- scroll up
            5 -> return $ Just (XEvMouseWheel (-1.0))   -- scroll down
            _ -> return $ Just (XEvMouseButtonDown (xcbButton detail)
                                (fromIntegral ex) (fromIntegral ey))

      | rt == xcbButtonRelease = do
          detail <- peekByteOff p 1 :: IO Word8
          ex <- peekByteOff p 24 :: IO Int16
          ey <- peekByteOff p 26 :: IO Int16
          if detail >= 4
            then return Nothing  -- scroll buttons don't have release
            else return $ Just (XEvMouseButtonUp (xcbButton detail)
                                 (fromIntegral ex) (fromIntegral ey))

      | rt == xcbMotionNotify = do
          ex <- peekByteOff p 24 :: IO Int16
          ey <- peekByteOff p 26 :: IO Int16
          lastX <- readIORef (xwLastMouseX xw)
          lastY <- readIORef (xwLastMouseY xw)
          let mx = fromIntegral ex
              my = fromIntegral ey
              dx = mx - lastX
              dy = my - lastY
          writeIORef (xwLastMouseX xw) mx
          writeIORef (xwLastMouseY xw) my
          return $ Just (XEvMouseMove mx my dx dy)

      | rt == xcbConfigureNotify = do
          w' <- peekByteOff p 20 :: IO Word16
          h' <- peekByteOff p 22 :: IO Word16
          curW <- readIORef (xwWidth xw)
          curH <- readIORef (xwHeight xw)
          let newW = fromIntegral w'
              newH = fromIntegral h'
          if newW /= curW || newH /= curH
            then do
              writeIORef (xwWidth xw) newW
              writeIORef (xwHeight xw) newH
              return $ Just (XEvResize newW newH)
            else return Nothing

      | rt == xcbClientMessage = do
          -- data32[0] is at offset 12
          atom <- peekByteOff p 12 :: IO Word32
          if atom == xwDeleteAtom xw
            then return $ Just XEvClose
            else return Nothing

      | otherwise = return Nothing

    xcbButton :: Word8 -> XcbMouseButton
    xcbButton 1 = XButtonLeft
    xcbButton 2 = XButtonMiddle
    xcbButton _ = XButtonRight

-- ================================================================
-- Mouse capture
-- ================================================================

xcbGrabPointer :: XcbWindowState -> IO ()
xcbGrabPointer xw = do
  let mask = xcbEventMaskButtonRelease .|. xcbEventMaskPointerMotion
  _ <- c_xcb_grab_pointer (xwConnection xw) 1 (xwWindow xw)
         (fromIntegral mask) 1 1 0 0 0
         -- owner_events=1, pointer_mode=async(1), keyboard_mode=async(1)
  _ <- c_xcb_flush (xwConnection xw)
  return ()

xcbUngrabPointer :: XcbWindowState -> IO ()
xcbUngrabPointer xw = do
  c_xcb_ungrab_pointer (xwConnection xw) 0  -- XCB_CURRENT_TIME = 0
  _ <- c_xcb_flush (xwConnection xw)
  return ()

-- ================================================================
-- Window size
-- ================================================================

xcbWindowSize :: XcbWindowState -> IO (Word32, Word32)
xcbWindowSize xw = do
  w <- readIORef (xwWidth xw)
  h <- readIORef (xwHeight xw)
  return (w, h)

-- ================================================================
-- Timer (POSIX clock_gettime CLOCK_MONOTONIC)
-- ================================================================

xcbTimerFrequency :: IO Int64
xcbTimerFrequency = return 1000000000  -- nanoseconds

xcbTimerCounter :: IO Int64
xcbTimerCounter =
  allocaBytes 16 $ \p -> do
    _ <- c_clock_gettime clockMonotonic p
    sec  <- peekByteOff p 0 :: IO Int64
    nsec <- peekByteOff p 8 :: IO Int64
    return (sec * 1000000000 + nsec)
