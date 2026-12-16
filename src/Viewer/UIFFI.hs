-- | FFI bridge for declarative ImGui UI.
-- Marshals [UICmd] to C UICommand array, submits to engine,
-- unmarshals returned UIEvent array.
module Viewer.UIFFI
  ( submitUI
  , submitUIRaw
  , UISubmitBuf(..)
  , newUISubmitBuf
  , pokeUISubmitBuf
  , submitUIResubmit
  , getLastInputText
  , getInputBuf
  , setInputBuf
  , rendererImGuiWantsMouse
  , rendererImGuiWantsKeyboard
  , rendererSizeofUICommand
  , rendererSizeofUIEvent
  , getFocusedWindowId
  , setDockTopInset
  , setDockBottomInset
  , getWorkAreaTop
  , getOnAirWidth
  , getStatusHeight
  , getDockedPanelIds
  ) where

import Foreign
import Foreign.C.Types
import Data.Word
import Data.IORef
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE

import Viewer.UITypes

-- | Raw FFI imports
foreign import ccall "renderer_submit_ui"
  c_renderer_submit_ui :: Ptr UICmdRaw -> Word32 -> Ptr UIEventRaw -> Word32 -> IO Word32

foreign import ccall "renderer_imgui_wants_mouse"
  rendererImGuiWantsMouse :: IO Word8

foreign import ccall "renderer_imgui_wants_keyboard"
  rendererImGuiWantsKeyboard :: IO Word8

foreign import ccall "renderer_sizeof_ui_command"
  rendererSizeofUICommand :: IO Word32

foreign import ccall "renderer_sizeof_ui_event"
  rendererSizeofUIEvent :: IO Word32

foreign import ccall "renderer_get_last_input_text"
  c_get_last_input_text :: Ptr CChar -> Word32 -> IO ()

foreign import ccall "renderer_get_input_buf"
  c_get_input_buf :: Word32 -> Ptr CChar -> Word32 -> IO ()

foreign import ccall "renderer_set_input_buf"
  c_set_input_buf :: Word32 -> Ptr CChar -> IO ()

foreign import ccall "renderer_get_focused_window_id"
  getFocusedWindowId :: IO Word32

foreign import ccall "renderer_set_dock_top_inset"
  c_set_dock_top_inset :: CFloat -> IO ()

foreign import ccall "renderer_get_workarea_top"
  c_get_workarea_top :: IO CFloat

foreign import ccall "renderer_get_onair_width"
  c_get_onair_width :: IO CFloat

-- | Tell the engine how much height to reserve below the menu bar for the status
-- bar, so left/right-docked panels begin below it. Pass the status-bar height when
-- the bar is visible, 0 when it is hidden.
setDockTopInset :: Float -> IO ()
setDockTopInset reservePx = c_set_dock_top_inset (realToFrac reservePx)

foreign import ccall "renderer_set_dock_bottom_inset"
  c_set_dock_bottom_inset :: CFloat -> IO ()

-- | Tell the engine how much height to reserve at the BOTTOM of the dockspace for
-- the toolbar, so docked panels sit above it. Toolbar height when shown, 0 hidden.
setDockBottomInset :: Float -> IO ()
setDockBottomInset reservePx = c_set_dock_bottom_inset (realToFrac reservePx)

-- | Work-area top: client-Y just below the main menu bar (ImGui WorkPos.y). Used to
-- pin the status bar flush against the menu bar with no gap.
getWorkAreaTop :: IO Float
getWorkAreaTop = realToFrac <$> c_get_workarea_top

-- | Live content width (px) of the On Air panel (last frame; 0 until it renders
-- once). Used to scale the equalizer bars to the window width.
foreign import ccall "renderer_get_status_height"
  c_get_status_height :: IO CFloat

{-# INLINE getStatusHeight #-}
getStatusHeight :: IO Float
getStatusHeight = realToFrac <$> c_get_status_height

getOnAirWidth :: IO Float
getOnAirWidth = realToFrac <$> c_get_onair_width

foreign import ccall "renderer_get_docked_ids"
  c_get_docked_ids :: Ptr Word32 -> Word32 -> IO Word32

-- | Window ids (= panel toggle ids) that were docked in the last frame. Used at
-- save time to persist only docked panels across launches.
getDockedPanelIds :: IO [Word32]
getDockedPanelIds = allocaArray 64 $ \buf -> do
  n <- c_get_docked_ids buf 64
  peekArray (fromIntegral n) buf

-- ImGui input buffers hold UTF-8. peekCString / withCString go through GHC's LOCALE encoding,
-- which on Windows is the ANSI code page, so every non-ASCII character the user typed (an "é",
-- an emoji) was garbled on its way into what we SEND (owner bug batch 2, section 6). These three
-- decode and encode UTF-8 explicitly. Lenient decode: a sequence a buffer cut in half
-- becomes U+FFFD instead of an exception.
peekUtf8 :: Ptr CChar -> IO String
peekUtf8 buf = T.unpack . TE.decodeUtf8With TEE.lenientDecode <$> BS.packCString buf

-- | Bytes the reads below take: at least the engine's largest input buffer, the Profile About's
-- 501 (engine/ui_input_buffers.h kAboutBytes = kLastTextBytes; every other field is 256). Until
-- 10-26 these read 256 and would have cut a longer About.
inputReadBytes :: Int
inputReadBytes = 512

-- | Get the last text entered in an InputText widget (after EVT_TEXT_CHANGED).
getLastInputText :: IO String
getLastInputText = allocaBytes inputReadBytes $ \buf -> do
  c_get_last_input_text buf (fromIntegral inputReadBytes)
  peekUtf8 buf

-- | Get the current content of a persistent input buffer by widget ID.
getInputBuf :: Word32 -> IO String
getInputBuf widgetId = allocaBytes inputReadBytes $ \buf -> do
  c_get_input_buf widgetId buf (fromIntegral inputReadBytes)
  peekUtf8 buf

-- | Set the content of a persistent input buffer (for pre-filling forms). UTF-8, like the reads.
setInputBuf :: Word32 -> String -> IO ()
setInputBuf widgetId text = BS.useAsCString (TE.encodeUtf8 (T.pack text)) $ \cstr ->
  c_set_input_buf widgetId cstr

-- | Submit a list of UI commands to the engine's ImGui context.
-- Returns a list of events from user interactions.
-- Must be called between rendererBeginFrame and rendererEndFrame.
submitUI :: [UICmd] -> IO [UIEvent]
submitUI [] = return []
submitUI cmds = submitUIRaw (cmdsToRaws cmds)

-- | Submit pre-marshalled raw commands directly (skips cmdToRaw).
submitUIRaw :: [UICmdRaw] -> IO [UIEvent]
submitUIRaw [] = return []
submitUIRaw rawCmds = do
  let cmdCount = length rawCmds
      maxEvents = 256
  allocaArray cmdCount $ \cmdPtr -> do
    pokeArray cmdPtr rawCmds
    allocaArray maxEvents $ \evtPtr -> do
      n <- c_renderer_submit_ui cmdPtr (fromIntegral cmdCount)
                                evtPtr (fromIntegral maxEvents)
      if n == 0
        then return []
        else do
          rawEvts <- peekArray (fromIntegral n) evtPtr
          return (map rawToEvent rawEvts)

-- | Persistent submit buffer — avoids per-frame alloca/poke on cached frames.
data UISubmitBuf = UISubmitBuf
  { usbCmdBuf  :: !(IORef (Ptr UICmdRaw))  -- persistent cmd array
  , usbEvtBuf  :: !(Ptr UIEventRaw)         -- persistent event array
  , usbCapacity :: !Int                      -- allocated cmd slots
  , usbCount   :: !(IORef Int)              -- last poked count
  }

-- | Allocate a persistent submit buffer (call once at init).
newUISubmitBuf :: Int -> IO UISubmitBuf
newUISubmitBuf maxCmds = do
  cmdBuf <- mallocArray maxCmds
  evtBuf <- mallocArray 256
  cmdRef <- newIORef cmdBuf
  cntRef <- newIORef 0
  return (UISubmitBuf cmdRef evtBuf maxCmds cntRef)

-- | Poke fresh commands into the persistent buffer (no submit yet).
pokeUISubmitBuf :: UISubmitBuf -> [UICmdRaw] -> IO ()
pokeUISubmitBuf buf rawCmds = do
  let cnt = length rawCmds
  cmdBuf <- readIORef (usbCmdBuf buf)
  -- Grow buffer if needed
  cmdBuf' <- if cnt > usbCapacity buf
    then do
      free cmdBuf
      newBuf <- mallocArray (cnt + 256)
      writeIORef (usbCmdBuf buf) newBuf
      return newBuf
    else return cmdBuf
  pokeArray cmdBuf' rawCmds
  writeIORef (usbCount buf) cnt

-- | Resubmit the same buffer contents (no poke, no marshal).
submitUIResubmit :: UISubmitBuf -> IO [UIEvent]
submitUIResubmit buf = do
  cmdBuf <- readIORef (usbCmdBuf buf)
  cnt <- readIORef (usbCount buf)
  if cnt == 0
    then return []
    else dispatchSubmit cmdBuf cnt (usbEvtBuf buf)

-- | Internal: call engine with pre-poked buffer.
dispatchSubmit :: Ptr UICmdRaw -> Int -> Ptr UIEventRaw -> IO [UIEvent]
dispatchSubmit cmdPtr cnt evtPtr = do
  n <- c_renderer_submit_ui cmdPtr (fromIntegral cnt)
                            evtPtr 256
  if n == 0
    then return []
    else do
      rawEvts <- peekArray (fromIntegral n) evtPtr
      return (map rawToEvent rawEvts)
