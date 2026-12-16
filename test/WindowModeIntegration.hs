{-# LANGUAGE ForeignFunctionInterface, OverloadedStrings #-}
-- Run in a disposable runtime kit (writes window_mode.txt), on a Windows GPU.
-- Exercises production UI dispatch, safe FFI/WndProc reentry and swapchain resize.
module Main where

import Control.Monad
import Data.Bits
import Data.IORef
import qualified Data.Map.Strict as Map
import Foreign
import Renderer.FFI
import Renderer.Types
import System.Environment (getArgs)
import System.IO
import Viewer.GUI.PanelState
import Viewer.GUI.Panels (processUIEvents)
import Viewer.UITypes (UIEvent(..))
import Viewer.Win32

foreign import ccall safe "SetWindowPos"
  position :: HWND -> HWND -> Int32 -> Int32 -> Int32 -> Int32 -> Word32 -> IO Int32
foreign import ccall "GetWindowLongPtrW"
  windowStyle :: HWND -> Int32 -> IO IntPtr
foreign import ccall "IsWindowVisible"
  visible :: HWND -> IO Int32
foreign import ccall "IsZoomed"
  zoomed :: HWND -> IO Int32

check :: String -> Bool -> IO ()
check label ok = unless ok (ioError (userError label))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  setDpiAwareness
  (sw, sh) <- getScreenSize
  instanceHandle <- getModuleHandle
  cursor <- loadCursor
  resizeCount <- newIORef (0 :: Int)
  proc <- mkWndProc $ \hw msg wp lp ->
    if msg == WM_SIZE then do
      modifyIORef' resizeCount (+1)
      rendererNotifyResize (loWord lp) (hiWord lp)
      pure 0
    else defWindowProc hw msg wp lp
  withWideString "OpenGirlWindowModeIntegration" $ \name -> do
    _ <- registerClassEx (CS_HREDRAW .|. CS_VREDRAW) proc instanceHandle cursor name
    hwnd <- createWindowBorderless name name 0 0 sw sh instanceHandle
    check "create window" (hwnd /= nullPtr)
    with (RendererConfig (ptrToWordPtr hwnd) (fromIntegral sw) (fromIntegral sh) False 0) rendererInit
    gs <- newGUIStateWith Map.empty
    let frames n = replicateM_ n $ do
          rendererPrepareFrame
          rendererBeginFrame
          rendererEndFrame
        assertMode windowed = do
          actual <- (/= 0) <$> rendererIsWindowed
          style <- windowStyle hwnd (-16)
          z <- zoomed hwnd
          v <- visible hwnd
          check "mode getter" (actual == windowed)
          check "native style" $ if windowed
            then style .&. fromIntegral WS_OVERLAPPEDWINDOW == fromIntegral WS_OVERLAPPEDWINDOW
              && style .&. fromIntegral WS_POPUP == 0 && z == 0
            else style .&. fromIntegral WS_POPUP /= 0
              && style .&. fromIntegral WS_OVERLAPPEDWINDOW == 0
          check "hidden fixture stays hidden" (v == 0)
        switch windowed = do
          processUIEvents gs [CheckboxToggled 19046 windowed]
          assertMode windowed
          state <- readIORef (gsWindowedMode gs)
          saved <- loadWindowedMode
          check "UI state and persisted mode" (state == windowed && saved == Just windowed)
          (_, _, w, h) <- getClientRect hwnd
          putStrLn $ "WINDOW-CHECK mode=" ++ show windowed ++ " expected-present=" ++ show w ++ "x" ++ show h
          frames 2
    assertMode False
    saved <- loadWindowedMode
    if null args then do
      check "fresh kit keeps fullscreen default" (saved == Nothing)
      writeFile "window_mode.txt" "invalid-setting\n"
      invalid <- loadWindowedMode
      check "invalid setting keeps existing startup default" (invalid == Nothing)
      frames 2
      switch True
      (_, _, w, h) <- getClientRect hwnd
      check "normal window is smaller than monitor" (w < sw && h < sh && w > 0 && h > 0)
      beforeDrag <- rendererGetEngineFrameCount
      _ <- position hwnd nullPtr 70 70 900 650 0x0014
      frames 1
      -- Final size lands during the 10-frame cooldown and must not be discarded.
      _ <- position hwnd nullPtr 90 90 960 700 0x0014
      finalRect@(_, _, rw, rh) <- getClientRect hwnd
      putStrLn $ "WINDOW-CHECK drag expected-present=" ++ show rw ++ "x" ++ show rh
      frames 14
      afterDrag <- rendererGetEngineFrameCount
      check "rendering resumes after drag resize" (afterDrag > beforeDrag + 2)
      switch False
      (_, _, fw, fh) <- getClientRect hwnd
      check "fullscreen covers the monitor" (fw == sw && fh == sh)
      switch True
      restored <- getClientRect hwnd
      check "normal bounds restored" (restored == finalRect)
      -- Rapid changes within the resize cooldown must apply every time.
      replicateM_ 2 (switch False >> switch True)
      rendererSetRenderResolution 1080
      frames 2
      switch False
      switch True
      processUIEvents gs [ButtonClicked 19070]
      assertMode False
      resetSaved <- loadWindowedMode
      check "reset persists fullscreen" (resetSaved == Just False)
      frames 2
      switch True
      count <- readIORef resizeCount
      check "Win32 synchronously reentered the Haskell callback" (count >= 6)
      putStrLn $ "WINDOW-MODE-INTEGRATION: PASS resize-callbacks=" ++ show count
    else do
      let expected = args == ["Windowed"]
      check "saved choice survives process relaunch" (saved == Just expected)
      -- Same renderer-ready order as the viewer: render resolution, then mode.
      rendererSetRenderResolution 1080
      forM_ saved $ \w -> rendererSetWindowed (if w then 1 else 0) >>= check "startup switch" . (/= 0)
      assertMode expected
      frames 2
      switch (not expected) -- leave the opposite choice for the next process
      putStrLn $ "WINDOW-MODE-RELAUNCH: PASS saved=" ++ show expected
    rendererShutdown
    destroyWindow hwnd
    unregisterClass name instanceHandle
  freeHaskellFunPtr proc
