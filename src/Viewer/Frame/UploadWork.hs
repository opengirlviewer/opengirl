-- | What works behind the window "Upload a model" while it is open: "Viewer.Upload.Look" reads the file, follows it and draws the
-- pictures on threads of its own, and each finished picture goes to the engine here. "Viewer.GUI.UploadPanel" knows only the three
-- actions of a 'Worker', so the programs that draw panels without an engine do not link any of this.
--
-- PIN_RENDER: all three actions, and with them the pictures (rendererUiPictureSet belongs to the thread of ImGui).
module Viewer.Frame.UploadWork
  ( startUploadWork
  ) where

import Control.Monad (void)
import qualified Data.Vector.Storable as VS
import Data.Word (Word8)

import Renderer.FFI (rendererUiPictureClear, rendererUiPictureSet)
import Viewer.GUI.UploadPanel (Worker(..))
import Viewer.Upload.Look (closeLook, newLook, openFile, tick)
import Viewer.Upload.Shown (Slot, allSlots)

startUploadWork :: IO Worker
startUploadWork = do
  look <- newLook toEngine
  pure Worker
    { workOpen  = openFile look
    , workTick  = tick look
    , workClose = closeLook look >> mapM_ (rendererUiPictureClear . fromIntegral) allSlots }
{-# INLINABLE startUploadWork #-}

-- | Width, height, then red, green, blue and a fourth byte for each pixel, the top row first. The engine copies them.
toEngine :: Slot -> Int -> Int -> VS.Vector Word8 -> IO ()
toEngine slot width height pixels
  | width < 1 || height < 1 || VS.length pixels < 4 * width * height = pure ()
  | otherwise = VS.unsafeWith pixels (void . rendererUiPictureSet (fromIntegral slot) (fromIntegral width) (fromIntegral height))
