-- | Hide-all-HUDs toggle (owner voice 2026-09-26 23:56): F9 or the status-bar "HUDs" button.
-- Hidden HUDs stay attached and their scripts keep running (AOs etc.); they are only not drawn
-- and take no clicks (no invisible click targets). HUD texture pinning is unaffected, so showing
-- them again is instant. Default at login: shown. Written on the UI thread, read on the render
-- thread: a single IORef Bool, atomic toggle.
--
-- Floating object text (hovertext) has the same shape (owner voice 2026-09-30): F8 or the
-- status-bar "Text" button; name tags are not object text and are unaffected.
module Viewer.HudVisibility
  ( hudsHiddenRef
  , toggleHudsHidden
  , objectTextHiddenRef
  , toggleObjectTextHidden
  ) where

import Data.IORef (IORef, newIORef, atomicModifyIORef')
import System.IO.Unsafe (unsafePerformIO)
import Renderer.FFI (rendererSetHovertextVisible)

{-# NOINLINE hudsHiddenRef #-}
hudsHiddenRef :: IORef Bool
hudsHiddenRef = unsafePerformIO (newIORef False)

{-# INLINE toggleHudsHidden #-}
toggleHudsHidden :: IO ()
toggleHudsHidden = atomicModifyIORef' hudsHiddenRef (\b -> (not b, ()))

{-# NOINLINE objectTextHiddenRef #-}
objectTextHiddenRef :: IORef Bool
objectTextHiddenRef = unsafePerformIO (newIORef False)

{-# INLINE toggleObjectTextHidden #-}
toggleObjectTextHidden :: IO ()
toggleObjectTextHidden = do
  hidden <- atomicModifyIORef' objectTextHiddenRef (\b -> (not b, not b))
  rendererSetHovertextVisible (if hidden then 0 else 1)
