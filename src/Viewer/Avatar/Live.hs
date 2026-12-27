-- | Viewer.Avatar.Live (lane-AVATAR, 2026-12-22): the five places where the avatar window (Viewer.GUI.AvatarEditor)
-- meets the network, the picture and the account. The window knows nothing about sockets, capabilities or bones, and
-- those parts know nothing about the window; whoever owns the thing puts it in here when a login begins.
module Viewer.Avatar.Live
  ( ownShownRef
  , previewHookRef
  , CameraAsk(..)
  , cameraHookRef
  , saveHookRef
  , unsavedFileRef
  ) where

import Data.IORef (IORef, newIORef)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Avatar.SaveShape (SaveEffects, Shown)
import Viewer.VisualParams (AvatarDistortions)

-- | The newest AvatarAppearance of our own avatar that named an outfit version. Written by the receive thread, forced.
{-# NOINLINE ownShownRef #-}
ownShownRef :: IORef (Maybe Shown)
ownShownRef = unsafePerformIO (newIORef Nothing)

-- | Change the shape our own avatar is drawn with. The function gets the one drawn now. hs-render only.
{-# NOINLINE previewHookRef #-}
previewHookRef :: IORef ((AvatarDistortions -> AvatarDistortions) -> IO ())
previewHookRef = unsafePerformIO (newIORef (\_ -> pure ()))

data CameraAsk
  = CamBody   -- ^ Look at the whole avatar from the front.
  | CamFace   -- ^ Look at its face.
  | CamBack   -- ^ Back to where the camera was before the window moved it, if nobody moved it since.
  deriving (Eq, Show)

-- | Move the camera. hs-render only.
{-# NOINLINE cameraHookRef #-}
cameraHookRef :: IORef (CameraAsk -> IO ())
cameraHookRef = unsafePerformIO (newIORef (\_ -> pure ()))

-- | What a save needs, for the login of the moment. Nothing = this build can't save, and the window says so.
{-# NOINLINE saveHookRef #-}
saveHookRef :: IORef (Maybe SaveEffects)
saveHookRef = unsafePerformIO (newIORef Nothing)

-- | The file for the changes of this account that are not saved yet (Viewer.Avatar.UnsavedShape). Nothing = they are
-- not kept anywhere: a replay, a test.
{-# NOINLINE unsavedFileRef #-}
unsavedFileRef :: IORef (Maybe FilePath)
unsavedFileRef = unsafePerformIO (newIORef Nothing)
