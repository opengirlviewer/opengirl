{-# LANGUAGE OverloadedStrings #-}
-- | The land's music: on, off and stopped. One rule ('musicOrder') says what the audio worker is told, and one function
-- ('applyMusic') tells it: when the land's address arrives, after a click, and about once a second.
--
-- Off means off: the connection to the land's music server ends, and none is opened at a parcel change, after a
-- teleport or at the next start. On plays the music of the parcel the person is in now. The volume is only a volume.
module Viewer.MusicSwitch
  ( MusicOrder(..)
  , musicOrder
  , applyMusic
  , musicEvent
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Monad (unless, when)
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import System.IO.Unsafe (unsafePerformIO)

import Audio.WorkerClient (AudioWorker, workerEndMusic, workerPlayStream, workerSetVolume, workerStopStream)
import Viewer.GUI.PanelState (GUIState(..), savePreferences)
import Viewer.UITypes (UIEvent(..))

-- | What the audio worker is told.
data MusicOrder
  = MusicEnd     -- ^ end the connection to the music server
  | MusicLeave   -- ^ the land has no music (or its address isn't here yet): what plays, plays on
  | MusicPlay    -- ^ play the land's address
  deriving (Eq, Show)

-- | @musicOrder off stopped url@: music is switched off, the address the person pressed Stop on ("" = none), the
-- land's address now. An empty address also comes from the parcel next door at a border, so it never ends music.
{-# INLINE musicOrder #-}
musicOrder :: Bool -> Text -> Text -> MusicOrder
musicOrder off stopped url
  | off            = MusicEnd
  | T.null url     = MusicLeave
  | url == stopped = MusicEnd
  | otherwise      = MusicPlay

-- | Tell the audio worker what the rule says now. @arrived@: the land's address has just come in, so it's sent even
-- when it plays already (the worker then only starts a stream that died).
{-# INLINE applyMusic #-}
applyMusic :: GUIState -> Bool -> AudioWorker -> IO ()
applyMusic gs arrived worker = withMVar musicLock $ \_ -> tellWorker gs arrived worker

-- | The network threads (the land's address arrives) and the render thread (a click, once a second) decide and tell the
-- worker one after the other. Each one writes its change first, so the last to decide has seen every change.
{-# NOINLINE musicLock #-}
musicLock :: MVar ()
musicLock = unsafePerformIO (newMVar ())

-- | 'applyMusic' for a caller that holds 'musicLock'.
tellWorker :: GUIState -> Bool -> AudioWorker -> IO ()
tellWorker gs arrived worker = do
  off     <- readIORef (gsParcelMusicMuted gs)
  stopped <- readIORef (gsMusicStopped gs)
  url     <- readIORef (gsParcelMusicURL gs)
  playing <- readIORef (gsMusicPlaying gs)
  case musicOrder off stopped url of
    MusicEnd   -> workerEndMusic worker >> writeIORef (gsMusicPlaying gs) False
    MusicLeave -> when arrived $ workerStopStream worker >> writeIORef (gsMusicPlaying gs) False
    MusicPlay  -> when (arrived || not playing) $ do
      writeIORef (gsMusicStopped gs) T.empty   -- another address than the stopped one plays: Stop is used up
      workerPlayStream worker (T.unpack url)
      writeIORef (gsMusicPlaying gs) True

-- | The music controls: MUS in the menu bar (7012), the music player's Play / Stop (19100), volume (19101) and Mute
-- (19102), and "Mute Parcel Music" in the settings (19011; the settings panel has flipped the switch already).
{-# INLINE musicEvent #-}
musicEvent :: GUIState -> Maybe AudioWorker -> UIEvent -> IO ()
musicEvent gs mWorker evt = case evt of
  ButtonClicked 7012      -> modifyIORef' (gsParcelMusicMuted gs) not >> switched
  ButtonClicked 19102     -> modifyIORef' (gsParcelMusicMuted gs) not >> switched
  CheckboxToggled 19011 _ -> switched
  ButtonClicked 19100     -> withMVar musicLock $ \_ -> do
    off     <- readIORef (gsParcelMusicMuted gs)
    playing <- readIORef (gsMusicPlaying gs)
    url     <- readIORef (gsParcelMusicURL gs)
    unless off $ do
      writeIORef (gsMusicStopped gs) (if playing then url else T.empty)
      mapM_ (tellWorker gs False) mWorker
  SliderChanged 19101 val -> do
    let vol = max 0.0 (min 1.0 val)
    writeIORef (gsMusicVolume gs) vol
    mapM_ (`workerSetVolume` vol) mWorker
  _ -> pure ()
  where
    -- Saved at once: music that was switched off must not come back because the session ended badly.
    switched = do
      writeIORef (gsMusicStopped gs) T.empty
      savePreferences gs "preferences.txt"
      off <- readIORef (gsParcelMusicMuted gs)
      vol <- readIORef (gsMusicVolume gs)
      mapM_ (\worker -> unless off (workerSetVolume worker vol) >> applyMusic gs False worker) mWorker
