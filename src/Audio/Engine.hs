{-# LANGUAGE ForeignFunctionInterface #-}
-- | Audio.Engine — miniaudio FFI bindings with teleport-safe lifecycle.
--
-- Wraps the miniaudio high-level engine API via cbits/audio_bridge.c.
-- All structs are opaque pointers (allocated/freed on the C side).
--
-- Teleport lifecycle:
--   1. 'shutdownAudioEngineSafe' — sets atomic shutdown flag, stops engine
--   2. (TP happens — all callbacks are no-ops due to shutdown flag)
--   3. 'reinitAudioEngine' — reinitializes the same engine pointer
module Audio.Engine
  ( -- * Engine
    AudioEngine
  , initAudioEngine
  , shutdownAudioEngine
  , shutdownAudioEngineSafe
  , reinitAudioEngine
  , isAudioShutdown
  , withAudioEngine
  , setMasterVolume
  , audioHasVorbis
    -- * Fire-and-forget
  , playSound
    -- * Sound objects (persistent, positionable)
  , Sound
  , loadSound
  , freeSound
  , soundSeconds
  , startSound
  , stopSound
  , setSoundPosition
  , setSoundVolume
  , setSoundLooping
    -- * Listener
  , setListenerPosition
  , setListenerDirection
  , setListenerWorldUp
  ) where

import Foreign.Ptr       (Ptr, nullPtr)
import Foreign.C.Types   (CFloat(..), CInt(..))
import Foreign.C.String  (CString, withCString)
import Control.Exception (bracket)

-- | Opaque pointer to a miniaudio engine.
data MAEngine
type AudioEngine = Ptr MAEngine

-- | Opaque pointer to a miniaudio sound.
data MASound
type Sound = Ptr MASound

-- ── C imports ────────────────────────────────────────────────────────

foreign import ccall "ma_engine_alloc"
  c_engine_alloc :: IO AudioEngine

foreign import ccall "ma_engine_init_default"
  c_engine_init :: AudioEngine -> IO CInt

foreign import ccall "ma_engine_free"
  c_engine_free :: AudioEngine -> IO ()

foreign import ccall "ma_engine_shutdown_safe"
  c_engine_shutdown_safe :: AudioEngine -> IO ()

foreign import ccall "ma_engine_reinit"
  c_engine_reinit :: AudioEngine -> IO CInt

foreign import ccall "ma_engine_is_shutdown"
  c_engine_is_shutdown :: IO CInt

foreign import ccall "ma_engine_play_sound_simple"
  c_play_sound :: AudioEngine -> CString -> IO CInt

foreign import ccall "ma_engine_set_vol"
  c_engine_set_vol :: AudioEngine -> CFloat -> IO CInt

-- cbits/miniaudio.c: 1 when stb_vorbis is compiled in (every SL sound asset is Ogg Vorbis).
foreign import ccall unsafe "ma_bridge_has_vorbis"
  c_has_vorbis :: IO CInt

-- Sound lifecycle
foreign import ccall "ma_sound_alloc"
  c_sound_alloc :: IO Sound

foreign import ccall "ma_sound_init_file"
  c_sound_init_file :: AudioEngine -> CString -> CInt -> Sound -> IO CInt

foreign import ccall "ma_sound_free"
  c_sound_free :: Sound -> IO ()

foreign import ccall "ma_sound_seconds_bridge"
  c_sound_seconds :: Sound -> IO CFloat

foreign import ccall "ma_sound_start_bridge"
  c_sound_start :: Sound -> IO CInt

foreign import ccall "ma_sound_stop_bridge"
  c_sound_stop :: Sound -> IO CInt

foreign import ccall "ma_sound_set_pos"
  c_sound_set_pos :: Sound -> CFloat -> CFloat -> CFloat -> IO ()

foreign import ccall "ma_sound_set_vol"
  c_sound_set_vol :: Sound -> CFloat -> IO ()

foreign import ccall "ma_sound_set_looping_bridge"
  c_sound_set_looping :: Sound -> CInt -> IO ()

-- Listener
foreign import ccall "ma_engine_listener_set_pos"
  c_listener_set_pos :: AudioEngine -> CFloat -> CFloat -> CFloat -> IO ()

foreign import ccall "ma_engine_listener_set_dir"
  c_listener_set_dir :: AudioEngine -> CFloat -> CFloat -> CFloat -> IO ()

foreign import ccall "ma_engine_listener_set_up"
  c_listener_set_up :: AudioEngine -> CFloat -> CFloat -> CFloat -> IO ()

-- ── Haskell API ──────────────────────────────────────────────────────

-- | Initialize the audio engine. Returns Nothing on failure.
{-# INLINE initAudioEngine #-}
initAudioEngine :: IO (Maybe AudioEngine)
initAudioEngine = do
  engine <- c_engine_alloc
  if engine == nullPtr
    then return Nothing
    else do
      r <- c_engine_init engine
      if r /= 0
        then c_engine_free engine >> return Nothing
        else return (Just engine)

-- | Shut down and free the audio engine (final cleanup).
{-# INLINE shutdownAudioEngine #-}
shutdownAudioEngine :: AudioEngine -> IO ()
shutdownAudioEngine = c_engine_free

-- | Cooperative shutdown for teleport: sets atomic flag, uninits engine,
-- but does NOT free the pointer. The engine can be reinitialized with
-- 'reinitAudioEngine' after the TP completes.
{-# INLINE shutdownAudioEngineSafe #-}
shutdownAudioEngineSafe :: AudioEngine -> IO ()
shutdownAudioEngineSafe = c_engine_shutdown_safe

-- | Reinitialize a previously shut-down engine (same pointer).
-- Returns True on success.
{-# INLINE reinitAudioEngine #-}
reinitAudioEngine :: AudioEngine -> IO Bool
reinitAudioEngine engine = do
  r <- c_engine_reinit engine
  return (r == 0)

-- | Check whether the audio engine is in shutdown state.
-- During shutdown, all audio operations are no-ops.
{-# INLINE isAudioShutdown #-}
isAudioShutdown :: IO Bool
isAudioShutdown = do
  r <- c_engine_is_shutdown
  return (r /= 0)

-- | Bracket pattern for engine lifecycle.
{-# INLINE withAudioEngine #-}
withAudioEngine :: (AudioEngine -> IO a) -> IO (Maybe a)
withAudioEngine action = do
  mEngine <- initAudioEngine
  case mEngine of
    Nothing -> return Nothing
    Just engine -> do
      r <- bracket (return engine) shutdownAudioEngine action
      return (Just r)

-- | Set master volume (0.0 = silent, 1.0 = full).
{-# INLINE setMasterVolume #-}
setMasterVolume :: AudioEngine -> Float -> IO ()
setMasterVolume engine vol = do
  _ <- c_engine_set_vol engine (CFloat vol)
  return ()

-- | True when this build decodes Ogg Vorbis (stb_vorbis compiled into miniaudio). Without it no SL sound
-- asset can load: every one of them is Ogg Vorbis.
{-# INLINE audioHasVorbis #-}
audioHasVorbis :: IO Bool
audioHasVorbis = (/= 0) <$> c_has_vorbis

-- | Fire-and-forget: play a sound file (WAV, OGG, MP3, FLAC).
-- miniaudio handles decoding. Sound is freed automatically when done.
{-# INLINE playSound #-}
playSound :: AudioEngine -> FilePath -> IO Bool
playSound engine path =
  withCString path $ \cpath -> do
    r <- c_play_sound engine cpath
    return (r == 0)

-- | Load a sound from file for persistent control (position, volume, loop).
-- Returns Nothing on failure.
{-# INLINE loadSound #-}
loadSound :: AudioEngine -> FilePath -> IO (Maybe Sound)
loadSound engine path =
  withCString path $ \cpath -> do
    snd <- c_sound_alloc
    if snd == nullPtr
      then return Nothing
      else do
        r <- c_sound_init_file engine cpath 0 snd
        if r /= 0
          then c_sound_free snd >> return Nothing
          else return (Just snd)

-- | Free a loaded sound.
{-# INLINE freeSound #-}
freeSound :: Sound -> IO ()
freeSound = c_sound_free

-- | Length of a loaded sound in seconds, 0 when the decoder can't tell.
{-# INLINE soundSeconds #-}
soundSeconds :: Sound -> IO Float
soundSeconds snd = do
  CFloat s <- c_sound_seconds snd
  return s

-- | Start playback of a loaded sound.
{-# INLINE startSound #-}
startSound :: Sound -> IO Bool
startSound snd = do
  r <- c_sound_start snd
  return (r == 0)

-- | Stop playback.
{-# INLINE stopSound #-}
stopSound :: Sound -> IO Bool
stopSound snd = do
  r <- c_sound_stop snd
  return (r == 0)

-- | Set 3D position of a sound (engine coordinates).
{-# INLINE setSoundPosition #-}
setSoundPosition :: Sound -> Float -> Float -> Float -> IO ()
setSoundPosition snd x y z =
  c_sound_set_pos snd (CFloat x) (CFloat y) (CFloat z)

-- | Set volume of a sound (0.0 = silent, 1.0 = full).
{-# INLINE setSoundVolume #-}
setSoundVolume :: Sound -> Float -> IO ()
setSoundVolume snd vol = c_sound_set_vol snd (CFloat vol)

-- | Set whether a sound loops.
{-# INLINE setSoundLooping #-}
setSoundLooping :: Sound -> Bool -> IO ()
setSoundLooping snd loop =
  c_sound_set_looping snd (if loop then 1 else 0)

-- | Set listener position (engine coordinates).
{-# INLINE setListenerPosition #-}
setListenerPosition :: AudioEngine -> Float -> Float -> Float -> IO ()
setListenerPosition engine x y z =
  c_listener_set_pos engine (CFloat x) (CFloat y) (CFloat z)

-- | Set listener forward direction (engine coordinates).
{-# INLINE setListenerDirection #-}
setListenerDirection :: AudioEngine -> Float -> Float -> Float -> IO ()
setListenerDirection engine x y z =
  c_listener_set_dir engine (CFloat x) (CFloat y) (CFloat z)

-- | Set listener world-up vector (engine coordinates).
{-# INLINE setListenerWorldUp #-}
setListenerWorldUp :: AudioEngine -> Float -> Float -> Float -> IO ()
setListenerWorldUp engine x y z =
  c_listener_set_up engine (CFloat x) (CFloat y) (CFloat z)
