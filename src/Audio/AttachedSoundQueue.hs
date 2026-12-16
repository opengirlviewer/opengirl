{-# LANGUAGE BangPatterns #-}
-- | Audio.AttachedSoundQueue — one-shot OBJECT sounds handed from the UDP thread to the frame's sound pass.
--
-- An @AttachedSound@ message without the LOOP flag (@llPlaySound@ on a prim, a HUD or an attachment) is an EVENT:
-- the object plays the sound once, now. It cannot be read back from scene state, because a second play of the same
-- sound on the same object leaves that state unchanged. So 'Viewer.UdpCircuit' pushes each one here, and
-- 'Audio.SoundCache.updateAttachedSounds' drains the queue on the render thread, finds the object's world position
-- and plays it with distance attenuation. Looped sounds stay state-driven (the pass diffs the scene's looped set).
--
-- The queue is inert until 'enableAttachedSoundQueue' (called when the sound cache exists, i.e. never under replay
-- or with OPENGIRL_AUDIO=0), and bounded ('queueCap', oldest dropped), so a frame loop that stops draining cannot
-- grow it without end.
module Audio.AttachedSoundQueue
  ( enableAttachedSoundQueue
  , pushAttachedOneShot
  , drainAttachedOneShots
  ) where

import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import LLCommon.UUID (LLUUID)

-- | (enabled, length, entries newest first). Entry = (object full id, sound id, gain).
{-# NOINLINE queueRef #-}
queueRef :: IORef (Bool, Int, [(LLUUID, LLUUID, Float)])
queueRef = unsafePerformIO (newIORef (False, 0, []))

-- | Far above any real rate (a few one-shots per second) and small enough to be free.
queueCap :: Int
queueCap = 64

-- | Start accepting one-shots (the sound cache exists and drains the queue every frame).
{-# INLINE enableAttachedSoundQueue #-}
enableAttachedSoundQueue :: IO ()
enableAttachedSoundQueue = atomicModifyIORef' queueRef (\(_, n, q) -> ((True, n, q), ()))

-- | UDP thread: queue one object one-shot. No-op until enabled; at the cap the oldest entry is dropped.
{-# INLINE pushAttachedOneShot #-}
pushAttachedOneShot :: LLUUID -> LLUUID -> Float -> IO ()
pushAttachedOneShot obj sid gain = atomicModifyIORef' queueRef $ \st@(on, n, q) ->
  if not on then (st, ())
  else if n >= queueCap then ((on, queueCap, take queueCap ((obj, sid, gain) : q)), ())
  else let !n' = n + 1 in ((on, n', (obj, sid, gain) : q), ())

-- | Render thread: take every queued one-shot, OLDEST first. One IORef read when the queue is empty.
{-# INLINE drainAttachedOneShots #-}
drainAttachedOneShots :: IO [(LLUUID, LLUUID, Float)]
drainAttachedOneShots = do
  (_, n, _) <- readIORef queueRef
  if n == 0 then pure [] else atomicModifyIORef' queueRef (\(on, _, q) -> ((on, 0, []), reverse q))
