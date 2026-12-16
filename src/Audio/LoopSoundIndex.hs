{-# LANGUAGE BangPatterns #-}
-- | Audio.LoopSoundIndex — which scene objects carry a LOOPED sound (llLoopSound) right now, so the frame's sound
-- pass looks those up instead of scanning the scene. The scan cost 0.5-1 ms per 4 Hz pass once a region had loaded
-- and grew with the object count (sndF3, BoxName 09-30: max 1052 us); the pass now costs O(index), usually 0-16.
--
-- Written where the other per-object side indexes are written (Viewer.TextureAnimPublication and friends): after a
-- successful scene application in 'Viewer.SceneBuffer' (home region) and 'Viewer.ChildScene' (neighbour regions),
-- plus an 'AttachedSound' that starts or stops a loop without an object update ('Viewer.UdpCircuit'). An insert adds
-- or drops the object, a kill drops it (KillObject; a dying child region's objects leave through the child scene's
-- kill path), and a scene reset -- the TP clear, which a region crossing also runs -- empties it through the shared
-- scene epoch ('Viewer.ParticlePublication.particleEnqueueEpoch').
--
-- PIN_SOLE_FORCER(scene-application SceneObject): the writer reads soLocalID / soFullID / soSoundUUID /
-- soSoundFlags of an object its own thread has just forced for 'sceneInsert'. The index keeps only strict ids (the
-- scene local id and a private 16-byte copy of the full id), never a SceneObject or a thunk, so the render-thread
-- reader forces nothing another thread built. Bounded: 'indexCap' entries, further loops rejected and counted.
module Audio.LoopSoundIndex
  ( LoopSoundIndex(..)
  , publishLoopSoundInsert
  , publishLoopSoundSet
  , publishLoopSoundKill
  , readLoopSoundIndex
  ) where

import Data.Bits ((.&.))
import Data.IORef
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import Data.Word (Word32)
import System.IO.Unsafe (unsafePerformIO)
import LLCommon.UUID (LLUUID(..))
import Viewer.SceneTypes (SceneObject(..))

data LoopSoundIndex = LoopSoundIndex
  { lsiEpoch    :: !Integer
  , lsiSources  :: !(M.Map Word32 LLUUID)  -- ^ scene local id -> full id (private copy)
  , lsiRejected :: !Int                    -- ^ loops refused at the cap
  }

-- | Far above any real scene (a busy club carries a few dozen looping prims).
indexCap :: Int
indexCap = 4096

{-# NOINLINE state #-}
state :: IORef LoopSoundIndex
state = unsafePerformIO (newIORef (LoopSoundIndex 0 M.empty 0))

-- | A newer scene epoch (TP clear) empties the index.
advance :: Integer -> LoopSoundIndex -> LoopSoundIndex
advance epoch s
  | epoch > lsiEpoch s = s { lsiEpoch = epoch, lsiSources = M.empty }
  | otherwise = s

-- | Record whether scene object @lid@ (full id @fid@) loops a sound now. Stale epochs are ignored.
{-# INLINE publishLoopSoundSet #-}
publishLoopSoundSet :: Integer -> Word32 -> LLUUID -> Bool -> IO ()
publishLoopSoundSet epoch !lid fid looped = do
  let !own = LLUUID (BS.copy (uuidBytes fid))   -- never keep a slice of a packet buffer
  atomicModifyIORef' state $ \s0 ->
    if epoch < lsiEpoch s0 then (s0, ()) else
    let s = advance epoch s0
        srcs = lsiSources s
    in if not looped
         then (if M.member lid srcs then s { lsiSources = M.delete lid srcs } else s, ())
         else if M.notMember lid srcs && M.size srcs >= indexCap
           then (s { lsiRejected = lsiRejected s + 1 }, ())
           else (s { lsiSources = M.insert lid own srcs }, ())

-- | After a successful scene insert of @obj@ (same thread, same epoch as the insert).
{-# INLINE publishLoopSoundInsert #-}
publishLoopSoundInsert :: Integer -> SceneObject -> IO ()
publishLoopSoundInsert epoch obj =
  let !looped = case soSoundUUID obj of
        Just _  -> soSoundFlags obj .&. 1 /= 0
        Nothing -> False
  in publishLoopSoundSet epoch (soLocalID obj) (soFullID obj) looped

-- | After a successful scene kill of @lids@.
{-# INLINE publishLoopSoundKill #-}
publishLoopSoundKill :: Integer -> [Word32] -> IO ()
publishLoopSoundKill epoch lids = atomicModifyIORef' state $ \s0 ->
  if epoch < lsiEpoch s0 then (s0, ()) else
  let s = advance epoch s0
      srcs = lsiSources s
  in if any (`M.member` srcs) lids then (s { lsiSources = foldr M.delete srcs lids }, ()) else (s, ())

-- | Render thread (the sound pass): the index at the current scene epoch.
{-# INLINE readLoopSoundIndex #-}
readLoopSoundIndex :: Integer -> IO LoopSoundIndex
readLoopSoundIndex epoch = atomicModifyIORef' state $ \s -> let n = advance epoch s in (n, n)
