-- | The draw commands of all worn HUDs together: one C array that grows.
--
-- It used to have room for 512, and every face past that was left out without a word: a person with many or big HUDs
-- missed the last buttons for as long as they wore them (2026-12-22). The engine copies what a submit names
-- (VulkanEngine::submitHudDraws), so the array may move between two submits. Render thread only.
module Viewer.Frame.HudDraws
  ( HudDraws
  , newHudDraws
  , freeHudDraws
  , hudDrawsPtr
  , hudDrawsRoom
  , putHudDraw
  ) where

import Control.Monad (when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Foreign.Marshal.Alloc (free, mallocBytes, reallocBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeElemOff, sizeOf)
import Renderer.Types (DrawCommand, defaultDrawCommand)

data HudDraws = HudDraws
  { hdPtr  :: !(IORef (Ptr DrawCommand))
  , hdRoom :: !(IORef Int)
  }

bytesFor :: Int -> Int
bytesFor n = n * sizeOf defaultDrawCommand

newHudDraws :: Int -> IO HudDraws
newHudDraws room = HudDraws <$> (mallocBytes (bytesFor room) >>= newIORef) <*> newIORef room
{-# INLINE newHudDraws #-}

freeHudDraws :: HudDraws -> IO ()
freeHudDraws d = readIORef (hdPtr d) >>= free
{-# INLINE freeHudDraws #-}

-- | Where the commands are. Ask again after a 'putHudDraw': it may have moved them.
hudDrawsPtr :: HudDraws -> IO (Ptr DrawCommand)
hudDrawsPtr = readIORef . hdPtr
{-# INLINE hudDrawsPtr #-}

-- | How many commands fit before it grows again.
hudDrawsRoom :: HudDraws -> IO Int
hudDrawsRoom = readIORef . hdRoom
{-# INLINE hudDrawsRoom #-}

-- | Writes command number @i@ (0, 1, 2 ..). When there is no room, the array first becomes twice as big; what is in it
-- stays. The line is the only place that tells how many faces real HUDs have.
putHudDraw :: HudDraws -> Int -> DrawCommand -> IO ()
putHudDraw d i cmd = do
  room <- readIORef (hdRoom d)
  when (i >= room) $ do
    let room' = max (i + 1) (2 * room)
    p <- readIORef (hdPtr d) >>= \old -> reallocBytes old (bytesFor room')
    writeIORef (hdPtr d) p
    writeIORef (hdRoom d) room'
    putStrLn ("[HUD] more than " ++ show room ++ " draws, room for " ++ show room' ++ " now")
  p <- readIORef (hdPtr d)
  pokeElemOff p i cmd
{-# INLINE putHudDraw #-}
