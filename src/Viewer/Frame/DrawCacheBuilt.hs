-- | Viewer.Frame.DrawCacheBuilt -- whether the draw cache holds a real build (lane D, 2026-10-01).
--
-- The draw-cache gates used to infer "built" from the cached draw COUNTS: @(cachedDrawDC + cachedDrawSDC) <= 0@ forced a
-- miss (dcFireMask 0x010) and @> 0@ admitted the retained lanes. Once NOEYES (6b7dbb6c) removed the last legacy skinned
-- draws (the system eye / eyelash draws), a VALID build has 0 + 0 draws, so every frame missed: +9 ms/frame on the
-- BoxName Block R replays (feedBuildMs 8.0 vs 2.5, pgdTexMs 10.4 vs 4.0; dcFireMask 0x010 on 100 % of frames).
--
-- The flag says what the counts were standing in for: set where 'Viewer.Frame.DrawLoopBody' writes the counts after a
-- FULL build, cleared wherever the counts are zeroed as an invalidation (the TP draw-cache reset in OpenGirl.hs and
-- 'Viewer.TeleportHandler'). PIN_RENDER: every writer and reader runs on hs-render.
module Viewer.Frame.DrawCacheBuilt
  ( markDrawCacheBuilt
  , invalidateDrawCacheBuilt
  , isDrawCacheBuilt
  ) where

import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE builtRef #-}
builtRef :: IORef Bool
builtRef = unsafePerformIO (newIORef False)

-- | After a full build wrote the cached counts (even 0 + 0).
{-# INLINE markDrawCacheBuilt #-}
markDrawCacheBuilt :: IO ()
markDrawCacheBuilt = writeIORef builtRef True

-- | The draw cache was invalidated (its counts zeroed): the next frame must miss and rebuild.
{-# INLINE invalidateDrawCacheBuilt #-}
invalidateDrawCacheBuilt :: IO ()
invalidateDrawCacheBuilt = writeIORef builtRef False

{-# INLINE isDrawCacheBuilt #-}
isDrawCacheBuilt :: IO Bool
isDrawCacheBuilt = readIORef builtRef
