{-# LANGUAGE BangPatterns #-}
-- | [S2G-PET] watch-set sync for the engine's per-owner S2G coverage witness
-- (lane-PET-C, PETB-STEP1 sec 3; Envy: report-only, default-ON census line).
--
-- The engine's @[S2G-AUTH]@ oracle is aggregate: its round-robin sampler has no per-avatar
-- identity, so withinBand=100% does not prove a given animesh owner (a pet) was ever solved,
-- fed or sampled. This module pushes the set of owners Haskell expects to animate (the
-- caller passes the owners with playing > 0) to @Renderer_S2gPetWatch@; the engine then
-- prints one @[S2G-PET]@ line per 240-frame window (s2g_prod.cpp @petPrintWindow@).
-- Report-only: nothing here changes a feed, solve or draw. An empty set (no pets) costs the
-- engine one branch per solved avatar and prints nothing.
--
-- Called by Viewer.AnimeshAnim's 30-frame resolve pass (lane-PET-B, H2), render thread only.
-- PIN: PIN_RENDER (render thread; the engine side writes caller-feed state behind the same
-- callerMutationBarrier as Renderer_S2gForceFullNext). Pushes ONLY when the set changes.
--
-- Keys use 'uuidToWord64Pair' (big-endian hi, lo), the convention every avatarHi/avatarLo
-- the engine feed sees is built with, so the engine matches watch entries by plain equality.
--
-- HARD MODULE RULE: {-# INLINE #-} on every exported function (CLAUDE.md extraction rule);
-- the NOINLINE state ref is exempt.
module Viewer.S2gPetWatch
  ( s2gPetWatchSync
  , s2gPetWatchKeys
  , s2gPetWatchMax
  ) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Set as Set
import Data.Word (Word32, Word64)
import Foreign (Ptr, withArray)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID)
import Viewer.Skinning.AnimBlob (uuidToWord64Pair)

-- SAFE import: the engine side runs callerMutationBarrier(), which may wait for the depth-2
-- record side; a safe call releases the capability while it waits. One call per set change.
foreign import ccall safe "renderer_s2g_pet_watch"
  c_rendererS2gPetWatch :: Ptr Word64 -> Word32 -> IO ()

-- | Engine cap (s2g_prod.cpp kPetWatchMax). Extra owners are dropped (sorted order).
{-# INLINE s2gPetWatchMax #-}
s2gPetWatchMax :: Int
s2gPetWatchMax = 16

-- | The last set pushed to the engine (render thread only).
{-# NOINLINE lastWatchRef #-}
lastWatchRef :: IORef [(Word64, Word64)]
lastWatchRef = unsafePerformIO (newIORef [])

-- | Pure core: the canonical engine keys for a set of owners (deduped, ascending, capped).
-- Canonical order means a reordered but identical owner list is "no change" (no FFI call).
{-# INLINE s2gPetWatchKeys #-}
s2gPetWatchKeys :: [LLUUID] -> [(Word64, Word64)]
s2gPetWatchKeys = take s2gPetWatchMax . Set.toAscList . Set.fromList . map uuidToWord64Pair

-- | Push the watched owner set to the engine witness iff it differs from the last push.
{-# INLINE s2gPetWatchSync #-}
s2gPetWatchSync :: [LLUUID] -> IO ()
s2gPetWatchSync owners = do
  let !keys = s2gPetWatchKeys owners
  prev <- readIORef lastWatchRef
  if keys == prev
    then pure ()
    else do
      writeIORef lastWatchRef keys
      withArray (concatMap (\(h, l) -> [h, l]) keys) $ \p ->
        c_rendererS2gPetWatch p (fromIntegral (length keys))
