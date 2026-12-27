-- | Viewer.Frame.SkinPair -- one more draw-cache miss when a lone miss lost its skinned build (TPFIX, 2026-12-23).
--
-- THE DEFECT. The engine builds the skinned body records at the END of miss frame N; only a miss on frame N+1 splices
-- them into the scene (a hit on N+1 moves them aside and N+2 throws them away). So a miss with a hit on both sides adds
-- no avatar. If that miss also cleared the scene (after a teleport: every 5th frame for ~300 frames), every avatar, our
-- own included, is missing until two misses happen to fall next to each other: no upper limit in a still picture.
--
-- THE WINDOW. The rule works only in the first 1,800 frames after a teleport (TeleportHandler's countdown > 0). Measured
-- 2026-12-24 on the 1700, still club: without the window it forced 147 of 1,000 frames at ~23 ms each (+12.9 % mean).
-- Outside the window the viewer is exactly what it was without the rule.
--
-- THE RULE (default ON; OPENGIRL_SKPAIR=0 opts out and is the planted fault). A frame that would be a cache HIT is
-- made a miss (mask bit 'skinPairBit') when the engine's last build holds records AND one of these is true:
--
--   * AFTER: the frame before was a miss that cleared the scene and put nothing back, or a miss with a cause beyond the
--     periodic refresh (0x20 / 0x40) and the post-teleport clear (0x100, which BEFORE serves). Its own build is still
--     waiting, whatever it added: what a miss adds is the build of the miss BEFORE it. A frame forced only by this bit
--     never asks for another one (no chain).
--   * BEFORE: the NEXT frame is a post-teleport forced clear. Its build is then ready when the clear comes, so the
--     avatars do not blink out for one frame in five.
--
-- STILL OPEN: an avatar that comes in or changes after the window (or after a login or a walk into the next region,
-- which open none) can stay missing until two misses fall next to each other. A change that only the periodic miss picks
-- up (nothing cleared, no other cause) waits, as before, for the next pair of misses. An engine frame that leaves early
-- (swapchain out of date) runs no build; the one forced frame is then spent and the change waits too.
--
-- PIN CLASSES: the decision functions are FREE; every IORef here is PIN_RENDER (hs-render is the only reader / writer).
-- PIN_SEQ(bodyBuildWindow) is unchanged: the splice, the add and the arming keep their order; only the frame class moves.
module Viewer.Frame.SkinPair
  ( skinPairBit
  , skinPairAsksNext
  , skinPairClearNext
  , skinPairWindowOpen
  , skinPairForce
  , skinPairEnabled
  , SkinPairStats(..)
  , takeSkinPairAsk
  , putSkinPairAsk
  , bumpSkinPairForced
  , bumpSkinPairEmpty
  , readSkinPairStats
  ) where

import Data.Bits (complement, (.&.), (.|.))
import Data.IORef
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | The rule's own bit in the draw-cache fire mask (0x8000 is taken by the kept-list work).
skinPairBit :: Word32
skinPairBit = 0x10000

-- | Causes that do not ask by themselves: the mod-31 refresh, the resync tick, the post-teleport clear.
quietBits :: Word32
quietBits = 0x20 .|. 0x40 .|. 0x100

-- | At the end of a frame: does it ask for one more miss?  mask (with our bit), scene cleared, records the add went
-- through (engine_build_skinned_draws_add_to_graph counts unchanged records too, so 0 = nothing was spliced).
skinPairAsksNext :: Word32 -> Bool -> Int -> Bool
skinPairAsksNext mask cleared processed =
  own /= 0 && ((cleared && processed == 0) || own .&. complement quietBits /= 0)
  where own = mask .&. complement skinPairBit
{-# INLINE skinPairAsksNext #-}

-- | Is the NEXT frame a post-teleport forced clear?  Mirrors the 0x100 term of the mask one frame ahead: this frame's
-- countdown value and frame number in, the countdown drops by one per frame.
skinPairClearNext :: Int -> Int -> Bool
skinPairClearNext tpCountdown frame = tpCountdown - 1 > 1500 && (frame + 1) `mod` 5 == 0
{-# INLINE skinPairClearNext #-}

-- | Is this frame one of the first 1,800 after a teleport?  This frame's countdown value: 1800 on the first frame, 1 on
-- the 1,800th, 0 from then on. A second teleport sets it back to 1800.
skinPairWindowOpen :: Int -> Bool
skinPairWindowOpen tpCountdown = tpCountdown > 0
{-# INLINE skinPairWindowOpen #-}

-- | Force this frame?  enabled, this frame's countdown value, own mask (without our bit), asked by the last frame, clear
-- on the next frame, the engine's last build holds records.
skinPairForce :: Bool -> Int -> Word32 -> Bool -> Bool -> Bool -> Bool
skinPairForce enabled tpCountdown own asked clearNext holds =
  enabled && skinPairWindowOpen tpCountdown && own == 0 && (asked || clearNext) && holds
{-# INLINE skinPairForce #-}

{-# NOINLINE skinPairEnabled #-}
skinPairEnabled :: Bool
skinPairEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SKPAIR"
  pure $! v /= Just "0"

-- | Cumulative: frames forced after a lost build, frames forced before a clear, frames not forced because the last
-- build was empty.
data SkinPairStats = SkinPairStats { spsAfter :: !Int, spsBefore :: !Int, spsEmpty :: !Int }

{-# NOINLINE askRef #-}
askRef :: IORef Bool
askRef = unsafePerformIO (newIORef False)

{-# NOINLINE statsRef #-}
statsRef :: IORef SkinPairStats
statsRef = unsafePerformIO (newIORef (SkinPairStats 0 0 0))

-- | Read and clear the last frame's ask (cleared so that a frame that never reaches the add cannot leave it standing).
takeSkinPairAsk :: IO Bool
takeSkinPairAsk = do
  a <- readIORef askRef
  writeIORef askRef False
  pure a
{-# INLINE takeSkinPairAsk #-}

putSkinPairAsk :: Bool -> IO ()
putSkinPairAsk a = writeIORef askRef $! a
{-# INLINE putSkinPairAsk #-}

-- | True = asked by the last frame, False = only the clear on the next frame.
bumpSkinPairForced :: Bool -> IO ()
bumpSkinPairForced asked = modifyIORef' statsRef $ \s ->
  if asked then s { spsAfter = spsAfter s + 1 } else s { spsBefore = spsBefore s + 1 }
{-# INLINE bumpSkinPairForced #-}

bumpSkinPairEmpty :: IO ()
bumpSkinPairEmpty = modifyIORef' statsRef $ \s -> s { spsEmpty = spsEmpty s + 1 }
{-# INLINE bumpSkinPairEmpty #-}

readSkinPairStats :: IO SkinPairStats
readSkinPairStats = readIORef statsRef
{-# INLINE readSkinPairStats #-}
