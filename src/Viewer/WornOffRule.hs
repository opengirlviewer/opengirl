{-# LANGUAGE BangPatterns #-}
-- | What comes off an avatar stops being drawn (lane-AVATAR, 2026-12-25).
--
-- THE FAULT. The engine keeps the drawn parts of worn things under the WEARER's number (mesh id = the thing's number
-- times 256, plus the face). The one place that takes parts out (the DEPARTED remove in app/OpenGirl.hs) asks for the
-- THING's own number, which is no wearer's, so nothing went. Since the picture is no longer built anew every few
-- frames (08-02), a jacket somebody took off stayed on them until the next teleport, ours and everybody else's.
--
-- THE REPAIR. The scene's own journal names every object that leaves, children of a killed root included. For each one
-- that hung on an avatar, its parts (and only its parts) are taken down under every number above it in the chain: the
-- avatar's, and a worn animesh's in between. It does not matter whether the wearer is in the picture.
--
-- WHEN. Three frames after the thing left the map, not at once: the parts of a frame are built in the frame before, so
-- a thing that is swapped for its real copy (after a teleport) would leave a hole of one frame. The same delay is why
-- once is not enough: a list built before the thing left can still bring it back. So it is taken down in frames 3 to 11
-- and then every 16th up to 'lastFrame'; when there is nothing to take, the engine changes nothing.
--
-- SWAPPED. After a teleport the copies we kept are replaced by the region's own rows: the same thing (its uuid) under a
-- new number. The copy leaves when the row ARRIVES, not when it is drawn, and a wearer may be built anew only every
-- 32nd frame. So a swapped thing is taken down from frame 40 on; until then it is drawn twice, as before.
--
-- NOT KNOWN YET. The map of a frame can be some frames older than the journal. A thing that came and went in between is
-- named before any map has shown it, so its wearer is not known; it is asked again for 'askFrames' frames.
--
-- This module is the rules, pure; "Viewer.WornOff" is the render thread's part. @wornoff-selftest@ plays them against a
-- small model of the engine's list, with the old rule as the red twin.
module Viewer.WornOffRule
  ( WornOff(..)
  , wornKeys
  , wornOffNew
  , wornOffSwapped
  , wornOffStep
  , firstFrame
  , swapFrame
  , lastFrame
  , forced
  , forcedPairs
  ) where

import Data.Word (Word32)

-- | One thing that came off somebody.
data WornOff = WornOff
  { woKeys :: ![Word32]   -- ^ the numbers its parts can stand under: everything above it, the avatar last
  , woLid  :: !Word32     -- ^ its own number
  , woBorn :: !Int        -- ^ frame in which the journal named it
  , woGone :: !Int        -- ^ first frame in which it was not in the map any more; -1 = still there
  , woFirst :: !Int       -- ^ this many frames after that it is taken down for the first time
  } deriving (Eq, Show)

-- | First and last frame of the taking down, counted from the first frame without the thing (last: from 'woBorn').
firstFrame, swapFrame, lastFrame :: Int
firstFrame = 3
swapFrame  = 40
lastFrame  = 256
{-# INLINE firstFrame #-}
{-# INLINE swapFrame #-}
{-# INLINE lastFrame #-}

-- | Everything above a thing, up to and with the avatar that wears it. Empty for what lies on the ground, for an avatar
-- itself (whole avatars have their own sweep) and for a thing whose chain is not known to the end.
-- The look-up answers (parent, is an avatar).
wornKeys :: (Word32 -> Maybe (Word32, Bool)) -> Word32 -> [Word32]
wornKeys look lid = case look lid of
    Just (p, False) -> go (8 :: Int) [] p
    _               -> []
  where
    go n acc p
      | p == 0 || n <= 0 = []
      | otherwise = case look p of
          Nothing         -> []
          Just (_, True)  -> reverse (p : acc)
          Just (q, False) -> go (n - 1) (p : acc) q
{-# INLINE wornKeys #-}

-- | What the journal named (number, frame): those that somebody wore, and those to ask again in the next frame.
wornOffNew :: Int -> (Word32 -> Maybe (Word32, Bool)) -> [(Word32, Int)] -> ([WornOff], [(Word32, Int)])
wornOffNew f look named =
    ( [ WornOff ks l f (-1) firstFrame | (l, _) <- named, let ks = wornKeys look l, not (null ks) ]
    , [ (l, b) | (l, b) <- named, f - b < askFrames, not (known (8 :: Int) l) ] )
  where
    known n l | l == 0 || n <= 0 = True
              | otherwise        = maybe False (\(p, av) -> av || known (n - 1) p) (look l)
{-# INLINE wornOffNew #-}

-- | So many frames a thing is asked for that no map has shown yet.
askFrames :: Int
askFrames = 8
{-# INLINE askFrames #-}

-- | A thing that stands in the map under another number now, or hung on one that does, waits until the new one is drawn.
wornOffSwapped :: (Word32 -> Bool) -> WornOff -> WornOff
wornOffSwapped swapped w
  | any swapped (woLid w : take (length (woKeys w) - 1) (woKeys w)) = w { woFirst = swapFrame }
  | otherwise = w
{-# INLINE wornOffSwapped #-}

-- | One frame: what to take down now, and what to go on watching. A thing that is in the map (not gone yet, or back) is
-- never touched.
wornOffStep :: Int -> (Word32 -> Bool) -> [WornOff] -> ([WornOff], [WornOff])
wornOffStep f here ws = (filter due seen, filter (\w -> f - woBorn w < lastFrame) seen)
  where
    seen  = [ if woGone w < 0 && not (here (woLid w)) then w { woGone = f } else w | w <- ws ]
    due w = woGone w >= 0 && dueAt (woFirst w) (f - woGone w) && not (here (woLid w))
    dueAt b a = a >= b && (a <= b + 8 || a `mod` 16 == 0)
{-# INLINE wornOffStep #-}

-- | A list with every entry worked out: nothing of a frame's map may hang on it.
forced :: [WornOff] -> [WornOff]
forced ws = foldr (\w r -> sum (map (`seq` 0) (woKeys w)) + r) (0 :: Int) ws `seq` ws
{-# INLINE forced #-}

forcedPairs :: [(Word32, Int)] -> [(Word32, Int)]
forcedPairs ps = foldr (\(a, b) r -> a `seq` b `seq` r) (0 :: Int) ps `seq` ps
{-# INLINE forcedPairs #-}
