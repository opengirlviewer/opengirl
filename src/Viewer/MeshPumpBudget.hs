-- | [MUDDY F1] (lane-GUI 2026-12-20; plan desk/MUDDYS_FIX_PLAN_2026-12-20.md 955ADAF4, Envy GO + the marker
-- ruling 17:1x). The mesh pump's atlas-pressure budget, PURE, so @test-suite properties@ can QuickCheck it without
-- linking MeshCache (which drags OpenJPEG into the test link).
--
-- Until 0.7.3 the pump published @take (budgetFor p needed) needed@ ('legacyPublish'): full speed below 0.80, 96 and
-- then 24 nearest in the taper bands, and NOTHING at or above 'meshPumpStopWater' (0.93). That pause holds the atlas
-- in its gated band (the turn-black history is in MeshCache beside the call), but it also stops every avatar part
-- behind scenery: Muddy's partial avatars waited at the pause for as long as the atlas stayed full.
--
-- 'splitPublish' keeps today's rule below the stop water, byte for byte (one shared take), and at the stop water
-- publishes the nearest 'avatarCapAtPause' AVATAR parts of @needed@ in caller order (the caller's list is already
-- nearest-first) and no scenery at all. The avatar test is the caller's: MeshCache passes membership in the set of
-- parts of the delivered avatars that are not mesh-complete (AvatarResidency publishes it). The lane-off arm
-- (@OPENGIRL_MESHPUMP_AVATAR_LANE=0@) is 'legacyPublish' at every pressure.
--
-- Every export carries {-# INLINE #-} (CLAUDE.md: extracted modules called from hot code are binary-layout sensitive).
module Viewer.MeshPumpBudget
  ( meshPumpStopWater
  , avatarCapAtPause
  , budgetFor
  , legacyPublish
  , splitPublish
  , owedPartSet
  ) where

import qualified Data.Set as Set

-- | [PUMP-STOP] atlas pressure (max of vertex/index used/cap) at which the pump PAUSES scenery. One definition (moved
-- here from MeshCache, which re-exports it), also read by the eviction headroom guard in "Viewer.Frame.MeshEviction",
-- so its "the pump is paused" test cannot drift from the pump's own (lane-PUMP 2026-10-17).
{-# INLINE meshPumpStopWater #-}
meshPumpStopWater :: Double
meshPumpStopWater = 0.93

-- | Avatar parts published per pump call at the stop water: the same trickle the 0.88-0.93 band already allows, so
-- the atlas sees no more per call at the pause than it does just below it.
{-# INLINE avatarCapAtPause #-}
avatarCapAtPause :: Int
avatarCapAtPause = 24

-- | The 0.7.3 budget (MeshCache.requestMeshesPumpMode's local, unchanged): how many of @needed@ to publish.
{-# INLINE budgetFor #-}
budgetFor :: Double -> [a] -> Int
budgetFor atlasPressure needed
  | atlasPressure < 0.80              = length needed  -- ample headroom: load at full speed
  | atlasPressure < 0.88              = 96             -- below high-water: brisk
  | atlasPressure < meshPumpStopWater = 24             -- near high-water: trickle, let eviction keep pace
  | otherwise                         = 0              -- at the cliff: pause (see MeshCache for the history)

-- | The 0.7.3 publish: one shared nearest-first take. Kept as the reference and as the lane-off arm.
{-# INLINE legacyPublish #-}
legacyPublish :: Double -> [a] -> [a]
legacyPublish atlasPressure needed = take (budgetFor atlasPressure needed) needed

-- | The F1 publish. @laneOn@ = the avatar lane (default on); @isAv@ = "this part belongs to an avatar still loading".
-- Below the stop water, or with the lane off, it IS 'legacyPublish'.
{-# INLINE splitPublish #-}
splitPublish :: Bool -> (a -> Bool) -> Double -> [a] -> [a]
splitPublish laneOn isAv atlasPressure needed
  | laneOn && atlasPressure >= meshPumpStopWater = take avatarCapAtPause (filter isAv needed)
  | otherwise                                    = legacyPublish atlasPressure needed

-- | The avatar lane's marker (Envy 17:1x): the part meshes of every delivered avatar that is not mesh-complete, one
-- @(resolvedParts, nParts, parts)@ row per avatar. Rebuilt whole from the current delivered avatars on every
-- AvatarResidency pass, so an avatar that completes or leaves drops out of it, and it never holds more than the
-- delivered avatars' parts. A part shared with a still-loading avatar stays (it is that avatar's part too).
{-# INLINE owedPartSet #-}
owedPartSet :: Ord a => [(Int, Int, [a])] -> Set.Set a
owedPartSet avs = Set.fromList [ p | (resolved, nParts, parts) <- avs, resolved /= nParts, p <- parts ]
