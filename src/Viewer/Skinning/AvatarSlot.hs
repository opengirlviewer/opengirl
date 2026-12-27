{-# LANGUAGE BangPatterns #-}
-- | S1b marshalling for the engine-side per-avatar appearance slot.
--
-- Flattens an 'AvatarDistortions' (Viewer.VisualParams) and a joint-position
-- override map into the flat arrays the engine (anim_solve.cpp) stores per
-- avatar, keyed by avatar UUID hi/lo. NOTHING consumes the slot yet — it is a
-- transport precondition for S1d/S1e (honest ~0 win per design F3); it is proven
-- only by the boot round-trip oracle + the opt-in runtime shadow oracle.
--
-- DISTORTIONS LAYOUT (954 floats, matching the engine AvatarSlot EXACTLY):
--   adScales  flattened : 159 * (x,y,z) = 477 floats
--   adOffsets flattened : 159 * (x,y,z) = 477 floats
-- The engine treats this block opaquely (it never distinguishes scale vs offset
-- in S1b); the only contract is that echo returns the same 954 floats in the same
-- order, which is what the round-trip oracle asserts.
--
-- OVERRIDES: the joint-position override map (chest-above-head fix,
-- Viewer.Skinning.PaletteEngine.extractFirstSeenOverrides) as a count-prefixed
-- pair: ascending-jointIdx Int32 list + parallel (x,y,z) float list.
--
-- HARD MODULE RULE: {-# INLINE #-} on every exported function (GHC binary-layout
-- sensitivity breaks TP without it — same rule as Viewer.Skinning.AnimBlob).
module Viewer.Skinning.AvatarSlot
  ( avatarSlotFeedEnabled
  , avatarSlotOracleEnabled
  , slotDistFloatCount
  , distortionsToFloats
  , overridesToArrays
  , syntheticSlotDistortions
  , syntheticSlotOverrides
  ) where

import Data.Int (Int32)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import Linear (V3(..))
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.VisualParams (AvatarDistortions(..))
import Viewer.Skeleton (skeletonBoneCount)

-- | S1b per-avatar appearance slot feed. Default-ON opt-out
-- (@OPENGIRL_AVATAR_SLOT_FEED=0@ disables the enqueue in the appearance callback,
-- the render-thread drain, AND the departure free entirely — the boot round-trip
-- oracle is self-contained and always runs regardless). Per FEATURES-SHIP-
-- DEFAULT-ON: a working feature ships on.
avatarSlotFeedEnabled :: Bool
avatarSlotFeedEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_AVATAR_SLOT_FEED"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }
{-# NOINLINE avatarSlotFeedEnabled #-}

-- | Opt-in runtime shadow oracle (@OPENGIRL_AVSLOT_ORACLE=1@, default-OFF): on a
-- 1-in-240-frame cadence, echo up to 4 avatars' engine slots and compare the
-- distortions against the CURRENT Haskell avatarDistortionsRef. A diagnostic
-- harness, so default-off is allowed (it never ships enabled).
avatarSlotOracleEnabled :: Bool
avatarSlotOracleEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_AVSLOT_ORACLE"
  pure $! case v of { Just "1" -> True; Just "true" -> True; _ -> False }
{-# NOINLINE avatarSlotOracleEnabled #-}

-- | Number of distortion floats per slot = 159 bones * 3 * 2 (scales + offsets).
-- Matches the engine's kSlotDistFloats.
slotDistFloatCount :: Int
slotDistFloatCount = skeletonBoneCount * 3 * 2
{-# INLINE slotDistFloatCount #-}

-- | Flatten 'AvatarDistortions' to the 954-float slot block: all scale (x,y,z)
-- in bone order, then all offset (x,y,z) in bone order. Pure — safe on any thread.
-- The two hover numbers move no bone and stay out of the slot (Viewer.Avatar.RootLift uses them).
{-# INLINE distortionsToFloats #-}
distortionsToFloats :: AvatarDistortions -> [Float]
distortionsToFloats (AvatarDistortions scales offsets _ _) =
  flat scales ++ flat offsets
  where flat = concatMap (\(V3 x y z) -> [x, y, z]) . V.toList

-- | Flatten a joint-position override map to a count-prefixed pair: the
-- ascending-jointIdx 'Int32' list and the parallel flattened (x,y,z) 'Float'
-- list. Ascending key order is deterministic (Map.toAscList).
{-# INLINE overridesToArrays #-}
overridesToArrays :: Map.Map Int (V3 Float) -> ([Int32], [Float])
overridesToArrays m =
  let kvs = Map.toAscList m
  in ( map (fromIntegral . fst) kvs
     , concatMap (\(_, V3 x y z) -> [x, y, z]) kvs )

-- | Synthetic distinctive distortions vector for the boot round-trip oracle.
-- Values use a 1/32 step (exactly representable in Float — no rounding surprises
-- in the EXACT-0 compare) and are all distinct, so a mis-indexed store shows up.
{-# INLINE syntheticSlotDistortions #-}
syntheticSlotDistortions :: [Float]
syntheticSlotDistortions =
  [ 0.5 + fromIntegral i * 0.03125 | i <- [0 .. slotDistFloatCount - 1] ]

-- | Synthetic 2-override list for the boot round-trip oracle (joints 5 and 42,
-- exactly-representable positions). Exercises the count-prefixed override path.
{-# INLINE syntheticSlotOverrides #-}
syntheticSlotOverrides :: ([Int32], [Float])
syntheticSlotOverrides =
  ( [5, 42]
  , [ 1.5, 2.25, 3.125    -- joint 5
    , 4.0, 5.5,  6.75 ] ) -- joint 42
