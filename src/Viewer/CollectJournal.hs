-- | Pure state transitions for CollectShard event journals crossing the
-- SceneDoubleBuffer latest-wins boundaries. Kept free of engine FFI imports so
-- the acknowledgement and epoch rules have a hermetic property-test lane.
module Viewer.CollectJournal
  ( mergeCollectJournal
  , collectJournalForBuild
  ) where

import Data.Word (Word32)
import qualified Data.Set as Set

-- | Merge event journals while preserving @Nothing == full scan@. A
-- latest-wins overwrite may replace state snapshots, but it must not erase
-- unobserved dirty or arrival events. Both arguments are immutable snapshots.
{-# INLINE mergeCollectJournal #-}
mergeCollectJournal
  :: (Maybe (Set.Set Word32), Set.Set Word32)
  -> (Maybe (Set.Set Word32), Set.Set Word32)
  -> (Maybe (Set.Set Word32), Set.Set Word32)
mergeCollectJournal (newDirty, newArrived) (oldDirty, oldArrived) =
  (mergeDirty newDirty oldDirty, Set.union newArrived oldArrived)
 where
  mergeDirty Nothing  _        = Nothing
  mergeDirty _        Nothing  = Nothing
  mergeDirty (Just a) (Just b) = Just (Set.union a b)

-- | Add this work item's events to the last published journal unless the render
-- thread has acknowledged a bundle carrying that journal. Epoch mismatch drops
-- the carry, preventing a mid-build teleport clear from reviving old LIDs.
{-# INLINE collectJournalForBuild #-}
collectJournalForBuild
  :: Int
  -> (Int, Int)
  -> (Int, Int, Maybe (Set.Set Word32), Set.Set Word32)
  -> (Maybe (Set.Set Word32), Set.Set Word32)
  -> (Maybe (Set.Set Word32), Set.Set Word32)
collectJournalForBuild epoch (ackEpoch, ackFrame)
    (carryEpoch, carryFrame, carryDirty, carryArrived) current =
  let carryLive = carryEpoch == epoch
               && not (ackEpoch == epoch && ackFrame >= carryFrame)
      prior = if carryLive
                then (carryDirty, carryArrived)
                else (Just Set.empty, Set.empty)
  in mergeCollectJournal current prior
