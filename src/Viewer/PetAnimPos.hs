{-# LANGUAGE BangPatterns #-}
-- | [PET-ANIMPOS] pure core (lane-PET-B, PETS-ANIMPOS-LANDING-PAGE EDD496A7). For an animesh PET
-- owner, a mesh joint-position override on a joint the owner's pose POSITION-keys is set aside
-- (stashed), so the anim's position wins. It goes back when the pose stops keying that joint.
-- The render-thread driver, its stamps and its invalidation are
-- 'Viewer.Skinning.PaletteEngine.petAnimPosApply'. This module is pure (containers + linear
-- only), so animesh-anim-selftest links it without the palette engine.
module Viewer.PetAnimPos
  ( petAnimPosStep
  , petAnimPosAll
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Linear (V3(..))

import LLCommon.UUID (LLUUID)

-- | One owner: (keyed joints, override map, stash) -> (override map', stash'). Keyed overrides
-- move to the stash, and the newer map value wins over an older stashed one. Stashed joints no
-- longer keyed go back, but a value the map holds now (re-added by a later first-seen merge)
-- is newer and stays.
petAnimPosStep :: Set.Set Int -> Map.Map Int (V3 Float) -> Map.Map Int (V3 Float)
               -> (Map.Map Int (V3 Float), Map.Map Int (V3 Float))
petAnimPosStep keyed ov stash =
  let (aside, kept)      = Map.partitionWithKey (\i _ -> Set.member i keyed) ov
      stash1             = Map.union aside stash
      (stillKeyed, back) = Map.partitionWithKey (\i _ -> Set.member i keyed) stash1
  in (Map.union kept back, stillKeyed)
{-# INLINE petAnimPosStep #-}

-- | All owners: 'petAnimPosStep' for each owner in the keyed map (a pet with its keyed set, or
-- a leaver with the empty set). Every other owner's map and stash are returned as they are. An
-- owner's map entry is rewritten only when it changes. Stashes hold non-empty maps only.
petAnimPosAll :: Map.Map LLUUID (Set.Set Int)
              -> Map.Map LLUUID (Map.Map Int (V3 Float))
              -> Map.Map LLUUID (Map.Map Int (V3 Float))
              -> (Map.Map LLUUID (Map.Map Int (V3 Float)), Map.Map LLUUID (Map.Map Int (V3 Float)))
petAnimPosAll keyedBy ovAll stAll = Map.foldlWithKey' one (ovAll, stAll) keyedBy
  where
    one (!ov, !st) owner keyed =
      let m        = Map.findWithDefault Map.empty owner ov
          s        = Map.findWithDefault Map.empty owner st
          (m', s') = petAnimPosStep keyed m s
          !ov'     = if m' == m then ov else Map.insert owner m' ov
          !st'     = if Map.null s' then Map.delete owner st else Map.insert owner s' st
      in (ov', st')
{-# INLINE petAnimPosAll #-}
