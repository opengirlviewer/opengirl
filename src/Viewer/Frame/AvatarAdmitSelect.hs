{-# LANGUAGE BangPatterns #-}

-- | Viewer.Frame.AvatarAdmitSelect — the PURE band decision of the off-frustum avatar admission
-- (Viewer.Frame.AvatarResidency), split out so it can be QuickChecked (app/AdmitSelectSelftest.hs).
--
-- [P1 ADMIT-RESTORE, lane-PUMP 2026-10-20, Envy ruling on A2 memo 881A5423] THE BUG: the bands
-- latch. Below 0.80 admits fill up to N_res; in [0.80,0.92) HOLD keeps 'prev ∩ ranked' and adds
-- none; at >= 0.92 RELEASE empties the set. Once an admit is dropped (by the RELEASE valve, or by the
-- fill branch's N_res cut while the atlas fills), every later HOLD pass keeps an empty intersection.
-- A 4 GB box rests in HOLD after load (VRAM 0.84-0.86 of budget), so the dropped avatars stay
-- unloaded for the session (r3/r4 BoxName TestVenue: 5/13 shipping-atlas legs, 7 avatars, 52 meshes).
--
-- THE FIX: an admitted root is OWED its load until it completes or is no longer delivered. In HOLD,
-- owed roots that were dropped come back, in rank order, up to the N_res ceiling (the same headroom
-- term the fill branch uses, so VRAM is never asked for more than the ceiling). The RELEASE valve
-- and the fill branch are unchanged. Restore off (OPENGIRL_AVLOAD_RESTORE=0) = the old selection,
-- byte for byte.
--
-- Generic in the root type so the selftest needs no UUIDs. No IO, no FFI. PIN: n/a (pure; its only
-- caller, computeAvatarAdmit, is PIN_RENDER).
module Viewer.Frame.AvatarAdmitSelect
  ( AdmitBand(..)
  , admitBand
  , selectAdmits
  , updateOwed
  ) where

import qualified Data.Set as Set

-- | Which branch a pass takes.
data AdmitBand = BandFill | BandHold | BandRelease
  deriving (Eq, Show)

-- | The band for pressure @p@, given the admission band (0.80) and the grace valve (0.92).
admitBand :: Double -> Double -> Double -> AdmitBand
admitBand openBand hiWater p
  | p >= hiWater   = BandRelease
  | p >= openBand  = BandHold
  | otherwise      = BandFill
{-# INLINE admitBand #-}

-- | One pass's selection. @ranked@ = this pass's off-frustum candidates, best first. Returns the
-- selected roots and how many of them were RESTORED (owed, not in @prev@; HOLD only).
--   BandRelease: nothing (the valve).
--   BandFill:    ranks < nRes, plus ranks < nRes+hyst that were admitted last pass (unchanged).
--   BandHold:    every ranked root admitted last pass (unchanged), plus, when @restore@, owed
--                ranked roots not admitted last pass, best first, while the selection is < nRes.
selectAdmits :: Ord r => Bool -> Int -> AdmitBand -> Int -> [r] -> Set.Set r -> Set.Set r -> (Set.Set r, Int)
selectAdmits restore hyst band nRes ranked prev owed = case band of
  BandRelease -> (Set.empty, 0)
  BandFill ->
    ( Set.fromList [ r | (i, r) <- zip [0 :: Int ..] ranked
                       , i < nRes || (i < nRes + hyst && Set.member r prev) ]
    , 0 )
  BandHold ->
    let kept  = [ r | r <- ranked, Set.member r prev ]
        !room = if restore then max 0 (nRes - length kept) else 0
        back  = take room [ r | r <- ranked, not (Set.member r prev), Set.member r owed ]
    in (Set.fromList (kept ++ back), length back)
{-# INLINE selectAdmits #-}

-- | The owed set after a pass: everything owed before plus this pass's selection, restricted to the
-- roots still delivered and not yet complete (@incomplete@). A completed or departed root is never
-- owed again; a new admit later makes it owed afresh.
updateOwed :: Ord r => Set.Set r -> Set.Set r -> Set.Set r -> Set.Set r
updateOwed incomplete owed selected = Set.intersection incomplete (Set.union owed selected)
{-# INLINE updateOwed #-}
