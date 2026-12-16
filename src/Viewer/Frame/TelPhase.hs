{-# LANGUAGE BangPatterns #-}

-- | [TELPHASE 2026-09-14, rung R5] De-cluster the periodic diagnostic\/oracle
-- cadence.
--
-- == The measurement that motivated this
--
-- Pooled over six independent BoxName TestVenue 60-av replay legs (two bases,
-- 26 k frames, LIVE+STEADY):
--
-- @
--   f \`mod\` 120 == 0   n=218  totalMs 112.45   (+60.90 vs the other frames)
--   f \`mod\` 120 == 1   n=224  totalMs  97.12   (+45.57)
--   f \`mod\` 120 == 60  n=219  totalMs  74.41   (+22.86)
--   everything else    n=25455 totalMs 51.55
-- @
--
-- Three frames in every 120 (2.5 % of frames) carry 78-87 stdout lines from
-- 60-75 distinct telemetry\/oracle subsystems, against 3.9 lines on a normal
-- frame, because every author independently chose @mod 120 == 0@ (or a counter
-- that lands one frame later). Those frames own half to all of the >150 ms
-- frames and 8-19 ms of p99 in BOTH windows.
--
-- == What this module changes, and what it does NOT change
--
-- It changes only WHICH frame a periodic site fires on. Every site keeps its
-- period, so every site fires exactly as often, prints exactly the same lines
-- and computes exactly the same thing. Nothing is gated off, nothing is
-- throttled, no work is removed. The total work per 120 frames is identical;
-- it is spread over the window instead of landing on one frame.
--
-- That is deliberate: the arc is CPU-driven VARIANCE, not the mean
-- (@feedback-cpu-arc-is-variance-not-gpu-deflection-2026-09-07@). Expect the
-- tail to move and the mean to be ~flat.
--
-- == PIN class
--
-- @PIN_RENDER@. Nothing leaves @hs-render@; no thunk domain changes owner; the
-- only thing that moves is an integer comparison's right-hand side. No
-- sole-forcer claim is needed or made (CLAUDE.md PIN TAXONOMY).
--
-- == Default-ON, opt-OUT
--
-- @OPENGIRL_TELPHASE=0@ restores residue 0 for every site, i.e. exactly the
-- pre-rung behaviour, so the OFF arm IS the production path
-- (@feedback-off-arm-must-be-the-production-path-2026-09-08@). The OFF arm pays
-- one already-forced 'Bool' CAF read and the same @mod@ it paid before.
--
-- == Coupling rule (read before adding a call)
--
-- Two sites that MUST fire on the SAME frame (one arms what the other reads)
-- must be given the SAME site id. Two sites that merely happen to share a
-- period must be given DIFFERENT ids. The existing coupled pairs are noted at
-- their call sites.
-- == v2, 2026-09-14: the NESTING rule, learned the hard way
--
-- v1 phased 77 sites and SILENCED SEVEN DIAGNOSTICS. A periodic gate that sits
-- inside a block which itself only runs when @f \`mod\` outerP == 0@ is reachable
-- ONLY on frames the outer gate admits. Residue 0 satisfies every divisor of 120
-- at once, which is both why the pile-up exists and why naive re-phasing is
-- dangerous: @(site*13+7) \`mod\` 120@ satisfies almost none of them, so the inner
-- line stops existing — with no error and no warning.
--
-- Worked example: 'Viewer.Frame.AvatarResidency.computeAvatarAdmit' runs only on
-- @frameCount \`mod\` avComputeEvery == 0@ with @avComputeEvery = 8@. @telDue 120 3@
-- chose residue 46, and @46 \`mod\` 8 == 6@, so @[ADMIT-SPLIT]@ and @[AVRESIDENT]@
-- went from 13 firings to 0.
--
-- 'telDueIn' is the fix: it only ever picks a residue the outer gate admits.
-- **Use it whenever the enclosing block has its own cadence. When you cannot
-- determine the outer period by reading, do NOT phase the site** — leave it on
-- residue 0. An unphased site costs a little of the prize; a silenced one costs a
-- diagnostic nobody notices is gone.
module Viewer.Frame.TelPhase
  ( telDue
  , telDueIn
  , telPhase
  , telPhaseIn
  , telPhaseOn
  ) where

import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | Default ON; @OPENGIRL_TELPHASE=0@ (or @false@) opts out.
{-# NOINLINE telPhaseOn #-}
telPhaseOn :: Bool
telPhaseOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_TELPHASE"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | The residue site @s@ fires on, within period @p@.
--
-- @13@ is coprime with both 60 and 120, so ids @0..p-1@ map to distinct
-- residues; the @+7@ keeps id 0 off residue 0 (where any site this rung did not
-- reach, and the engine-side counters, still live). With the ids actually
-- assigned (< 120) no id lands on residue 0 for @p == 120@ and exactly one does
-- for @p == 60@.
{-# INLINE telPhase #-}
telPhase :: Int -> Int -> Int
telPhase !p !s
  | not telPhaseOn = 0
  | p <= 1         = 0
  | otherwise      = (s * 13 + 7) `mod` p

-- | @telDue period site frame@ — the phased replacement for
-- @frame \`mod\` period == 0@.
--
-- Polymorphic in the frame counter's type because the call sites carry 'Int',
-- 'Int64' and 'Word64' counters; INLINE + 'Integral' lets GHC specialise each
-- one to the same single @mod@ + compare it had before.
{-# INLINE telDue #-}
telDue :: Integral a => Int -> Int -> a -> Bool
telDue !p !s !f
  | p <= 1    = True
  | otherwise = fromIntegral (f `mod` fromIntegral p) == telPhase p s

-- | The residue site @s@ fires on, within period @p@, when the enclosing block
-- itself only runs on frames with @f \`mod\` outerP == 0@.
--
-- A residue @r@ of period @p@ is reachable under that outer gate iff some frame
-- satisfies both congruences, which by CRT holds iff @gcd p outerP@ divides @r@.
-- So the admissible residues are exactly the multiples of @g = gcd p outerP@ —
-- there are @p \`div\` g@ of them — and this picks one of those, never a residue
-- the outer gate can never admit. @outerP <= 1@ degenerates to 'telPhase'.
{-# INLINE telPhaseIn #-}
telPhaseIn :: Int -> Int -> Int -> Int
telPhaseIn !outerP !p !s
  | not telPhaseOn = 0
  | p <= 1         = 0
  | outerP <= 1    = telPhase p s
  | n <= 1         = 0            -- outerP is a multiple of p: residue 0 is the only one
  | otherwise      = ((s * 13 + 7) `mod` n) * g
  where
    !g = gcd p outerP
    !n = p `div` g

-- | @telDueIn outerP period site frame@ — 'telDue' for a site nested inside a
-- block gated on @frame \`mod\` outerP == 0@. Degenerates to 'telDue' at
-- @outerP <= 1@, and to the unphased @== 0@ test when the outer period leaves no
-- room, so it can never silence the site it guards.
{-# INLINE telDueIn #-}
telDueIn :: Integral a => Int -> Int -> Int -> a -> Bool
telDueIn !outerP !p !s !f
  | p <= 1    = True
  | otherwise = fromIntegral (f `mod` fromIntegral p) == telPhaseIn outerP p s
