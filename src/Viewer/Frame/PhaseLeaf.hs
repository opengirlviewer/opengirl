-- |
-- = PHASELEAF-EMIT (rung 1, 2026-08-23) — the on\/off arm for the three
-- newly-leafed phases
--
-- Menu: @_RENDERTHREAD_RUNG_MENU_2026-08-23.md@ RUNG 1. @requestMs@ (7.286 % of
-- TestVenue static frame mass, 8.246 % orbit), @collectMs@ (4.394 %, and the 84.30 ms
-- static \/ 114.92 ms orbit single-frame excursion that no column in the corpus
-- could name) and @animMs@ (3.344 %) were __15.02 % of TestVenue frame mass at 100 %
-- fire with zero sub-columns__ in a 369-column header. You cannot rank what has
-- no leaf, and the board's whole finding is that the un-leafed remainder is
-- where the next lever has to be.
--
-- == What the menu believed, and what was actually there
--
-- Worth recording, because two thirds of this rung's premise was wrong and the
-- errors pointed in opposite directions:
--
--   * @requestMs@ was described as "already split three ways, print-only". It
--     was not split at all. @OpenGirl.hs@ binds @tReqBaked = tReqTex@ verbatim
--     — the two baked-texture calls collapsed into one and the middle stamp was
--     never removed — so the @reqBaked@ leaf has printed @0.00@ on every frame
--     this project has ever logged, @reqRest@ was one @pokePhase@, and @reqTex@
--     silently carried the entire phase. __A split that names three things and
--     measures one is worse than no split__, because it answers the question
--     without anybody re-asking it. Six real leaves now come from
--     "Viewer.AssetCollect".
--   * @collectMs@ was described as having "no stamps inside at all". It has
--     __eight__, already taken unconditionally every frame. They were reachable
--     only through @[COLLECT-PROF2]@ — @OPENGIRL_COLLECT_PROFILE2=1@,
--     __default-off__, printed on a @mod-30@\/@mod-60@ cadence. A working
--     instrument rotting behind an opt-in flag is precisely what the
--     ship-default-on rule exists to stop, and this one had rotted long enough
--     that the menu could not see it from the CSV header. Emit only; no new
--     stamps were needed.
--   * @animMs@ genuinely had nothing. Four new reads, five leaves.
--
-- == This flag
--
-- __Default ON. @OPENGIRL_PHASELEAF=0@ is the opt-OUT__, per the
-- features-ship-default-on rule, and it exists for exactly one reason beyond
-- that rule: __bar P2 is a same-binary self-cost measurement__ and there is no
-- honest way to run it without an arm that skips the reads. This is the
-- @OPENGIRL_SNAPSPLIT=0@ \/ @dlbSplitOn@ pattern, unchanged.
--
-- In the OFF arm the thirteen 'queryPerformanceCounter' reads are not issued and
-- every leaf column prints @0.0000@ — not a negative difference of unset
-- stamps, which is what a naive zero-the-timestamp arm produces and what makes
-- an off-instrument leg look like a broken one. "Viewer.Frame.PerfTrace"
-- consults 'phaseLeafOn' at emit time for that reason.
--
-- == Self-cost, published rather than asserted
--
-- __13__ QPC reads\/frame — 7 inside the request pass, 2 bracketing it at the
-- call site, 4 in anim — at ~375 ns each on BoxName (banked R82) = ~4.9 µs\/frame
-- = __0.0091 % of a 53.8 ms frame__. That is the arithmetic; bar P2 measures it
-- against the leg's
-- own noise band and reports the band rather than asserting zero, because a
-- self-cost claim from arithmetic is the claim an instrument is least entitled
-- to make about itself.
--
-- == PIN CLASS
--
-- Unchanged. Every read is on @hs-render@ (@PIN_RENDER@). No node moves, no
-- sole-forcer domain is created or narrowed, @pinnedMs@ is untouched and
-- @SE_max@ is unchanged. Nothing here observes a Haskell value the measured
-- code does not already force: all thirteen stamps sit at existing @do@-block
-- statement boundaries and the leaves are edge differences of monotone chains.
--
-- ⚠ __Attribution is at the force site, not the bind site.__ Under laziness a
-- leaf is billed where a thunk is forced. The request pass's four sorted
-- priority lists are bound in the @sig@ leaf and forced downstream in @tex@ and
-- @mesh@; @animatedAvatars@ is bound in anim leaf 3 and forced in leaf 4. These
-- columns answer /what does this region cost/, not /which line allocated it/.
--
-- == Why a module and not a top-level CAF in OpenGirl
--
-- @memory\/feedback_mesheviction_simplifier_cliff_2026-08-18.md@: instrument
-- machinery written inline in a large @do@ block drove GHC past 25 GB on
-- @MeshEviction.hs@ and never finished, twice. This module is also the only
-- cycle-free home the three consumers share — "Viewer.AssetCollect",
-- @app\/OpenGirl.hs@ and "Viewer.Frame.PerfTrace" — since none of them imports
-- the others in a direction that would let the flag live in one of them.
module Viewer.Frame.PhaseLeaf
  ( phaseLeafOn
  , plNow
  ) where

import Data.Int (Int64)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Win32 (queryPerformanceCounter)

-- | Default 'True'. @OPENGIRL_PHASELEAF=0@ turns the instrument off (the P2
-- negative-control arm); any other value, or absence, leaves it on.
{-# NOINLINE phaseLeafOn #-}
phaseLeafOn :: Bool
phaseLeafOn = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_PHASELEAF"
  pure (mv /= Just "0")

-- | A phase-leaf timestamp: the QPC read in the ON arm, @0@ in the OFF arm.
--
-- 'NOINLINE' on purpose, following "Viewer.Frame.SnapSplit": one out-of-line
-- call per probe site is what keeps the measured function's Core unchanged
-- between arms, which is what an instrument owes the thing it measures. An
-- inlined branch would let GHC specialise the two arms differently and the
-- self-cost bar would then be measuring the optimiser, not the reads.
{-# NOINLINE plNow #-}
plNow :: IO Int64
plNow = if phaseLeafOn then queryPerformanceCounter else pure 0
