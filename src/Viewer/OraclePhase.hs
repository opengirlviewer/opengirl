{-# LANGUAGE BangPatterns #-}
-- |
-- = RENDER-THREAD PHASE ALLOCATION TABLE  (2026-08-06, @OPENGIRL_PHASE_STAGGER@)
--
-- This module is the render thread's answer to the SDB worker's phase allocation
-- (@SceneDoubleBuffer.hs@: 'jointSnapOraclePhase' = 9, 'resolveShadowPhase' = 11,
-- 'marshalOraclePhase' = 23, plus the literal residues 3/5/7/13/17/19). The worker
-- has had that discipline since the cullSort arc, written down as load-bearing:
--
-- > "It runs on phase 23; [RESOLVERELOC-LIVE] prints on phase 3. No timing this
-- >  module publishes contains any of this work."
--
-- and the reason stacking is rejected:
--
-- > "stacking heavy references on one frame manufactures a hitch none of them
-- >  causes alone."
--
-- __The render thread never got it.__ Before this module, EVERY periodic
-- render-thread instrument fired on @frameCount \`mod\` 240 == 0@ — the
-- ~5.5-6 ms [SPINNER-ORACLE] full @Map.elems@ + ancestry walk, the [PGEN-ORACLE]
-- re-walk, the [PALPREP-W] five-fold re-derivation, and ~20 more, all on the same
-- 1-in-240 frame, on top of the mod-120 / mod-60 / mod-30 / mod-8 instruments that
-- also land on residue 0 because 0 is every divisor's residue.
--
-- __What that costs.__ A/B DELTAS ARE SAFE — these instruments are ON in both arms
-- of every A/B, so the bias is symmetric (that is why the 08-06 period-collision
-- sweep flipped no verdict). What is NOT safe is the __absolute tail__: @over150@,
-- @p99@, @deaths\@840@, the 1%/0.1% lows. 1-in-240 = 0.4 % of frames sits exactly
-- inside the p99 window, so a self-inflicted multi-millisecond stack on that frame
-- lands directly on the numbers the project merge-gates on and the owner watches.
-- The empirical anchor for the WORKER half of the same stack is L2-R4's
-- @dirtyWallMs@: ~+4 ms on every oracle frame, on BOTH arms.
--
-- == THE RULE FOR FUTURE INSTRUMENTS
--
-- __Do not write @\`mod\` 240 == 0@. Claim a slot in the table below.__ Residue 0 is
-- reserved for the divisor-of-240 instruments (mod-120 / 60 / 30 / 8) that cannot
-- avoid it, and must stay otherwise empty.
--
-- == THE TWO REGIONS, AND WHY THE SPLIT EXISTS
--
-- @wiFrameCount@ on the SDB worker IS the render @frameCount@ (both read
-- @frameCountRef@; @OpenGirl.hs@ @wiFrameCount = frameCountForResolve@). So the
-- worker's [READYLANE] clean-bundle predicate — @wiFrameCount \`mod\` 240 >= 24@,
-- documented as "every mod-240 oracle sited inside this bracket uses an offset in
-- 0..23 … They are EXCLUDED and COUNTED (@skip=@)" — is keyed on the same numbers
-- this table hands out.
--
-- [@REGION A — residues 0..23 (the reserved oracle window)@]
--   Every instrument that __allocates or walks__. A heavy render-thread oracle can
--   reach a worker-side accumulator indirectly (a multi-MB @Map.elems@ walk can
--   trigger a GC that stops every capability, including the worker mid-lane), so
--   heavies stay inside the population [READYLANE] already excludes. Belt AND
--   braces: containment technically fails (a render-thread oracle is not inside a
--   bracket stamped on the worker), so this is defence in depth, not a fix for a
--   known bias.
--
-- [@REGION B — residues 24..239@]
--   Print-only / counter-only instruments: an @IORef@ read, a @show@, a
--   line-buffered @putStrLn@. Sub-0.05 ms, no meaningful allocation, no GC risk.
--   These are spread widely so they never co-fire with each other either.
--
-- == OCCUPIED RESIDUES THIS TABLE MUST AVOID (audited 2026-08-06)
--
-- * __SDB worker, same counter, other thread:__ 3 ([CULLSORT-SPLIT] + cullSort
--   oracles, [RESOLVERELOC-LIVE]), 5 ([WORKER2-ORACLE]), 7 ([CULLRELOC-NF],
--   [READY-INCR]), 9 ('jointSnapOraclePhase'), 11 ('resolveShadowPhase',
--   [CULLRELOC-IDX]), 13 (L2-R2), 17 ([DBUF-FORCE]), 19 ([ENTSLIM]),
--   23 ('marshalOraclePhase').
-- * __Render-side, pre-allocated before this module (left exactly as found):__
--   1 = @PerfTrace@ 240-frame texture+mesh census (DEFAULT-ON and heavy — it is
--   the one render instrument that already claimed a slot);
--   5 = @SceneResolve@ [NEARBYFP] oracle and @OpenGirl@ INC-4 bind counters;
--   9 = @SlimSpine@ [SLIMSPINE-KEYS] keyset audit ("Offset 9 avoids the
--   mod-60\/120\/240==0 oracle pileup frames" — the first render-side instrument
--   to notice the problem this module fixes);
--   60 \/ 120 \/ 180 = the S4 \/ S3 \/ S5 accessor shadow oracles.
-- * __Sub-period instruments that land on residue 0 by construction:__ mod-120,
--   mod-60, mod-30 telemetry; @MeshEviction@ tier-B at @mod 60 == 26@;
--   @SlimSpine@ size tripwire at @mod 60 == 21@; @MeshEviction@ L3 touch de-stack
--   at @mod 8 == 'touchPhase'@ (= 2), i.e. residues 2 \/ 10 \/ 18 in region A.
--   Region-A slots 2 \/ 10 \/ 18 are therefore RANK-2 and are handed only to
--   default-OFF oracles.
-- * __Coprime by construction, deliberately NOT in this table:__ the L2-R5
--   [L2R5-DETECT-ORACLE] \/ grpDiff oracles run on period __241__, coprime to 240
--   on purpose. Same tool applies to any future CROSS-COUNTER oracle (engine-call
--   \/ resolve-call \/ own-counter keyed): a frame-residue constant cannot de-phase
--   a counter that is not the frame counter — give it period 241 instead.
--
-- == WHAT THIS MODULE DOES NOT TOUCH
--
-- * @OpenGirl.hs@ cull-hysteresis @oracleFrame@ (@cullHystFrameRef \`mod\` 240@) —
--   that residue selects @effK = 0@, a FUNCTIONAL resync, not an instrument.
-- * [NRREFEED-ORACLE] (@nrOc \`mod\` 240@) — cross-counter (delta-miss frames),
--   ~0.01 ms, and its cost lands in @deltaAsmMs@, a per-frame CSV accumulator that
--   is immune to WHEN. Documented, deliberately left alone; 241 is its tool if it
--   ever grows.
-- * Engine-side oracles ([INVBIND-IMMUT], [SKMERGE-ORACLE], the grp-build oracle,
--   the terrain-shadow indirect verify) — they key on the ENGINE's @_frameCount@,
--   a different counter, and stagger among themselves. Same one-constant fix,
--   different module, needs an engine rebuild.
--
-- == THE FLAG
--
-- @OPENGIRL_PHASE_STAGGER=0@ makes every slot below evaluate to __0__, restoring
-- the pre-2026-08-06 all-on-residue-0 behaviour verbatim. Default-ON (opt-out),
-- per the project's ship-default-on rule. The flag exists for exactly one purpose:
-- to make the C arm of the C-F-F-C that validates this change byte-faithful to
-- master.
module Viewer.OraclePhase
  ( phaseStaggerEnabled
  , phaseStaggerBanner
    -- * Region A — residues 0..23, heavy \/ allocating (inside [READYLANE] @skip=@)
  , phSpinnerOracle
  , phPgenOracle
  , phPalPrepW
  , phS2ParentOracle
  , phPalPrepFuseOracle
  , phPalGatherOracle
  , phPalSolve2Oracle
  , phAnimUnitOracleSolve
  , phAvatarSlotOracle
  , phSkinPokeBatchOracle
  , phWarmBatchOracle
  , phPalSkinHoldOracle
    -- * Region B — residues 24..239, print \/ counter only
  , phDbufStats
  , phGcStats
  , phTtGenOracle
  , phSkinPokeBatchTelem
  , phPgenLiveStash
  , phFbBuildWhy
  , phAnimUnitShadow
  , phAnimUnitOraclePrint
  , phReadySigTerms
  , phWarmBatchTelem
  , phPalSolveMtSubst
    -- * Region C — the mod-__30__ layer: REAL WORK, staggered not deleted
  , phHudCacheSlow
  , phAssetBackstop
  , phBakedBackstop
  , phOcclEnqueue
  ) where

import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | @OPENGIRL_PHASE_STAGGER@ — DEFAULT-ON opt-out. @0@ collapses every slot to
-- residue 0 (the pre-2026-08-06 stack).
phaseStaggerEnabled :: Bool
phaseStaggerEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PHASE_STAGGER"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }
{-# NOINLINE phaseStaggerEnabled #-}

-- | One-line startup banner so a leg's stdout says which arm produced it.
phaseStaggerBanner :: String
phaseStaggerBanner
  | phaseStaggerEnabled =
      "[PHASE-STAGGER] v2 ON (default; OPENGIRL_PHASE_STAGGER=0 restores the "
      ++ "all-on-residue-0 stack). 23 render-thread mod-240 SITES / 22 instruments "
      ++ "over 22 residues + 3 mod-30 JOBS. v2: every DEFAULT-ON slot is now "
      ++ "mod-8==5 (37/45/53/69/77/93/101), the measured-cheapest alignment class "
      ++ "(16.69ms vs 38.60ms at mod-8==4); default-OFF oracles keep region A for "
      ++ "[READYLANE] containment. Region C = mod-30 real work: HudCache slow "
      ++ "path -> 27, AssetCollect backstop -> 25, baked-memo backstop -> 17 "
      ++ "(cadence unchanged, phase only)."
  | otherwise =
      "[PHASE-STAGGER] OFF (OPENGIRL_PHASE_STAGGER=0) -- every render-thread "
      ++ "mod-240 instrument, and all three mod-30 jobs, collapsed back onto residue 0. "
      ++ "Control arm only."
{-# INLINE phaseStaggerBanner #-}

-- | The one place the flag is applied. Every slot below is @slot n@.
slot :: Int -> Int
slot !r = if phaseStaggerEnabled then r else 0
{-# INLINE slot #-}

-- ─────────────────────────────────────────────────────────────────────────────
-- REGION A — residues 0..23. Heavy / allocating. Inside [READYLANE]'s @skip=@.
-- Rank-1 slots (nothing else on them): 4, 6, 8, 12, 14, 15, 16, 20, 22.
-- Rank-2 slots (share with the mod-8 == 2 touch de-stack): 2, 10, 18.
-- ─────────────────────────────────────────────────────────────────────────────

-- ─────────────────────────────────────────────────────────────────────────────
-- V2 (2026-08-06 night) — THE DEFAULT-ON HEAVIES LEFT REGION A. WHY:
--
-- v1 placed these three inside region A (0..23) for [READYLANE] @skip=@
-- containment. v1's own §6.4 then showed that was the wrong trade, and the v2
-- re-derivation (@_ps_residue_profile.ps1@ / @_ps_residue_top.ps1@, run against
-- v1's four committed legs) prices it exactly. Median @totalMs@ by @mod 8@ class,
-- residues >= 24 only, F arm, n≈1860 frames per class:
--
-- >   mod 8 == 0   29.76 ms        mod 8 == 4   38.60 ms   <-- the WORST class
-- >   mod 8 == 1   19.15 ms        mod 8 == 5   16.69 ms   <-- the BEST class
-- >   mod 8 == 2   23.53 ms        mod 8 == 6   18.15 ms
-- >   mod 8 == 3   23.68 ms        mod 8 == 7   23.05 ms
--
-- __The residue's background dominates the instrument's own cost.__ [PALPREP-W]
-- costs +7.20 ms of its own; the frame it was sitting on (residue 8, @mod 8 == 0@)
-- carries +13 ms of background before [PALPREP-W] adds anything. [SPINNER-ORACLE]
-- costs +0.71 ms and sat on residue 4 — the single most expensive alignment class
-- in the build. Every default-ON slot below is now @mod 8 == 5@, the measured
-- cheapest class, which is also necessarily ODD (so it can never collide with
-- @runMeshEvictionPolicy@'s @mod 2 == 0@ gate or @standInBreak@'s @mod 4 == 0@).
--
-- __The containment that was given up, priced.__ Region A sits inside
-- [READYLANE]'s @mod 240 < 24@ @skip=@ window. v1 §2 established that containment
-- __already fails__ for every render-thread instrument (the bracket is stamped on
-- the SDB worker; render-thread work is not inside it), so the window was only ever
-- belt-and-braces against the indirect stop-the-world-GC path. Its worth: the three
-- heavies total ~8 ms, on 3 frames in 240, i.e. ~0.1 ms on a [READYLANE] mean taken
-- over clean bundles — and only if a GC actually lands. The frame-time gain is
-- ~7-22 ms per affected frame. The trade is not close, and v1 made it the wrong way
-- because it audited the mod-240 occupants and checked the small moduli too late.
--
-- __Default-OFF oracles keep their region-A slots__ (12/14/15/16/18/20/22/2/10).
-- The rule is deliberate and stated once: a default-OFF oracle's frame cost never
-- ships, so the only thing it can trade is MEASUREMENT purity — and it is enabled
-- precisely when someone is validating correctness. It keeps containment. A
-- default-ON heavy ships its cost on every run and can never be contained anyway,
-- so it takes the cheapest frame. Cost optimises for the shipped arm; containment
-- optimises for the oracle arm.
-- ─────────────────────────────────────────────────────────────────────────────

-- | 37 — [SPINNER-ORACLE] (@OpenGirl.hs@, DEFAULT-ON with @spinnerWorkerEnabled@).
-- Forces @spinnersLive@: a full ~19 k @Map.elems objectsAngVel@ plus a depth-64
-- ancestry walk per survivor. Measured +0.71 ms at this capture's ~35 av (its
-- source comment's "~5.5-6 ms" is an @84 av@ figure — regime-specific, see the v1
-- report §4.2). __Was 4__ — the @mod 8 == 4@ class, 38.60 ms median, the most
-- expensive alignment in the build.
phSpinnerOracle :: Int
phSpinnerOracle = slot 37
{-# INLINE phSpinnerOracle #-}

-- | 53 — [PGEN-ORACLE] struct-gen re-key drift assert (DEFAULT-ON with
-- @parentGenKeyEnabled@). @Map.keys@ over the live render parent cache + 16
-- @findAvatarParent@ re-walks over @objectsRaw@. __Was 6__ (@mod 8 == 6@,
-- 18.15 ms) — the one slot v1 got right by luck, and the one that measured free.
phPgenOracle :: Int
phPgenOracle = slot 53
{-# INLINE phPgenOracle #-}

-- | 69 — [PALPREP-W] worker-widening Inc-1 comparator (DEFAULT-ON with
-- @palPrepWorkerEnabled@). Re-folds FIVE products over the whole @visible@ list,
-- including a @findAvatarParent@ per visible object. At +7.20 ms it is the largest
-- default-ON render-thread instrument in this regime — larger than
-- [SPINNER-ORACLE]. __Was 8__ (@mod 8 == 0@, 29.76 ms median).
phPalPrepW :: Int
phPalPrepW = slot 69
{-# INLINE phPalPrepW #-}

-- | 12 — [S2-PARENT-ORACLE] (@OPENGIRL_S2_PARENT_ORACLE@, default-OFF).
-- 512-lid FFI window + per-lid bit-exact compare.
phS2ParentOracle :: Int
phS2ParentOracle = slot 12
{-# INLINE phS2ParentOracle #-}

-- | 14 — [PALPREP-FUSE-ORACLE] (@OPENGIRL_PALPREP_FUSE_ORACLE@, default-OFF).
-- Re-derives the same five products by the legacy comprehensions.
phPalPrepFuseOracle :: Int
phPalPrepFuseOracle = slot 14
{-# INLINE phPalPrepFuseOracle #-}

-- | 15 — [PALGATHER-ORACLE] ground truth (@OPENGIRL_PALGATHER_ORACLE@,
-- default-OFF). Writes the PaletteManager heap over the pushed range via the
-- legacy bake so the engine can byte-compare its transpose. NOTE: the
-- @forceFullOracle@ companion is @mod 960 == phPalGatherOracle@ — 960 = 4x240, so
-- residue @r@ mod 960 still selects exactly one in four oracle frames, as before.
phPalGatherOracle :: Int
phPalGatherOracle = slot 15
{-# INLINE phPalGatherOracle #-}

-- | 16 — [PALSOLVE2] marshal byte-parity oracle (@OPENGIRL_PALSOLVE2_ORACLE@,
-- default-OFF).
phPalSolve2Oracle :: Int
phPalSolve2Oracle = slot 16
{-# INLINE phPalSolve2Oracle #-}

-- | 20 — [ANIMUNIT-ORACLE] per-avatar re-solve (@OPENGIRL_ANIMUNIT_ORACLE@,
-- default-OFF). Up to four avatars fully re-solved against the legacy Haskell
-- path. Separate slot from its cumulative print ('phAnimUnitOraclePrint'): the
-- counters are monotonic cumulative, so the print reports the same totals from
-- either residue — its own comment already concedes a one-frame lag as immaterial.
phAnimUnitOracleSolve :: Int
phAnimUnitOracleSolve = slot 20
{-# INLINE phAnimUnitOracleSolve #-}

-- | 22 — [AVATAR-SLOT-ORACLE] (@OPENGIRL_AVSLOT_ORACLE@, default-OFF).
phAvatarSlotOracle :: Int
phAvatarSlotOracle = slot 22
{-# INLINE phAvatarSlotOracle #-}

-- | 2 — [SKINPOKE-BATCH] verification pass inside @submitSkinnedXformBatch@
-- (@OPENGIRL_SKINPOKE_BATCH_ORACLE@, default-OFF). RANK-2 slot: shares with the
-- @MeshEviction@ mod-8 touch de-stack. Acceptable because it never ships on.
phSkinPokeBatchOracle :: Int
phSkinPokeBatchOracle = slot 2
{-# INLINE phSkinPokeBatchOracle #-}

-- | 10 — [WARMBATCH] verification pass inside @warmMembersBatch@
-- (@OPENGIRL_KEPT_WARM_BATCH_ORACLE@, default-OFF). RANK-2 slot.
phWarmBatchOracle :: Int
phWarmBatchOracle = slot 10
{-# INLINE phWarmBatchOracle #-}

-- | 18 — [PALSKIN-HOLD] oracle (@OPENGIRL_PALSKIN_ORACLE@, default-OFF).
-- Re-solves every held avatar into a scratch buffer. RANK-2 slot.
phPalSkinHoldOracle :: Int
phPalSkinHoldOracle = slot 18
{-# INLINE phPalSkinHoldOracle #-}

-- ─────────────────────────────────────────────────────────────────────────────
-- REGION B — residues 24..239. Print / counter only, sub-0.05 ms, no walk.
-- Spread by 10 and chosen odd so none is a multiple of 8/30/60/120, none is
-- 21 or 26 mod 60 (SlimSpine tripwire / MeshEviction tier-B), and none is
-- 29 or 59 mod 120 (the engine copyset samples).
-- ─────────────────────────────────────────────────────────────────────────────

-- | 77 — [DBUF-STATS] worker health probe (DEFAULT-ON with @dbufOn@). __Was 25__
-- (@mod 8 == 1@, 19.15 ms). Region B is print-only, so the instrument's OWN cost
-- is ~0.02 ms — but v2's whole finding is that the residue's background dominates,
-- and that is just as true for a cheap print as for a heavy walk. A 0.02 ms print
-- on a 19 ms frame produces a 19 ms frame; on a 16.7 ms frame, a 16.7 ms one.
-- Default-ON instruments take @mod 8 == 5@ slots whatever they cost.
phDbufStats :: Int
phDbufStats = slot 77
{-# INLINE phDbufStats #-}

-- | 93 — [GC-STATS] RTS nonmoving-GC health probe (DEFAULT-ON, ungated).
-- Measured +0.79 ms — the second-largest default-ON instrument after [PALPREP-W],
-- which is why it does not get treated as free. __Was 35__ (@mod 8 == 3@, 23.68 ms).
phGcStats :: Int
phGcStats = slot 93
{-# INLINE phGcStats #-}

-- | 45 — [TTGEN-ORACLE] 240-frame window roll + print (DEFAULT-ON, ungated).
-- The residue is the WINDOW BOUNDARY; window length stays 240, so hitWithTrans /
-- missWithTrans keep counting over a full 240 frames. __UNCHANGED in v2__: 45 is
-- already @mod 8 == 5@, the measured-optimal class. v1 picked it by the region-B
-- "spread by 10, odd" rule and landed on the right slot by construction. Left
-- alone deliberately — v2 moves what the measurement says to move and nothing else.
phTtGenOracle :: Int
phTtGenOracle = slot 45
{-# INLINE phTtGenOracle #-}

-- | 101 — [SKINPOKE-BATCH] window telemetry (DEFAULT-ON with
-- @skinPokeBatchEnabled@). Measured +0.65 ms. @win=240f@ stays 240 frames wide.
-- __Was 55__ (@mod 8 == 7@, 23.05 ms).
phSkinPokeBatchTelem :: Int
phSkinPokeBatchTelem = slot 101
{-# INLINE phSkinPokeBatchTelem #-}

-- | __= 'phPgenOracle' (6), NOT a free slot.__ RIP-OUT #3 [PGEN-ORACLE] live-arm
-- sample stash (DEFAULT-ON with @parentGenKeyEnabled@). @take 16@ of a list the
-- frame already built — cheap enough for region B, but it is __same-frame
-- coupled__: the stash writes @pgenLiveSampleRef@ early in the frame and
-- [PGEN-ORACLE] reads it late in the SAME frame, re-walking those pairs against
-- THIS frame's @objectsRaw@. Split them and the oracle compares a 200-frame-stale
-- parent sample against a moved-on world — manufactured drift, exactly the
-- false-alarm class this project keeps paying for. They move together, always.
phPgenLiveStash :: Int
phPgenLiveStash = phPgenOracle
{-# INLINE phPgenLiveStash #-}

-- | 75 — [FBBUILD-WHY] miss-attribution funnel (@OPENGIRL_CACHE_DIAG@).
phFbBuildWhy :: Int
phFbBuildWhy = slot 75
{-# INLINE phFbBuildWhy #-}

-- | 85 — [ANIMUNIT-SHADOW] cumulative line (@OPENGIRL_ANIMUNIT_SHADOW@).
phAnimUnitShadow :: Int
phAnimUnitShadow = slot 85
{-# INLINE phAnimUnitShadow #-}

-- | 95 — [ANIMUNIT-ORACLE] cumulative line (@OPENGIRL_ANIMUNIT_ORACLE@). Print
-- only; the work it reports fires on 'phAnimUnitOracleSolve'.
phAnimUnitOraclePrint :: Int
phAnimUnitOraclePrint = slot 95
{-# INLINE phAnimUnitOraclePrint #-}

-- | 105 — [READY-SIG-TERMS] per-term flip counters (@OPENGIRL_READY_SIG_TERMS@).
-- Only the PRINT is periodic; the per-term accumulation is every-frame and is
-- untouched by this table.
phReadySigTerms :: Int
phReadySigTerms = slot 105
{-# INLINE phReadySigTerms #-}

-- | 115 — [WARMBATCH] window telemetry (@OPENGIRL_KEPT_WARM_BATCH_ORACLE@).
phWarmBatchTelem :: Int
phWarmBatchTelem = slot 115
{-# INLINE phWarmBatchTelem #-}

-- | 125 — [PALSOLVE-MT-SUBST] flag count-parity line
-- (@OPENGIRL_PALSOLVE_MT_ORACLE@).
phPalSolveMtSubst :: Int
phPalSolveMtSubst = slot 125
{-# INLINE phPalSolveMtSubst #-}

-- ─────────────────────────────────────────────────────────────────────────────
-- REGION C — THE mod-30 LAYER (v2, 2026-08-06 night). NOT INSTRUMENTS.
--
-- Regions A and B stagger DIAGNOSTICS. Region C staggers two pieces of REAL WORK
-- that the viewer needs, and that is a different kind of claim, so it is argued
-- separately. Neither job is deleted, throttled, sharded or made cheaper: each
-- still runs exactly once per 30 render frames, doing exactly the same work.
-- __Only the frame it lands on changes.__
--
-- == WHY THESE TWO, AND NOT THE OTHER TWENTY-SIX
--
-- v1's §4.4 named "the mod-60 layer" as the real tail and left it at that. The
-- v2 re-derivation attributes it to STAGE COLUMNS instead of guessing, pooling
-- v1's four committed legs (F arm, n=275 per class, medians, vs the @mod 8 == 1@
-- odd control at 20.48 ms):
--
-- >   mod-30 (res 30/90/150/210)  totalMs +15.70   sceneMs +14.76  requestMs +4.68
-- >   mod-60 (res 0/60/120/180)   totalMs +49.53   sceneMs +27.27  requestMs +5.73
-- >                                                animMs  +4.49   drawLoopMs +11.13
--
-- and a 26-site inventory of every render-thread mod-60/mod-30 job then matched
-- the two stage columns to their owners. @sceneMs@ is @HudCache@'s slow path (two
-- @Map.elems objectsRaw@ traversals of the whole 12-15 k scene map); @requestMs@
-- is @AssetCollect@'s republish backstop. Every OTHER default-ON mod-60 job in
-- the inventory is either O(1) telemetry or genuinely load-bearing at its current
-- phase. mod-60's @drawLoopMs +11.13@ is NOT a mod-60 effect at all — the
-- @mod 8 == 0@ and @mod 8 == 4@ classes carry +9.97 and +10.68 of drawLoop on
-- their own, so that column is the mod-8 layer showing through, and no mod-60
-- phase change can touch it.
--
-- == WHY STAGGER IS THE RIGHT DISPOSITION FOR BOTH (and delete is not)
--
-- The first question this arc asks of any periodic job is whether its output is
-- consumed — work-not-used gets deleted, not moved. Both of these pass that test:
-- @HudCache@'s slow path writes @hcInjectedRef@ / @hcAbsentRef@ tombstones /
-- @hcPinnedRef@ (which drives texture pinning and eviction-protect) and persists
-- to disk; @AssetCollect@'s backstop is the self-heal that re-offers texture UUIDs
-- the atlas-pressure gate dropped. Deleting either is a correctness regression,
-- so both are STAGGER, not DELETE.
--
-- == THE PHASES, AND WHY THEY ARE 30-SPACED AND ODD
--
-- A mod-30 residue r fires on r, r+30, r+60 … — eight residues in the mod-240
-- space, which cycle through four different @mod 8@ classes (30 mod 8 = 6). So
-- unlike regions A and B, a mod-30 job CANNOT be given a uniformly-cheap
-- alignment; the achievable goal is only to stop it landing on residue 0, where
-- it stacks with the mod-8, mod-60, mod-120 and (pre-v2) mod-240 layers at once.
-- Both phases are odd, which is the one alignment guarantee that does survive all
-- eight members: an odd residue can never satisfy @mod 2 == 0@
-- (@runMeshEvictionPolicy@) nor @mod 4 == 0@ (@standInBreak@).
--
-- The two are 2 apart rather than adjacent so they do not re-stack on each other,
-- and both generated residue sets were checked clear of: the SDB worker's
-- 3\/5\/7\/9\/11\/13\/17\/19\/23, region A and B above, @PerfTrace@'s census at 1,
-- @mod 60 == 21@ (SlimSpine), @== 26@ (MeshEviction tier-B), @== 31@ (the
-- departure prune), and @mod 120 == 29\/59@ (the engine copyset samples).
-- ─────────────────────────────────────────────────────────────────────────────

-- | 27 (mod __30__) — @HudCache@ slow path (@HudCache.hs@, DEFAULT-ON with
-- @OPENGIRL_HUDCACHE@). Fires on 27, 57, 87, 117, 147, 177, 207, 237.
--
-- __The single largest addressable periodic cost on the render thread.__ It runs
-- two @Map.elems objectsRaw@ traversals over the entire scene object map (12-15 k
-- objects at club scale) to build the authoritative HUD-root set from the SCENE
-- rather than the rendered list, then does detach un-injection, the 20 s grace
-- disk scan, persistence and pin republication. Attributed @sceneMs +14.76 ms@ on
-- the mod-30 class.
--
-- It was on residue 0, so all eight of its firings landed on frames that were
-- ALSO carrying the mod-8 layer, and two in eight (0 and 120, 60 and 180) landed
-- on the mod-60 and mod-120 layers as well. Same work, 30-frame cadence unchanged.
--
-- __Correctness witness__ (a staggered job that silently did less work would pass
-- every frame-time bar): the HUD-root injection count and the pinned-texture set
-- are observable — @hcInjectedRef@ drives @hudCachePinnedTextures@. The arms must
-- agree on HUD injection\/absence, and the owner-visible behaviour (HUD attachments
-- render, pinned textures stay sharp) is unchanged.
phHudCacheSlow :: Int
phHudCacheSlow = slot 27
{-# INLINE phHudCacheSlow #-}

-- | 25 (mod __30__) — @AssetCollect@ republish backstop (@AssetCollect.hs@,
-- UNGATED — it is the term that DEFEATS the @OPENGIRL_REQUEST_REPUBLISH_SKIP@
-- memo). Fires on 25, 55, 85, 115, 145, 175, 205, 235.
--
-- It forces @repubFire@, and therefore a full @requestTextures@ republish —
-- rebuilding @needed@ over every visible texture UUID and rewriting
-- @tcNeededQueue@ — even on a frame where the cheap scalar change signal has
-- already proven nothing changed. That is the "detecting-nothing-changed"
-- waste shape (L2-R5 waste shape #6) in its load-bearing form: it is deliberate
-- self-heal for the atlas-pressure-gated tail, so it must keep running. Attributed
-- @requestMs +4.68 ms@ on the mod-30 class.
--
-- Residues 25\/55\/85\/115\/125 were region-B slots in v1; 25 and 55 are VACATED by
-- v2 (moved to 77 and 101), and 85\/115 hold default-OFF instruments only, so this
-- set is clear in the shipped configuration.
--
-- __One clock note, checked because it would have been a silent defect:__
-- @TextureCache@'s @[TexPump]@ and @[TEXTRACE]@ key on @tcFrameCounter@, which
-- increments once per @requestTextures@ CALL — not per render frame. Moving WHICH
-- render frame the backstop fires on does not change HOW OFTEN it fires, so that
-- counter advances at exactly the same rate and those two instruments are unmoved.
--
-- __Correctness witness__: the backstop exists to stop textures from being
-- stranded, so the witness is texture resolution itself — @[TEX-PROGRESS]@
-- resolved\/failed counts at end of leg must match across arms, and the
-- @repubCountRef@ (skipped, fired) pair must show the same fired count (8 per 240
-- frames from the backstop, plus change-driven fires).
phAssetBackstop :: Int
phAssetBackstop = slot 25
{-# INLINE phAssetBackstop #-}

-- | 17 (mod __30__) — generation-gated baked-request memo self-heal
-- (`AssetCollect.hs`, DEFAULT-ON with `OPENGIRL_REQBAKED_MEMO`).  This is a
-- bounded repair for an unmodelled state transition, not the failed-bake retry
-- mechanism: retry has its own exact wall-clock wake.  Residue 17 is distinct
-- from the regular texture republish at 25 and the HUD slow path at 27, is odd
-- (so it cannot collide with the mod-2 eviction or mod-4 stand-in work), and
-- does not overlap the mod-15 occlusion job.  It shares only the SDB worker's
-- 240-frame residue-17 oracle once per 240 frames; that work is on a different
-- thread, and the baked fire stays on `hs-render` (`PIN_RENDER`).
phBakedBackstop :: Int
phBakedBackstop = slot 17
{-# INLINE phBakedBackstop #-}

-- | 13 (mod __15__) — @AvatarOcclusion@ worn-set scan + enqueue orchestration
-- (@AvatarOcclusion.hs:1409@, @frameCount \`mod\` enqueuePeriod == 0@, UNGATED).
-- Fires on 13, 28, 43, 58, 73, 88, 103, 118, 133, 148, 163, 178, 193, 208, 223, 238.
--
-- __THE LARGEST PERIODIC LAYER ON THE RENDER THREAD, AND IT HAD NO NAME.__ It was
-- found by ranking residues rather than by grepping moduli — there is no
-- @\`mod\` 15@ anywhere in the tree, the period is spelled @enqueuePeriod@ — and it
-- is the reason v2's first prediction was wrong. Measured on v1's C arm (where
-- every mod-240 instrument is collapsed to residue 0, so residue 45 etc. carry
-- nothing of this branch's):
--
-- >   residues with (r mod 15 == 0): 15/45/75/105/135/165/195/225
-- >     totalMs 29.65 / 29.80 / 30.43 / 30.21 / 30.11 / 29.96 / 30.45 / 30.93
-- >     sceneMs ~18.3       vs the odd control's totalMs 20.42, sceneMs ~5.1
--
-- __+9.7 ms of totalMs and +13.3 ms of sceneMs, on 6.67 % of frames, on BOTH
-- arms.__ Its own comment concedes the cost — /"the closure\/worn-set scan is the
-- only non-trivial render-thread cost left, so it is throttled"/ — but it was
-- throttled onto residue 0, where 15 divides 30, 60, 120 and 240, so it stacked
-- with __every other periodic layer in the build at once__.
--
-- __This is what actually made the mod-60 population the p95 population.__ The
-- mod-30 and mod-60 classes are strict SUBSETS of @mod 15 == 0@, so both were
-- carrying this scan, and v2's first attribution wrongly credited its @sceneMs@ to
-- @HudCache@ (see the report §1.4 retraction — caught before any v2 leg ran).
--
-- __Cadence unchanged__: still one scan per 15 frames, same budget
-- (@enqueueBudget = 4@), and the results are drained EVERY frame either way, so the
-- drain is untouched. Only the frame the scan lands on moves.
--
-- __The one accepted collision, stated rather than hidden.__ A mod-15 job occupies
-- 16 of the 240 residues, so it cannot avoid every occupant — no residue in 1..14
-- is fully clear. 13 is the joint-best at ONE collision, and that collision is
-- residue 13 = the SDB worker's L2-R2 oracle, which runs on a DIFFERENT THREAD:
-- CPU contention, not the serial addition that two render-thread jobs on one frame
-- produce. Every alternative collides with a render-thread occupant or, worse,
-- with the engine copyset family at @mod 120 ∈ {29,59}@ (r=14) or wholly overlaps
-- region C (r=10 shadows @AssetCollect@, r=12 shadows @HudCache@, because
-- 25 mod 15 = 10 and 27 mod 15 = 12).
--
-- __Correctness witness__: occlusion is visible-by-construction — if the scan
-- silently stopped, avatars would be culled wrongly or never culled. The
-- observable is the @[Occlusion]@ funnel line's cumulative counters (enqueued /
-- drained / rearm / icRecomp), which must match across arms, and the enqueue must
-- still fire 16× per 240 frames.
phOcclEnqueue :: Int
phOcclEnqueue = slot 13
{-# INLINE phOcclEnqueue #-}
