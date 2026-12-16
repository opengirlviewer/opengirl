{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}

-- |
-- = RESOLVESPLIT (2026-08-19) — the interior of @scResolveMs@
--
-- Prereg: @_RESOLVESPLIT_PREREG_2026-08-19.md@.
--
-- == The number this exists to name
--
-- @_JOINTPUBSPLIT_RESULT_2026-08-19.md@ §1 measured the joint-snapshot publish at
-- __0.0772 ms\/frame = 25.5 %__ of the @scResolveMs@ leaf, retracting
-- @_AVIDX_RESULT_2026-08-18.md@ §6.1's claim that the leaf was "almost entirely
-- @publishJointSnapshot@ itself". That left __~0.226 ms\/frame — 3× the whole
-- publish — unattributed__, and it is the thing this module attributes.
--
-- == ⭐ The structural fact that shapes the split
--
-- @scResolveMs@ is leaf 2 of the SCENESPLIT partition
-- (@PerfTrace.hs@ 'Viewer.Frame.PerfTrace.scSplitLeafName', @2 -> "resolve"@), i.e.
-- @spT3 - spT2@ — and those two stamps are __628 lines apart__
-- (@app\/OpenGirl.hs:9223@ → @:9851@).
--
-- __The leaf is not a resolve.__ The name is inherited from a time when the render
-- thread did the transform resolve there. On the shipped arm (DBUF on, a worker
-- bundle present on essentially every frame — @_AVIDX_RESULT@ measured
-- @bundleAge == 0@ on __0 of 11,386 rows__) the actual resolve at
-- @OpenGirl.hs:9780-9828@ is @pure ([], SDB.rbHud rb, 0, Map.empty)@. What the leaf
-- really contains is the joint publish, the scene-cache probe, the @WorkItem@ bind,
-- the worker mailbox take + post, the draw-resolve bind, and a tail of periodic
-- prints.
--
-- __No attribution has ever existed inside it__, which is why 0.226 ms sat there
-- unclaimed through AVIDX and JOINTPUBSPLIT both.
--
-- == The partition
--
-- Eight sub-spans, edge differences of ONE monotone tick chain whose two outer
-- edges are the __pre-existing__ @spT2@\/@spT3@ stamps (so the parent is unchanged
-- and the leaves tile it):
--
-- * 'rsHead'   — @spT2@ → the publish gate: 2 @readIORef@, the mod-31 cache-bust,
--                @jlNeeded@, the JLKILL-gated @snapshotJointLookup@
-- * 'rsPub'    — the publish region. __Strictly contains__ the span the separate
--                @jp@ slab in "Viewer.Skinning.PaletteEngine" reports as @jspTotMs@,
--                and additionally the @should_publish@ FFI + @peek@, the paced-skip
--                branch, the @JointSnapPub@ record and 3 @writeIORef@s.
-- * 'rsProbe'  — @jsRef@ reads, the @spResolveHit@ cache probe, @bumpResolveCache@
-- * 'rsWi'     — @sceneDirtyLive@\/@sceneArrivedLive@, @forceFreshLive@
--                (@Set.unions@ of three), the 26-field @WorkItem@ bind
-- * 'rsLatest' — @resolveWorkerLatest@: take the worker's completed bundle
-- * 'rsBind'   — @bindDrawResolveState@ FFI + the mod-240 @[ENTSLIM-BIND]@ print
-- * 'rsDisp'   — __the dispatch__: the I1 WHNF force over @objectsRaw@ +
--                @resolveWorkerDispatch@
-- * 'rsTail'   — @bundleAge@\/@workerMs@, 3 mod-240 stat prints, the @db*@ lag-1
--                aliases, @scResolveNAvatars@ (dead on this arm), the resolve case,
--                @sceneProfForce@
--
-- and TWO columns that are __not members of the partition and must never be summed
-- into it__ (the @scEv*@ / @dlKept*@ convention):
--
-- * 'rsI1'     — the @evaluate (Map.foldl' …)@ alone, bracketed INSIDE
--                @dispatchWorker@. @rsDispMs - rsI1Ms@ is the mailbox cost.
-- * 'rsObjN'   — @Map.size objectsRaw@ (__O(1)__ for @Data.Map@). The exposure count
--                the dispatch region is paid on; without it 'rsI1' cannot be
--                compared across arms or venues.
--
-- @rsResidMs = scResolveMs - Σ(the eight)@ is emitted LAST and is __SIGNED, never
-- clamped__ — the @scResidMs@ \/ @prRest@ \/ @jspMapMs@ proof-obligation convention.
-- A negative value means the brackets double-count and the reader must SEE that.
--
-- == ⚠ The tiling bar is VACUOUS on its own, and the prereg says so
--
-- The eight are edge differences of one monotone chain, so they tile BY
-- CONSTRUCTION; the residual can only fail on a clock fault or a mis-ordered stamp
-- (the @txcResidMs@ precedent, @_TXSPLIT_PREREG_2026-08-19.md@ §1). The
-- non-vacuous evidence is external and lives in the prereg as T-2\/T-3\/T-4:
--
-- 1. __T-2__ @rsPubMs@ ≥ @jspTotMs@ with ratio in @[0.50, 1.00]@ — a cross-check
--    against a DIFFERENT slab in a DIFFERENT module whose expected value (0.0772)
--    was published a day earlier by another rung.
-- 2. __T-3__ @rsI1Ms@ ≤ @rsDispMs@ — falsifiable, because @dispatchWorker@ has a
--    second DEFERRED call site on @mBundle == Nothing@ frames that lies OUTSIDE the
--    @spT2@→@spT3@ span. A violation means Nothing-frames occurred and is reported,
--    not clamped.
-- 3. __T-4__ @rsI1Ms \/ rsObjN@ ∈ 2–100 ns\/object.
--
-- == Why a separate module
--
-- The resolve span is not palette work, and @PaletteEngine.hs@'s @jpSlab@ has 4 live
-- slots + 3 RETIRED ones and only one free. Naming precedent:
-- "Viewer.Frame.FrustSplit", "Viewer.Frame.SnapSplit".
--
-- Every exported binding carries an @INLINE@ pragma — CLAUDE.md's module-extraction
-- rule (GHC binary-layout sensitivity breaks TP without them).
module Viewer.Frame.ResolveSplit
  ( rsSplitOn
  , rsHead, rsPub, rsProbe, rsWi, rsLatest, rsBind, rsDisp, rsTail
  , rsI1, rsObjN, rsI1HitN
  , rsNow, rsAcc, rsAccFrom, rsSet, rsBump
  , takeResolveSplit
  , rsMemoOn, ptrEq
  ) where

import Data.Int (Int64)
import Control.Monad (when)
import GHC.Exts (reallyUnsafePtrEquality#, isTrue#)
import Foreign.Marshal.Alloc (callocBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff, pokeElemOff)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Win32 (queryPerformanceCounter)

-- | @OPENGIRL_RESOLVESPLIT@ — default-ON, opt-OUT @=0@ (project HARD RULE: a flag
-- may only ever be an opt-out). Under @=0@ every column is 0 and __no QPC syscall is
-- issued__, so the byte-path is the pre-rung code — and @rsResidMs@ then reads
-- exactly @scResolveMs@, which ANNOUNCES the off-instrument leg in the residual
-- column instead of publishing silent zeros (the SCENESPLIT @sceneProfileOn@ guard
-- convention, @OpenGirl.hs:23681@).
{-# NOINLINE rsSplitOn #-}
rsSplitOn :: Bool
rsSplitOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RESOLVESPLIT"
  pure (v /= Just "0")

-- | Slab slots. __APPEND ONLY__ — a corpus query joins on the column position.
-- Slots 0-7 are the partition of @scResolveMs@ and MUST stay contiguous and in
-- emission order; 8-10 are non-members.
rsHead, rsPub, rsProbe, rsWi, rsLatest, rsBind, rsDisp, rsTail :: Int
rsHead   = 0  -- spT2 -> the publish gate
rsPub    = 1  -- should_publish FFI .. the jsRef writes   (⊃ jspTotMs)
rsProbe  = 2  -- jsRef reads, spResolveHit, bumpResolveCache
rsWi     = 3  -- sceneDirty/Arrived reads, forceFreshLive, the WorkItem bind
rsLatest = 4  -- resolveWorkerLatest (take the bundle)
rsBind   = 5  -- bindDrawResolveState + the mod-240 ENTSLIM print
rsDisp   = 6  -- dispatchWorker: I1 force + resolveWorkerDispatch
rsTail   = 7  -- the periodic prints, db* aliases, the resolve case, sceneProfForce

-- | NON-MEMBERS. Never summed into the eight.
rsI1, rsObjN, rsI1HitN :: Int
rsI1     = 8  -- the I1 WHNF force alone, bracketed inside dispatchWorker
rsObjN   = 9  -- Map.size objectsRaw (O(1)); SET per frame, not accumulated
rsI1HitN = 10 -- reserved: pointer-equality memo hits (prereg §3.4 swing)

rsSlots :: Int
rsSlots = 16

{-# NOINLINE rsSlab #-}
rsSlab :: Ptr Int64
rsSlab = unsafePerformIO (callocBytes (rsSlots * 8))

-- | One QPC read, or 0 when the instrument is off (__no syscall__).
{-# INLINE rsNow #-}
rsNow :: IO Int64
rsNow = if rsSplitOn then queryPerformanceCounter else pure 0

-- | Accumulate an explicit @t1 - t0@ span into a slot.
{-# INLINE rsAcc #-}
rsAcc :: Int -> Int64 -> Int64 -> IO ()
rsAcc slot t0 t1 = when rsSplitOn $ do
  v <- peekElemOff rsSlab slot
  pokeElemOff rsSlab slot (v + (t1 - t0))

-- | Accumulate @now - t0@ into a slot (the common bracket-close shape).
{-# INLINE rsAccFrom #-}
rsAccFrom :: Int -> Int64 -> IO ()
rsAccFrom slot t0 = when rsSplitOn $ do
  t1 <- queryPerformanceCounter
  v  <- peekElemOff rsSlab slot
  pokeElemOff rsSlab slot (v + (t1 - t0))

-- | SET a counter slot (for per-frame exposure counts like 'rsObjN', which are a
-- level and not a rate — accumulating them would make the column meaningless).
{-# INLINE rsSet #-}
rsSet :: Int -> Int64 -> IO ()
rsSet slot n = when rsSplitOn (pokeElemOff rsSlab slot n)

-- | Bump a counter slot.
{-# INLINE rsBump #-}
rsBump :: Int -> Int64 -> IO ()
rsBump slot n = when rsSplitOn $ do
  v <- peekElemOff rsSlab slot
  pokeElemOff rsSlab slot (v + n)

-- ----------------------------------------------------------------------------
-- THE I1 MEMO (prereg _RESOLVESPLIT_PREREG_2026-08-19.md section 3.4)
-- ----------------------------------------------------------------------------
--
-- MEASURED FIRST, then built: 'rsDispMs' is ~76-80 % of @scResolveMs@ and 'rsI1Ms'
-- is ~98 % of THAT -- i.e. the 0.226 ms\/frame JOINTPUBSPLIT could not find is the
-- I1 WHNF force walking every record of @objectsRaw@ (~16,500 on this bench) on
-- EVERY frame.
--
-- == Why a pointer-equality memo is SOUND, and why nothing weaker would be
--
-- @objectsRaw@ is a persistent immutable @Data.Map@. WHNF-forcing is __idempotent
-- and monotone__: if the map handed to the dispatch is the SAME HEAP OBJECT the
-- previous dispatch already walked, every record in it is already WHNF and the walk
-- provably finds nothing to do. So the memo:
--
--   * removes NO forcing obligation from any thread,
--   * narrows NO force set,
--   * makes NO 'PIN_SOLE_FORCER' claim,
--
-- and therefore does __not__ engage the @-xn@ two-threads-one-thunk AV class that
-- CLAUDE.md and @SceneDoubleBuffer.hs@'s UNION 2026-08-09 comment forbid. A pointer
-- MISS falls through to the full walk, so a miss is byte-identical to today.
--
-- ⚠ This is deliberately NOT keyed on @curGen@ or on the @spResolveHit@ probe, both
-- of which were available and cheaper. Those are PROXIES for "did the content
-- change"; pointer identity is a DIRECT test of the only thing that makes skipping
-- safe. A proxy that is wrong once is an access violation, and this bench already
-- shows @scHitN@ (the transform-gen probe) reading 0.0000 while @rsObjN@ sits
-- constant for hundreds of frames -- i.e. the two quantities demonstrably disagree,
-- and picking the wrong one would have been invisible until it crashed.
--
-- == The hit rate is the whole empirical question
--
-- The scene marshal has five exit paths and only the cache-hit exit is expected to
-- preserve root identity; a single replaced record gives @Map.insert@ a new root.
-- So 'rsI1HitN' ships WITH the memo: __a green memo that never hits is a dead
-- feature__, and prereg bar 3 kills it below a 5 % hit rate even if the timing bars
-- pass.

-- | @OPENGIRL_RESOLVESPLIT_MEMO@ — default-ON, opt-OUT @=0@ (HARD RULE: opt-out
-- only). Under @=0@ the full walk runs unconditionally, i.e. the pre-rung byte-path.
{-# NOINLINE rsMemoOn #-}
rsMemoOn :: Bool
rsMemoOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RESOLVESPLIT_MEMO"
  pure (v /= Just "0")

-- | Heap-pointer identity. Lives here rather than in @app\/OpenGirl.hs@ so that
-- @MagicHash@ and @GHC.Exts@ stay out of a 23,950-line compile wall.
--
-- @reallyUnsafePtrEquality#@ may return False for values that ARE equal (after a GC
-- moves them, or across a thunk update). That direction is harmless here: a false
-- negative costs one full walk, which is exactly the pre-memo behaviour. It never
-- returns True for distinct objects, which is the direction that would be unsound.
{-# INLINE ptrEq #-}
ptrEq :: a -> a -> Bool
ptrEq x y = isTrue# (reallyUnsafePtrEquality# x y)

-- | Read-and-zero the whole slab, once per frame, from the CSV builder.
--
-- ⚠ Call this __OUTSIDE the trace-handle guard__. The CSV row is written only while
-- a trace is open and @tf < 9000@; a drain placed inside that guard lets the slab
-- accumulate across every untraced frame and dumps the whole backlog into the FIRST
-- traced row — which is inside the analysis window whenever a leg opens its trace
-- late, and would read as a multi-millisecond dispatch that never happened.
-- (JOINTPUBSPLIT's @takeJointPubSplit@ carries the same warning for the same reason.)
--
-- Returns @(head, pub, probe, wi, latest, bind, disp, tail, i1, objN, i1HitN)@.
-- Every value is 0 under @OPENGIRL_RESOLVESPLIT=0@.
takeResolveSplit :: IO (Int64, Int64, Int64, Int64, Int64, Int64
                       ,Int64, Int64, Int64, Int64, Int64)
takeResolveSplit = do
  let takeZ i = do { v <- peekElemOff rsSlab i; pokeElemOff rsSlab i 0; pure v }
  a <- takeZ rsHead
  b <- takeZ rsPub
  c <- takeZ rsProbe
  d <- takeZ rsWi
  e <- takeZ rsLatest
  f <- takeZ rsBind
  g <- takeZ rsDisp
  h <- takeZ rsTail
  i <- takeZ rsI1
  j <- takeZ rsObjN
  k <- takeZ rsI1HitN
  pure (a, b, c, d, e, f, g, h, i, j, k)
{-# INLINE takeResolveSplit #-}
