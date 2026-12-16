{-# LANGUAGE BangPatterns #-}

-- |
-- = FRTEXFULL (2026-08-19) — the rolling replacement for the frTex periodic full
--
-- Prereg: @_FRTEXFULL_PREREG_2026-08-19.md@.
--
-- == What this replaces
--
-- The in-frustum TEXTURE-UUID set (@frustTexCacheRef@, published through
-- @setTextureCacheInFrustumSet@) is maintained incrementally across rebuilds,
-- with a PERIODIC FULL reconcile every @frustTexFullEvery@ (8) rebuilds that
-- re-scans EVERY in-frustum lid. @_FRUSTFFISPLIT_RESULT_2026-08-18.md@ §3
-- measured that reconcile: it is __eight of the eight worst passes__ in the
-- @frustFfiMs@ tile, __55–106 ms__ in one uninterruptible block on @hs-render@,
-- at a retired-cycle ratio of __1.00__ (walking, not waiting) — paid for a set
-- its own documentation calls /"NEVER a residency\/correctness gate"/
-- (@MeshEviction.hs:479@).
--
-- == Why it is NOT simply deleted
--
-- The obvious move — delete the periodic full and lean on the M1 content-stamp
-- arrival lane ("Viewer.Frame.CollectArrivals"), which runs on every rebuild —
-- __does not hold__, and the prereg records the verification rather than the
-- hope. @scanArrivals@ is complete by construction over the __object-side__
-- inputs only: it folds the C++ store's @(gltfOverrides, renderMaterials,
-- textureIDs)@ to one @Word64@. But @texOf@ (@MeshEviction.hs:688-698@) also
-- reads the __Haskell-side GLTF material cache__ @matId -> baseColorTex@, and
-- when that cache fills in for a still-visible object the object's
-- @renderMaterials@ UUID list is unchanged — so the stamp does not move and the
-- lid is never re-scanned. "Viewer.Frame.CollectArrivals" states the exclusion
-- itself (its header, "the one input the store cannot see"), and closes it with
-- @wokenByMaterial@ \/ @updatePendingMats@ — which the /collect/ lane uses and
-- the /frTex/ lane does not import. In the frTex lane the periodic full is
-- therefore the SOLE reconciler of a late-resolving render material on a
-- persisting lid: exactly the "board stuck coarse" class the MIP fix at
-- @MeshEviction.hs:3810-3816@ exists to prevent.
--
-- == The mechanism
--
-- Same reconcile, same denominator, spread. Instead of ALL lids on 1 rebuild in
-- @N@, re-scan @{ l | l elem cur `intersect` prev, l `mod` N == rebN `mod` N }@
-- on EVERY rebuild. Every persisting lid is still force-reconciled within @N@
-- rebuilds, so __the staleness bound is bit-for-bit the one it replaces__, and
-- the per-rebuild scan volume drops to ~1\/N.
--
-- Sharding on @lid `mod` N@ rather than on list index is load-bearing: an index
-- shard's coverage slips every time the membership list changes length, and the
-- bound stops being a bound. A LID's residue class is a property of the lid.
--
-- The shard is handed to the caller's existing @arrChanged@ set, so it inherits
-- @frustTexDeltaApplyC@'s defensive @changed `intersect` cur `intersect` prev@
-- (@MeshEviction.hs:785@) and its decrement-then-increment discipline
-- (@:790-793@) with no new code on the apply side.
--
-- == Why this is a separate module
--
-- ⚠ @runMeshEvictionPolicy@ is ONE @do@ block spanning ~3,200 lines and it sits
-- on a GHC @-O2@ simplifier cliff: adding statements inline drove GHC past
-- __25 GB__ and never finished, twice
-- (@memory\/feedback_mesheviction_simplifier_cliff_2026-08-18.md@). The rule
-- from that memo is followed exactly — machinery lives here, the host keeps
-- __two changed lines per mirror__, and every export is @NOINLINE@ so the
-- measured function's Core is left alone. This mirrors
-- "Viewer.Frame.FrustSplit", which is the precedent this rung was told to copy.
--
-- ⚠ The three gate flags deliberately re-read their environment variables rather
-- than importing @MeshEviction@'s copies — importing them would be a module
-- cycle. Same trade "Viewer.Frame.FrustSplit" makes for @OPENGIRL_EVICT_PROFILE2@:
-- a few @lookupEnv@ calls at CAF-init.
module Viewer.Frame.FrTexRoll
  ( frTexPeriodicFullOn
  , frTexRollOn
  , frTexRollShard
  , frTexNoteRoll
  , frTexReadRoll
  ) where

import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- ---------------------------------------------------------------------------
-- Gates
-- ---------------------------------------------------------------------------

-- | Raw mode read of @OPENGIRL_FRTEX_PERIODIC_FULL@. This is an opt-OUT, never
-- an opt-in (project rule): unset is the NEW behaviour.
--
-- * unset \/ @0@ — rolling shard, periodic full OFF. __The default arm.__
-- * @1@ — legacy: periodic full ON, shard OFF. Byte-identical to the pre-rung
--   path, and therefore the same-binary A\/B control.
-- * @2@ — oracle: periodic full ON, shard ON. The @frTexDrift@ \/ @s4SetDrift@
--   comparisons are gated on the periodic full, so this is the arm in which they
--   validate __the set the default arm actually publishes__ (the shard is inside
--   the delta the oracle compares). Without this value the oracles would only
--   ever validate a delta nobody runs.
{-# NOINLINE frTexModeRaw #-}
frTexModeRaw :: Int
frTexModeRaw = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRTEX_PERIODIC_FULL"
  pure $! case v of
    Just "1"    -> 1
    Just "true" -> 1
    Just "2"    -> 2
    _           -> 0

-- | BLINDNESS INTERLOCK — the one hazard the shard could create, closed by
-- construction. @prepareReferencedTexOf@ falls back to the boxed reader when
-- @OPENGIRL_S4_FOLDS=0@ or when @OPENGIRL_GENGATE_OLD=1@ and the generation is
-- stale; under the S6 slim marshal that reader returns @[]@ for every world
-- object. Feeding a ~560-lid shard through a blind reader would DECREMENT those
-- lids' real contributions and INCREMENT nothing — dropping live textures out of
-- the published set, which is the fatal direction (under-protection). Both
-- conditions are environment reads, so the interlock is decided at CAF-init,
-- before any lid is touched, and it fails SAFE: shard off, periodic full back on.
{-# NOINLINE frTexReaderBlind #-}
frTexReaderBlind :: Bool
frTexReaderBlind = unsafePerformIO $ do
  s4 <- lookupEnv "OPENGIRL_S4_FOLDS"
  gg <- lookupEnv "OPENGIRL_GENGATE_OLD"
  let s4Off = case s4 of { Just "0" -> True; Just "false" -> True; _ -> False }
      ggOn  = case gg of { Just "1" -> True; Just "true" -> True; _ -> False }
  pure $! s4Off || ggOn

-- | Is the rolling shard active? Default True; off in the legacy arm and off
-- whenever the reader is statically blind.
{-# NOINLINE frTexRollOn #-}
frTexRollOn :: Bool
frTexRollOn = not frTexReaderBlind && frTexModeRaw /= 1

-- | Does the caller's @periodicFull@ still fire? Default False. Restored in the
-- legacy arm, in the oracle arm, and — importantly — whenever the shard is
-- disabled by the blindness interlock, so the lane is never left with NO
-- reconciler at all.
{-# NOINLINE frTexPeriodicFullOn #-}
frTexPeriodicFullOn :: Bool
frTexPeriodicFullOn = frTexReaderBlind || frTexModeRaw >= 1

-- ---------------------------------------------------------------------------
-- The shard
-- ---------------------------------------------------------------------------

-- | The persisting lids to force-rescan on THIS rebuild.
--
-- @frTexRollShard rebN fullEvery curLids prevLids@ — @fullEvery@ is the caller's
-- @frustTexFullEvery@ (the reconcile denominator being replaced), @rebN@ its
-- monotonic rebuild counter.
--
-- ENTERED lids are excluded on purpose: the delta scans them regardless, and
-- @frustTexDeltaApplyC@ treats an entered lid as an increment-only (no matching
-- decrement exists), so listing one as "changed" would be a double count. The
-- intersection with @prevLids@ is what enforces that here; the caller's apply
-- re-checks it anyway (@MeshEviction.hs:785@) — belt and braces, by design, since
-- the fatal direction is silent under-protection.
--
-- @fullEvery <= 1@ degenerates to "every persisting lid, every rebuild", which is
-- what a denominator of 1 means and matches the caller's own reading of
-- @OPENGIRL_FRUST_TEX_FULL_EVERY=1@.
{-# NOINLINE frTexRollShard #-}
frTexRollShard :: Int -> Int -> Set Word32 -> Set Word32 -> Set Word32
frTexRollShard rebN fullEvery curLids prevLids
  | not frTexRollOn = Set.empty
  | Set.null curLids || Set.null prevLids = Set.empty
  | fullEvery <= 1 = persisting
  | otherwise = Set.filter inShard persisting
  where
    !persisting = Set.intersection curLids prevLids
    !phase = rebN `mod` fullEvery
    inShard l = (fromIntegral l :: Int) `mod` fullEvery == phase

-- ---------------------------------------------------------------------------
-- Census (surfaced on the [EVICTPROF2] line as frTexRoll=<lids>/<rebuilds>)
-- ---------------------------------------------------------------------------

-- | Cumulative shard lids offered, and rebuilds on which a non-empty shard was
-- offered. Reported so "the shard engaged" is a measured claim and so the
-- residue-class balance (@lids\/rebuilds@ should sit near
-- @|curLids| \/ fullEvery@) is visible rather than assumed.
{-# NOINLINE frTexRollLidsRef #-}
frTexRollLidsRef :: IORef Int
frTexRollLidsRef = unsafePerformIO (newIORef 0)

{-# NOINLINE frTexRollRebRef #-}
frTexRollRebRef :: IORef Int
frTexRollRebRef = unsafePerformIO (newIORef 0)

-- | Record one rebuild's shard size. Cheap and unconditional at the call site;
-- a zero-sized shard is not counted as a rebuild so the ratio stays readable.
{-# NOINLINE frTexNoteRoll #-}
frTexNoteRoll :: Int -> IO ()
frTexNoteRoll n
  | n <= 0 = pure ()
  | otherwise = do
      modifyIORef' frTexRollLidsRef (+ n)
      modifyIORef' frTexRollRebRef (+ 1)

-- | @(cumulative shard lids, rebuilds with a non-empty shard)@.
{-# NOINLINE frTexReadRoll #-}
frTexReadRoll :: IO (Int, Int)
frTexReadRoll = do
  l <- readIORef frTexRollLidsRef
  r <- readIORef frTexRollRebRef
  pure (l, r)
