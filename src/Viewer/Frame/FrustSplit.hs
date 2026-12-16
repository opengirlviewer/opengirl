{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- |
-- = FRUSTFFISPLIT (2026-08-18) — the interior of @frustFfiMs@
--
-- Prereg: @_FRUSTFFISPLIT_PREREG_2026-08-18.md@. @frustFfiMs@ is the one Wave-B
-- tile of the eviction pass that has never been split, and it carries FOUR OF
-- THE FIVE WORST PASSES measured on 2026-08-18 (64–117 ms;
-- @_EVICTMECH_RESULT_2026-08-18.md@ §4). Its mean is 0.938 ms and it fires on
-- 6.6 % of passes, so every mean-shaped statistic hides it.
--
-- == Why the existing @[EVICTPROF2]@ split did not answer this
--
-- The @frFfi@\/@frFp@\/@frTex@ decomposition in "Viewer.Frame.MeshEviction" has
-- existed since 2026-07-04, but it is gated on @OPENGIRL_EVICT_PROFILE2@
-- (__default OFF__), so on every default leg its @epNow@ returns 0 and every
-- sub-span is a structural zero; and even when armed it only accumulates a
-- WINDOW MEAN to stdout, diluted ~1\/8 by the even-frame divisor (its own
-- comment says so). A window mean is the wrong instrument for a tile whose
-- worst event is 124× its own mean. This module promotes the same brackets to
-- PER-FRAME CSV columns and makes them __default-ON__ (opt-out
-- @OPENGIRL_FRUSTSPLIT=0@, which issues no QPC read at all).
--
-- == The structural fact that shapes the split
--
-- Under the B-flip (@OPENGIRL_FRUST_SELF_SCHED@, default-ON) Haskell runs NO
-- frustum walk and NO query ccall in this bracket: the engine self-schedules and
-- walks inside @engine_build_nonrigged_draws_add_to_graph@, a DIFFERENT frame
-- phase. Haskell only DRAINS the staged @{entered,left,status}@. Every ccall
-- reachable in the bracket is a lock-free memcpy or a plain read
-- (@draw_builder.cpp:6089-6108@; the header states "no locks" at @:6123@). So an
-- engine-side-query component of this parent is ZERO BY CONSTRUCTION, and the
-- 64–117 ms must be either Haskell-side set work or the thread not running —
-- which is exactly what 'fsCycles' discriminates.
--
-- == Why this is a separate module
--
-- ⚠ The instrument was FIRST written inline in "Viewer.Frame.MeshEviction",
-- whose @runMeshEvictionPolicy@ is one enormous @do@ block. Adding ~30
-- statements and ~25 top-levels to that module drove GHC past __25 GB__ on that
-- one module and it never finished compiling (twice). Hoisting the machinery
-- here — including the two @allocaArray@ blocks, which now leave the host
-- function entirely — keeps that module's Core close to what it was. The
-- behaviour is identical: same calls, same thread, same order, render-thread
-- only.
--
-- ⚠ 'frsProfile2On' deliberately re-reads @OPENGIRL_EVICT_PROFILE2@ rather than
-- importing @MeshEviction.evictProfile2On@ — importing it would be a cycle. The
-- duplication is two @lookupEnv@ calls at CAF-init and keeps the pre-existing
-- @[EVICTPROF2]@ lane alive when FRUSTSPLIT is opted out.
--
-- == Attribution honesty
--
-- @frustumLidsForFold@ (in the caller) is bound with a bang that forces only
-- WHNF; its spine and elements are demanded by the @fp@ fold. This instrument
-- deliberately does NOT add a force to make leaf 5 look complete, so __the
-- @IntSet.toList@ + @map@ cost is charged to leaf 6__. Leaf 6 is an upper bound
-- on "the fp fold"; leaf 5 is a lower bound on "set maintenance".
--
-- Every export is @NOINLINE@ on purpose: one out-of-line call per probe site is
-- what keeps the measured function's Core unchanged.
module Viewer.Frame.FrustSplit
  ( frustSplitOn
  , fsNow
  , fsCycles
  , fsMark
  , frsArm
  , frsNotePath
  , frsAddCalls
  , frsSetBoundary
  , frsNoteFp
  , frsMarkFp
  , frsMark345
  , frsDrain
  , frsReadMembers
  , frsClose
  , frsSplitLeafName
  , takeFrustSplit
    -- * FP-RELOCATE rung 1 (2026-09-08): the engine owns the in-frustum residency set
  , fpRelocateOn
  , fpRelocOracleOn
  , fpRelocNegCtlOn
  , frTexRelocateOn
  , frTexRelocOracleOn
  , frTexRelocNegCtlOn
  , frTexEngineBuild
  , frTexEngineMembers
  , frTexEngineBuilds
    -- * REFITPREP rung 7 (2026-09-09): the engine keeps the frustum-grace stamp map + graced texture set
  , refitPrepRelocateOn
  , refitPrepOracleOn
  , refitPrepNegCtlOn
  , fpDeriveAtQuery
  , fpEngineBuild
  , fpEngineSize
  , fpEngineMembers
  , fpEngineMinMax
  , fpEngineTouch
  , fpEngineMaskSubset
  , fpEngineMember
  , fpEngineStats
    -- * E-2 FRUSTSETS (2026-10-30): one fold per frustum drain, no dead work
  , frustSetsOn
  , frustSetsActive
  , vfStampDead
  , fpDeriveAtQuerySets
  , frustSetsFixture
    -- * Boundary refs (exported so the caller can name the edge it is closing)
  , frsHovRef, frsGateRef, frsDrainRef, frsMembRef
  , frsSetRef, frsFpRef, frsTexRef
  ) where

import Control.Monad (when)
import Data.IORef
import Data.Int (Int64)
import Data.Word (Word8, Word32, Word64)
import qualified Data.ByteString as BS
import qualified Data.Set as Set
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Storable (peek)
import qualified Foreign.Ptr as FP
import qualified Foreign.C.Types as FC
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID(..), uuidBytes)
import Viewer.Win32 (queryPerformanceCounter)
import Renderer.FFI
  ( c_engine_frustum_drain_entered
  , c_engine_frustum_drain_left
  , c_engine_frustum_delta_status
  , c_engine_frustum_read_members
  , c_engine_fp_build
  , c_engine_fp_size
  , c_engine_fp_negctl_set
  , c_engine_fp_members
  , c_engine_fp_minmax
  , c_engine_fp_touch
  , c_mesh_frustum_resident_mask
  , c_engine_fp_stats
  , c_engine_frtex_build
  , c_engine_frtex_members
  , c_engine_frtex_negctl_set
  , c_engine_frtex_builds
  , c_engine_frust_drain_sets
  , c_engine_frust_sets_fixture
  )

-- ---------------------------------------------------------------------------
-- Gates
-- ---------------------------------------------------------------------------

-- | Ships __DEFAULT-ON__; @OPENGIRL_FRUSTSPLIT=0@ is the opt-out and issues no
-- QPC read at all, which is the NEGCTL arm.
{-# NOINLINE frustSplitOn #-}
frustSplitOn :: Bool
frustSplitOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRUSTSPLIT"
  pure $! v /= Just "0"

-- | See the module header: deliberately duplicated to avoid an import cycle.
{-# NOINLINE frsProfile2On #-}
frsProfile2On :: Bool
frsProfile2On = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_EVICT_PROFILE2"
  pure $! v == Just "1"

-- ---------------------------------------------------------------------------
-- FP-RELOCATE rung 1 (2026-09-08) — the in-frustum residency set moves ENGINE-SIDE
--
-- PIN CLASS: every function below is __PIN_RENDER__. They are called inline from
-- 'Viewer.Frame.MeshEviction.runMeshEvictionPolicy' and from
-- 'Viewer.MeshCache.flushTouches', both render-thread-only, and they reach GPU-adjacent
-- engine state (mesh @last_used_frame@). The engine-side fold itself is __FREE__ (POD in,
-- POD out) and forces no Haskell thunk domain, so @PIN_SOLE_FORCER@ is not engaged.
-- The protect→touch→evict chain stays __PIN_SEQ(protect)__: derive at the query site,
-- stamp at the flushTouches site with the same frame number, union under the same gate.
--
-- WHY: the two prior rungs (@fpfold-cpp-2026-09-07@, @lodrecon-cpp-2026-09-08@) folded in
-- C++ and then marshalled the WHOLE set back per query; both were byte-identical and both
-- were SLOWER, because ~1150 fresh 16-byte 'BS.ByteString's per query cost more than the
-- 'Data.Map' descents they deleted. Here the engine KEEPS the set and Haskell takes one
-- scalar; the set comes back only under the INCREMENT-1 fire gate and for the cadenced
-- periodic readers, and the request-side load gate is served by a batched MASK.
-- ---------------------------------------------------------------------------

-- | Ships __DEFAULT-ON__; @OPENGIRL_FP_RELOCATE=0@ is the opt-OUT and restores the exact
-- Haskell @fp = Set.fromList [...]@ derivation, the Haskell touch round trip and the
-- @frustumResidentSetRef@ publish — byte-identical to master, and the A/B baseline arm.
{-# NOINLINE fpRelocateOn #-}
fpRelocateOn :: Bool
fpRelocateOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FP_RELOCATE"
  pure $! v /= Just "0"

-- | D1/D8/C3 shadow comparator, __DEFAULT-OFF__ (gate legs only — the
-- @readyMemoHashOracleEnabled@ rule). When on, BOTH implementations run every pass and are
-- compared with EPS=0; see the @[EVSTAGE]@ line in "Viewer.Frame.MeshEviction".
{-# NOINLINE fpRelocOracleOn #-}
fpRelocOracleOn :: Bool
fpRelocOracleOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FP_RELOCATE_ORACLE"
  pure $! v == Just "1"

-- | Negative control N1, __DEFAULT-OFF__: the engine drops the member with the LARGEST
-- uuid from every build (the engine-side twin of the @Set.deleteMax@ negctl idiom). A leg
-- reporting @fpD=0@ without this having fired is a vacuous zero (the @db4b0cfd@
-- CLEAN-ZERO RULE). Armed once, at the first 'fpEngineBuild'.
{-# NOINLINE fpRelocNegCtlOn #-}
fpRelocNegCtlOn :: Bool
fpRelocNegCtlOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FP_RELOCATE_NEGCTL"
  pure $! v == Just "1"

-- ================================================================
-- FRTEX-RELOCATE rung 5 (2026-09-09): the engine BUILDS the in-frustum texture set
--
-- The rebuild of MeshEviction's frustum-texture set (the SOFT upload-priority hint
-- published through 'setTextureCacheInFrustumSet') was a Haskell rescan over the
-- in-frustum objects every 'frustTexEvery'-th query: on main 2.9 ms mean and 80 ms p99
-- per pass frame, 24% of the >150 ms frames (spike anatomy 2026-09-08). The engine now
-- derives the identical set (textureIDs ++ gltfOverrides ++ the five channel textures
-- of each render material, nulls dropped, union) from the same in-frustum LID vector and
-- returns it sorted-unique; Haskell rebuilds the Set with 'Set.fromDistinctAscList'.
-- Contract + byte-identity argument: engine/draw_builder.cpp (FRTEX-RELOCATE block).

-- | Ships __DEFAULT-ON__; @OPENGIRL_FRTEX_RELOCATE=0@ is the opt-OUT and restores the
-- Haskell full/delta rebuild byte-identically (the A/B baseline arm).
{-# NOINLINE frTexRelocateOn #-}
frTexRelocateOn :: Bool
frTexRelocateOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRTEX_RELOCATE"
  pure $! v /= Just "0"

-- | Shadow comparator, __DEFAULT-OFF__ (gate legs only): on every relocated rebuild the
-- Haskell full set is ALSO derived and compared with EPS=0; see @ftD@/@ftCmp@ on the
-- @[EVSTAGE]@ line in "Viewer.Frame.MeshEviction".
{-# NOINLINE frTexRelocOracleOn #-}
frTexRelocOracleOn :: Bool
frTexRelocOracleOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRTEX_RELOCATE_ORACLE"
  pure $! v == Just "1"

-- | Negative control, __DEFAULT-OFF__: the engine drops the SMALLEST member from every
-- build (the @Set.deleteMin@ negctl idiom). A leg reporting @ftD=0@ without this having
-- fired is a vacuous zero. Armed once, at the first 'frTexEngineBuild'.
{-# NOINLINE frTexRelocNegCtlOn #-}
frTexRelocNegCtlOn :: Bool
frTexRelocNegCtlOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRTEX_RELOCATE_NEGCTL"
  pure $! v == Just "1"

{-# NOINLINE frTexNegCtlArmedRef #-}
frTexNegCtlArmedRef :: IORef Bool
frTexNegCtlArmedRef = unsafePerformIO (newIORef False)

-- ================================================================
-- REFITPREP rung 7 (2026-09-09) / GRACEDELETE rung 10 (2026-09-09): the re-fit pass's PREP
--
-- Rung 7 found the two full-map walks per re-fit pass existed only to find a handful of
-- rows: (1) the graced-texture set walked the WHOLE frustum-grace stamp map with a
-- Map.lookup per stamp, and (2) the self-texture set walked every objectsRaw row for the
-- self avatar's bakes. Rung 7 relocated (1) to the engine and then PROVED it empty by
-- construction: the frustum walk skips avatar rows and, under the S6 slim marshal, only
-- avatar rows carry soTextureIDs -- the exemption had produced the empty set since
-- 2026-07-17. Owner ruling (2026-09-09, voice): delete it. Rung 10 removed the walk on
-- both arms, the engine build and this module's wrappers; the stamp map itself stays
-- (the mesh-side evictOldest grace-protect reads it). What remains of rung 7 is (2):
-- the self-texture set as a lookup over the memoized self-LID closure (MeshEviction.hs),
-- ORACLE-compared against the scan ([EVSTAGE] stD), NEGCTL = Set.deleteMin.

-- | Ships __DEFAULT-ON__; @OPENGIRL_REFITPREP=0@ is the opt-OUT and restores the Haskell
-- self-texture scan byte-identically (the A/B baseline arm).
{-# NOINLINE refitPrepRelocateOn #-}
refitPrepRelocateOn :: Bool
refitPrepRelocateOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REFITPREP"
  pure $! v /= Just "0"

-- | Shadow comparator, __DEFAULT-OFF__ (gate legs only): the Haskell scan ALSO runs on
-- every relocated pass and is compared with EPS=0 (@stD@ on @[EVSTAGE]@).
{-# NOINLINE refitPrepOracleOn #-}
refitPrepOracleOn :: Bool
refitPrepOracleOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REFITPREP_ORACLE"
  pure $! v == Just "1"

-- | Negative control, __DEFAULT-OFF__: the self set drops its minimum (the
-- @Set.deleteMin@ idiom) -- a leg reporting @stD=0@ without this having fired is a
-- vacuous zero.
{-# NOINLINE refitPrepNegCtlOn #-}
refitPrepNegCtlOn :: Bool
refitPrepNegCtlOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REFITPREP_NEGCTL"
  pure $! v == Just "1"

{-# NOINLINE frTexEngineBuild #-}
frTexEngineBuild :: IO Int
frTexEngineBuild = do
  when frTexRelocNegCtlOn $ do
    armed <- readIORef frTexNegCtlArmedRef
    when (not armed) $ do
      c_engine_frtex_negctl_set 1
      writeIORef frTexNegCtlArmedRef True
  fromIntegral <$> c_engine_frtex_build

-- | The engine-side set as a Haskell 'Set' (sorted-unique members -> fromDistinctAscList).
-- @n0@ = the size returned by the preceding 'frTexEngineBuild'.
{-# NOINLINE frTexEngineMembers #-}
frTexEngineMembers :: Int -> IO (Set.Set LLUUID)
frTexEngineMembers n0
  | n0 <= 0 = pure Set.empty
  | otherwise =
      allocaBytes (n0 * 16) $ \buf -> do
        n <- c_engine_frtex_members buf (fromIntegral n0)
        let !n' = min (fromIntegral n) n0
            go !i acc
              | i < 0 = pure acc
              | otherwise = do
                  !u <- LLUUID <$> BS.packCStringLen (FP.castPtr (buf `FP.plusPtr` (i * 16)), 16)
                  go (i - 1) (u : acc)
        xs <- go (n' - 1) []
        pure $! Set.fromDistinctAscList xs

{-# NOINLINE frTexEngineBuilds #-}
frTexEngineBuilds :: IO Int
frTexEngineBuilds = fromIntegral <$> c_engine_frtex_builds

{-# NOINLINE fpNegCtlArmedRef #-}
fpNegCtlArmedRef :: IORef Bool
fpNegCtlArmedRef = unsafePerformIO (newIORef False)

-- | Rebuild the engine-side @fp@ set from the engine's own in-frustum LID set. Call ONLY
-- where the Haskell fold used to run (the two query-frame tails) — never on a freeze
-- frame, so the freeze semantics are preserved exactly. Returns @fpSize@.
{-# NOINLINE fpEngineBuild #-}
fpEngineBuild :: IO Int
fpEngineBuild = do
  when fpRelocNegCtlOn $ do
    armed <- readIORef fpNegCtlArmedRef
    when (not armed) $ do
      c_engine_fp_negctl_set 1
      writeIORef fpNegCtlArmedRef True
  fromIntegral <$> c_engine_fp_build

-- | THE QUERY-SITE DERIVATION. Replaces, in one place out of "Viewer.Frame.MeshEviction"'s
-- giant @do@ block, the line that used to build the residency set:
--
-- @
--   !fp = Set.fromList [ mid | (_, Just mid) <- frustumLidsMids ]
--   Set.size fp \`seq\` pure ()
-- @
--
-- * __default (ON)__ — the engine folds its own in-frustum LID set over its own store and
--   KEEPS the result. Returns @(Set.empty, fpSize)@: NOTHING per-element crosses. The
--   caller uses the scalar everywhere the old code used @Set.size@\/@Set.null@, and pulls
--   the set back only under the fire gate.
-- * __opt-out__ — the byte-identical master fold, forced exactly as before.
--
-- Under 'fpRelocOracleOn' the Haskell fold ALSO runs and @|fp_cpp △ fp_hs|@ accumulates
-- into @driftRef@ with @cmpRef@ counting the comparisons (D1, EPS=0, anti-vacuity).
{-# NOINLINE fpDeriveAtQuery #-}
fpDeriveAtQuery :: IORef Int -> IORef Int -> [(Word32, Maybe LLUUID)]
                -> IO (Set.Set LLUUID, Int)
fpDeriveAtQuery driftRef cmpRef pairs
  | fpRelocateOn = do
      !n <- fpEngineBuild
      when fpRelocOracleOn $ do
        let !hsFp = Set.fromList [ mid | (_, Just mid) <- pairs ]
        engFp <- fpEngineMembers
        let !d = Set.size (Set.difference engFp hsFp)
               + Set.size (Set.difference hsFp engFp)
        modifyIORef' driftRef (+ d)
        modifyIORef' cmpRef (+ 1)
      pure (Set.empty, n)
  | otherwise = do
      let !fp = Set.fromList [ mid | (_, Just mid) <- pairs ]
      Set.size fp `seq` pure ()
      pure (fp, Set.size fp)

-- ================================================================
-- E-2 FRUSTSETS (lane-HP 2026-10-30): one fold per frustum drain, no dead work
--
-- Page memory/lanes/lane-HP_E2_FRUSTSETS_PAGE_2026-10-30.md (Envy GO 2026-10-30). On a B-flip
-- drain the engine walked the in-frustum LID set three times: the LOD reconcile's query
-- ('ESR.query', in 'noteFrustGraceDelta'), the fp fold ('fpEngineBuild') and, on every
-- frustTexEvery-th drain, the texture set. The first two compute the SAME mesh set. Now ONE
-- engine call ('c_engine_frust_drain_sets') folds once and feeds both; the texture build dedups
-- before its sort (engine side, same switch). PIN_RENDER: inline where the old calls ran, still
-- before the reconcile. No new per-element crossing: one call per drain, one scalar back.

-- | Ships __DEFAULT-ON__; @OPENGIRL_FRUSTSETS=0@ restores the three walks byte-identically. The
-- engine reads the same variable for the texture dedup (draw_builder.cpp, E-2 block).
{-# NOINLINE frustSetsOn #-}
frustSetsOn :: Bool
frustSetsOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_FRUSTSETS"
  pure $! v /= Just "0"

-- | The B-flip drain takes the ONE fold ('fpDeriveAtQuerySets') and skips its own 'ESR.query'.
-- Needs the engine-owned fp set (FP-RELOCATE); every other arm keeps today's calls.
{-# NOINLINE frustSetsActive #-}
frustSetsActive :: Bool
frustSetsActive = frustSetsOn && fpRelocateOn

-- | The [FILL-LAG] entered stamp ('VF.noteVramFillEntered') has no consumer while the R0 observer
-- is off, and R0 is off under FRTEX-RELOCATE (its gate in MeshEviction, 'runVramFillR0'). E-2
-- stops writing it there; telemetry only, R0 and its output are unchanged on every arm.
{-# NOINLINE vfStampDead #-}
vfStampDead :: Bool
vfStampDead = frustSetsOn && frTexRelocateOn

-- | 'fpDeriveAtQuery' on the E-2 arm: the same contract (call ONLY at the query-frame tail, never on
-- a freeze frame; returns @(Set.empty, fpSize)@), but the engine call also sets the LOD
-- reconcile's query rows + set from the same fold, so the caller skips 'ESR.query'. Same fp NEGCTL
-- arming and the same fpD oracle as 'fpDeriveAtQuery'. @vfGated@ = the [FILL-LAG] stamp was
-- skipped this drain (the engine counts it on the [FRUSTSETS] line: the witness that the gate ran).
{-# NOINLINE fpDeriveAtQuerySets #-}
fpDeriveAtQuerySets :: Int -> Bool -> IORef Int -> IORef Int -> [(Word32, Maybe LLUUID)]
                    -> IO (Set.Set LLUUID, Int)
fpDeriveAtQuerySets frame vfGated driftRef cmpRef pairs = do
  when fpRelocNegCtlOn $ do
    armed <- readIORef fpNegCtlArmedRef
    when (not armed) $ do
      c_engine_fp_negctl_set 1
      writeIORef fpNegCtlArmedRef True
  !n <- fromIntegral <$> c_engine_frust_drain_sets (fromIntegral frame) (if vfGated then 1 else 0)
  when fpRelocOracleOn $ do
    let !hsFp = Set.fromList [ mid | (_, Just mid) <- pairs ]
    engFp <- fpEngineMembers
    let !d = Set.size (Set.difference engFp hsFp)
           + Set.size (Set.difference hsFp engFp)
    modifyIORef' driftRef (+ d)
    modifyIORef' cmpRef (+ 1)
  pure (Set.empty, n)

-- | QC fixture over 16-byte keys: kind 0 = the E-2 texture dedup + sort, 1 = the pre-E-2 sort +
-- unique (both drop null keys), 2 = the E-2 fp key sort (nulls kept). @sabotage@ drops the
-- smallest output (NEG control). Keys must be 16 bytes each.
frustSetsFixture :: Int -> Bool -> [BS.ByteString] -> IO [BS.ByteString]
frustSetsFixture kind sabotage keys = do
  let n = length keys
      bytes = concatMap BS.unpack keys
  allocaArray (max 16 (n * 16)) $ \inp -> allocaArray (max 16 (n * 16)) $ \out -> do
    pokeArray inp bytes
    c <- c_engine_frust_sets_fixture (fromIntegral kind) (if sabotage then 1 else 0)
                                     inp (fromIntegral n) out (fromIntegral n)
    let !m = min (fromIntegral c) n
    flat <- peekArray (m * 16) out
    pure [ BS.pack (take 16 (drop (16 * i) flat)) | i <- [0 .. m - 1] ]

-- | @fpSize@ with no rebuild — the scalar that replaces @Set.size frustumProtect@ and
-- @Set.null frustumProtect@ everywhere on the hot path.
{-# NOINLINE fpEngineSize #-}
fpEngineSize :: IO Int
fpEngineSize = fromIntegral <$> c_engine_fp_size

-- | BLOCKER A materializer. Pull the engine set back as a 'Set.Set' 'LLUUID'. The engine
-- hands it back SORTED ASCENDING and UNIQUE, which is exactly @Data.Set@'s element order
-- (@LLUUID@'s @Ord@ is bytewise on the 16-byte 'BS.ByteString'), so
-- 'Set.fromDistinctAscList' rebuilds the identical tree in LINEAR time with ZERO
-- comparisons — unlike the @Set.fromList@ it replaces.
--
-- ⚠ This allocates one fresh 16-byte 'BS.ByteString' per member and is the measured-negative
-- shape if run every pass. Call it ONLY under the fire gate / on a cadence.
{-# NOINLINE fpEngineMembers #-}
fpEngineMembers :: IO (Set.Set LLUUID)
fpEngineMembers = do
  n0 <- fpEngineSize
  if n0 <= 0 then pure Set.empty else
    allocaBytes (n0 * 16) $ \buf -> do
      n <- c_engine_fp_members buf (fromIntegral n0)
      let !n' = min (fromIntegral n) n0
          go !i acc
            | i < 0 = pure acc
            | otherwise = do
                !u <- LLUUID <$> BS.packCStringLen (FP.castPtr (buf `FP.plusPtr` (i * 16)), 16)
                go (i - 1) (u : acc)
      xs <- go (n' - 1) []
      pure $! Set.fromDistinctAscList xs

-- | @(Set.findMin, Set.findMax)@ without materialising the set — the I-LODCHURN proxy.
-- 'Nothing' == @Set.null@.
{-# NOINLINE fpEngineMinMax #-}
fpEngineMinMax :: IO (Maybe (LLUUID, LLUUID))
fpEngineMinMax =
  allocaBytes 32 $ \buf -> do
    let maxP = buf `FP.plusPtr` 16
    ok <- c_engine_fp_minmax buf maxP
    if ok == 0 then pure Nothing else do
      !lo <- LLUUID <$> BS.packCStringLen (FP.castPtr buf, 16)
      !hi <- LLUUID <$> BS.packCStringLen (FP.castPtr maxP, 16)
      pure (Just (lo, hi))

-- | C1: stamp @last_used_frame@ over the engine's fp set. Same entry point, same skip
-- rules (HOT-only; WARM\/IN_TRANSIT untouched) and the same @UINT64_MAX@ never-touched
-- sentinel as 'Viewer.MeshCache.flushTouches'' own batch. Returns the D8 census.
{-# NOINLINE fpEngineTouch #-}
fpEngineTouch :: Word64 -> IO Int
fpEngineTouch fn = fromIntegral <$> c_engine_fp_touch fn

-- | BLOCKER B: the request-side LOAD gate (plan §2.8 C3), which is __not__ fire-gated.
-- ONE crossing over the caller's own candidate list; returns
-- @(fpSize, the subset of @us@ that are fp members)@. The returned 'Set.Set' REUSES the
-- caller's own 'LLUUID' values, so it allocates no uuid bytes.
--
-- @inFrustumOK u = fpSize == 0 || Set.member u sub || Set.member u admitSet@ is
-- byte-identical to the legacy @Set.null fs || Set.member u fs || ...@ for every @u@ drawn
-- from @us@. ⛔ A per-uuid @mesh_in_frustum_resident@ here is the measured-negative shape
-- and must not be built.
{-# NOINLINE fpEngineMaskSubset #-}
fpEngineMaskSubset :: [LLUUID] -> IO (Int, Set.Set LLUUID)
fpEngineMaskSubset us
  | null us = do { n <- fpEngineSize; pure (n, Set.empty) }
  | otherwise = do
      let !n = length us
          !flat = BS.concat (map uuidBytes us)   -- 16N, the flushTouches idiom
      BS.useAsCStringLen flat $ \(inBuf, _) ->
        allocaBytes n $ \mask -> do
          fpN <- c_mesh_frustum_resident_mask (FP.castPtr inBuf) (fromIntegral n) mask
          bits <- peekArray n mask
          let !sub = Set.fromList [ u | (u, b) <- zip us bits, b /= (0 :: Word8) ]
          pure (fromIntegral fpN, sub)

-- | Single-uuid membership — the @[DebugObj]@ watch probe ONLY (one watched object, on a
-- debug cadence). Never call this in a loop; see 'fpEngineMaskSubset'.
{-# NOINLINE fpEngineMember #-}
fpEngineMember :: LLUUID -> IO Bool
fpEngineMember u = do
  (_, sub) <- fpEngineMaskSubset [u]
  pure (Set.member u sub)

-- | Anti-vacuity counters: @(builds, touches, touchedN, maskCalls, maskUuids)@.
{-# NOINLINE fpEngineStats #-}
fpEngineStats :: IO (Word64, Word64, Word64, Word64, Word64)
fpEngineStats =
  allocaArray 5 $ \p -> do
    let p1 = p `FP.plusPtr` 8; p2 = p `FP.plusPtr` 16
        p3 = p `FP.plusPtr` 24; p4 = p `FP.plusPtr` 32
    c_engine_fp_stats p p1 p2 p3 p4
    a <- peek p; b <- peek p1; c <- peek p2; d <- peek p3; e <- peek p4
    pure (a, b, c, d, e)

-- | Read the QPC counter when EITHER consumer is armed. WIDENED rather than
-- switched: the pre-existing @[EVICTPROF2]@ accumulators read the same ticks and
-- neither gate may starve the other. (They only ACCUMULATE under
-- @evictProfile2On@, so arming FRUSTSPLIT changes nothing they report.)
{-# NOINLINE fsNow #-}
fsNow :: IO Int64
fsNow = if frustSplitOn || frsProfile2On then queryPerformanceCounter else pure 0

-- ---------------------------------------------------------------------------
-- Wall-vs-CPU
-- ---------------------------------------------------------------------------

-- | Retired cycles on THIS thread, for the wall-vs-CPU discrimination the T12
-- freeze lesson made mandatory (@_T12FREEZE_DIAGNOSIS_2026-08-18.md@: a 1.35 s
-- @unsafe@ call pinned its capability and the tell was @procCpuPct@ 0.64 against
-- a leg p50 of 16.24). @procCpuPct@ already exists in the CSV but is
-- WHOLE-PROCESS and PER-FRAME; this is this thread, this bracket. A 100 ms
-- bracket with cycles proportional to 100 ms was WALKING (successor = an
-- algorithmic rung); the same 100 ms with near-zero cycles was NOT RUNNING
-- (successor = scheduling\/allocation).
--
-- No absolute scale is claimed: cycles are published raw (÷1000 in the CSV) and
-- the leg calibrates against itself — the p99 of @ffCycK \/ ffMs@ over firing
-- passes is the on-CPU rate, and every pass is read as a fraction of it.
foreign import ccall unsafe "GetCurrentThread"
  c_fsCurrentThread :: IO (FP.Ptr ())
foreign import ccall unsafe "QueryThreadCycleTime"
  c_fsThreadCycles :: FP.Ptr () -> FP.Ptr Word64 -> IO FC.CInt

{-# NOINLINE fsCycles #-}
fsCycles :: IO Int64
fsCycles
  | not frustSplitOn = pure 0
  | otherwise = allocaArray 1 $ \p -> do
      th <- c_fsCurrentThread
      _  <- c_fsThreadCycles th p
      vs <- peekArray 1 p
      pure $! case vs of
        (v:_) -> fromIntegral (v :: Word64)
        _     -> 0

-- ---------------------------------------------------------------------------
-- Leaf table
-- ---------------------------------------------------------------------------

-- | Fixed leaf-id table (1-based, matching the emission order of the leaf list
-- and the @ffWorstId@ column). Stable across commits — a corpus query joins on
-- the id, so ids are APPENDED, never renumbered. Same convention as
-- @MeshEviction.evSplitLeafName@.
frsSplitLeafName :: Int -> String
frsSplitLeafName i = case i of
  1 -> "ffHov"    -- evDpB  -> tHov    hoverProtect + query-cache read
  2 -> "ffGate"   -- tHov   -> tGate   due-decision (sched-gen ccall / mod-8 + eps gate)
  3 -> "ffDrain"  -- tGate  -> tDrain  {entered,left,status} drain (3 ccalls + 2 peeks)
  4 -> "ffMemb"   -- tDrain -> tMemb   last_full + full member read (0 on delta frames)
  5 -> "ffSet"    -- tMemb  -> tSet    IntSet delta apply / rebuild + FRUST-GRACE
  6 -> "ffFp"     -- tSet   -> tFp     in-frustum object list + mesh-UUID set (see caveat)
  7 -> "ffTex"    -- tFp    -> tTex    in-frustum TEXTURE-UUID set
  8 -> "ffTail"   -- tTex   -> evFrEnd caches, oracle, eps baseline, resident-set publish
  _ -> "none"

-- ---------------------------------------------------------------------------
-- State
-- ---------------------------------------------------------------------------

-- Boundary ticks (0 = UNSET this frame; 'frsClose' carries forward).
{-# NOINLINE frsHovRef #-}
frsHovRef :: IORef Int64
frsHovRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsGateRef #-}
frsGateRef :: IORef Int64
frsGateRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsDrainRef #-}
frsDrainRef :: IORef Int64
frsDrainRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsMembRef #-}
frsMembRef :: IORef Int64
frsMembRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsSetRef #-}
frsSetRef :: IORef Int64
frsSetRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsFpRef #-}
frsFpRef :: IORef Int64
frsFpRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsTexRef #-}
frsTexRef :: IORef Int64
frsTexRef = unsafePerformIO (newIORef 0)

-- | The eight computed leaf spans, written once per pass by 'frsClose'.
{-# NOINLINE frsLeafRef #-}
frsLeafRef :: IORef [Int64]
frsLeafRef = unsafePerformIO (newIORef [])

-- Children of leaves 3 and 4: FFI-proper vs marshal. ACCUMULATED (a self-heal
-- can drain twice), so they are sums, not edges.
{-# NOINLINE frsDrCallRef #-}
frsDrCallRef :: IORef Int64
frsDrCallRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsDrPeekRef #-}
frsDrPeekRef :: IORef Int64
frsDrPeekRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsMbCallRef #-}
frsMbCallRef :: IORef Int64
frsMbCallRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsMbPeekRef #-}
frsMbPeekRef :: IORef Int64
frsMbPeekRef = unsafePerformIO (newIORef 0)

-- Counters. Every one is either a ccall's own return value (already in hand and
-- already forced by the peek that follows) or an O(1) read — nothing here walks
-- anything. ⚠ The cardinality of the maintained LID set is deliberately NOT
-- counted: @IntSet.size@ is O(n) and would be NEW WORK the phase does not do.
-- 'frsFpNRef' (O(1) @Data.Set.size@ on an already-forced set) is the working-set
-- proxy and 'frsMembNRef' is exact ground truth on every full frame.
{-# NOINLINE frsCallsRef #-}
frsCallsRef :: IORef Int
frsCallsRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsEntRef #-}
frsEntRef :: IORef Int
frsEntRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsLeftRef #-}
frsLeftRef :: IORef Int
frsLeftRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsMembNRef #-}
frsMembNRef :: IORef Int
frsMembNRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsFpNRef #-}
frsFpNRef :: IORef Int
frsFpNRef = unsafePerformIO (newIORef 0)
{-# NOINLINE frsFullRef #-}
frsFullRef :: IORef Int
frsFullRef = unsafePerformIO (newIORef 0)

-- | Which of the five control-flow paths ran: 0 = B-flip freeze (engine gen
-- unchanged), 1 = B-flip drain (the default query frame), 2 = A2 mod-8 throttle
-- skip, 3 = A2 camera-eps skip, 4 = A2 query. 2\/3\/4 are reachable only under
-- @OPENGIRL_FRUST_SELF_SCHED=0@ and are NOT the lane this rung measures; on the
-- A2 query path leaves 4 and 5 merge into leaf 3. A non-firing (odd) frame has
-- @frustFfiMs == 0@, which is the existing unambiguous non-firing tell.
{-# NOINLINE frsPathRef #-}
frsPathRef :: IORef Int
frsPathRef = unsafePerformIO (newIORef 0)

-- | Retired thread cycles across the whole bracket.
{-# NOINLINE frsCycRef #-}
frsCycRef :: IORef Int64
frsCycRef = unsafePerformIO (newIORef 0)

-- ---------------------------------------------------------------------------
-- Probes
-- ---------------------------------------------------------------------------

-- | Stamp one boundary of the chain. An UNSET boundary is 0 and 'frsClose'
-- carries the previous one forward, so a region this frame's control-flow path
-- never entered contributes exactly 0 and steals nothing from its neighbours.
{-# NOINLINE fsMark #-}
fsMark :: IORef Int64 -> IO ()
fsMark r = when frustSplitOn $ do
  t <- queryPerformanceCounter
  writeIORef r t

-- | Arm the chain at the top of the bracket: every boundary and counter back to
-- UNSET (0) for this pass.
{-# NOINLINE frsArm #-}
frsArm :: IO ()
frsArm = when frustSplitOn $ do
  writeIORef frsHovRef    0; writeIORef frsGateRef   0
  writeIORef frsDrainRef  0; writeIORef frsMembRef   0
  writeIORef frsSetRef    0; writeIORef frsFpRef     0
  writeIORef frsTexRef    0
  writeIORef frsDrCallRef 0; writeIORef frsDrPeekRef 0
  writeIORef frsMbCallRef 0; writeIORef frsMbPeekRef 0
  writeIORef frsCallsRef  0; writeIORef frsEntRef    0
  writeIORef frsLeftRef   0; writeIORef frsMembNRef  0
  writeIORef frsFpNRef    0; writeIORef frsFullRef   0
  writeIORef frsPathRef   0

{-# NOINLINE frsNotePath #-}
frsNotePath :: Int -> IO ()
frsNotePath p = when frustSplitOn $ writeIORef frsPathRef p

{-# NOINLINE frsAddCalls #-}
frsAddCalls :: Int -> IO ()
frsAddCalls n = when frustSplitOn $ modifyIORef' frsCallsRef (+ n)

-- | Note one boundary tick the caller already read (the pre-existing @epFr*@
-- stamps are reused rather than re-read, so the chain costs no extra QPC call at
-- those points).
{-# NOINLINE frsSetBoundary #-}
frsSetBoundary :: IORef Int64 -> Int64 -> IO ()
frsSetBoundary r t = when frustSplitOn $ writeIORef r t

-- | Leaf 6's boundary plus the O(1) working-set counter.
{-# NOINLINE frsNoteFp #-}
frsNoteFp :: Int64 -> Int -> IO ()
frsNoteFp t n = when frustSplitOn $ do
  writeIORef frsFpRef t
  writeIORef frsFpNRef n

-- | A2-lane leaf-6 close: reads its own tick, because that lane's @epFrFpB@ is 0
-- unless @OPENGIRL_EVICT_PROFILE2@ is armed and a 0 would read as UNSET.
{-# NOINLINE frsMarkFp #-}
frsMarkFp :: Int -> IO ()
frsMarkFp n = when frustSplitOn $ do
  t <- queryPerformanceCounter
  writeIORef frsFpRef t
  writeIORef frsFpNRef n

-- | A2-lane convenience: leaves 3, 4 and 5 all close at one boundary there.
{-# NOINLINE frsMark345 #-}
frsMark345 :: IO ()
frsMark345 = when frustSplitOn $ do
  t <- queryPerformanceCounter
  writeIORef frsDrainRef t
  writeIORef frsMembRef  t
  writeIORef frsSetRef   t

-- | The engine-staged @{entered,left,status}@ drain, verbatim from the B-flip
-- branch it was hoisted out of (bounded memcpy; three @unsafe@ ccalls), with the
-- FFI-proper vs marshal spans and the two delta sizes recorded. @nEnt@\/@nLeft@
-- are the ccalls' own returns — free, and already forced by the peek that
-- follows, so nothing new is evaluated.
--
-- Returns exactly what the inline @let@ used to: @(entered, left, fullResync)@.
{-# NOINLINE frsDrain #-}
frsDrain :: IO ([Word32], [Word32], Bool)
frsDrain = allocaArray 65536 $ \dBuf -> do
  c1    <- fsNow
  nEnt  <- c_engine_frustum_drain_entered dBuf 65536
  c2    <- fsNow
  ent   <- peekArray (fromIntegral (min nEnt 65536)) dBuf
  c3    <- fsNow
  nLeft <- c_engine_frustum_drain_left dBuf 65536
  c4    <- fsNow
  lft   <- peekArray (fromIntegral (min nLeft 65536)) dBuf
  c5    <- fsNow
  st    <- c_engine_frustum_delta_status
  c6    <- fsNow
  when frustSplitOn $ do
    modifyIORef' frsDrCallRef (+ ((c2 - c1) + (c4 - c3) + (c6 - c5)))
    modifyIORef' frsDrPeekRef (+ ((c3 - c2) + (c5 - c4)))
    writeIORef frsEntRef  (fromIntegral nEnt)
    writeIORef frsLeftRef (fromIntegral nLeft)
    modifyIORef' frsCallsRef (+ 3)
  pure (ent, lft, st /= 0)

-- | The periodic full-member read, hoisted out of the same branch, with the same
-- FFI-proper vs marshal split (children of leaf 4). Returns the members plus the
-- OUTER two ticks, so the caller can compute its pre-existing @frPeekMs@
-- (@tA -> tB@ = call + peek) unchanged — the @[EVICTPROF2]@ lane is untouched.
{-# NOINLINE frsReadMembers #-}
frsReadMembers :: IO ([Word32], Int64, Int64)
frsReadMembers = allocaArray 65536 $ \mBuf -> do
  tA <- fsNow
  nM <- c_engine_frustum_read_members mBuf 65536
  tC <- fsNow
  ms <- peekArray (fromIntegral (min nM 65536)) mBuf
  tB <- fsNow
  when frustSplitOn $ do
    modifyIORef' frsMbCallRef (+ (tC - tA))
    modifyIORef' frsMbPeekRef (+ (tB - tC))
    writeIORef frsMembNRef (fromIntegral nM)
    writeIORef frsFullRef 1
    modifyIORef' frsCallsRef (+ 1)
  pure (ms, tA, tB)

-- | Close the chain at @evFrEnd@: carry-forward fold over the seven boundaries,
-- then publish the eight leaf spans and the bracket's retired-cycle delta.
--
-- CARRY-FORWARD is the whole trick: an UNSET boundary (0) inherits the previous
-- one, so a region this frame's path never entered contributes exactly 0 and
-- steals nothing from its neighbours. The B-flip FREEZE path (93 % of firing
-- passes on the banked @emA0@ leg) therefore reports leaves 1, 2 and 8 only.
{-# NOINLINE frsClose #-}
frsClose :: Int64 -> Int64 -> Int64 -> IO ()
frsClose t0 tEnd cyc0 = when frustSplitOn $ do
  cyc1 <- fsCycles
  b1 <- readIORef frsHovRef
  b2 <- readIORef frsGateRef
  b3 <- readIORef frsDrainRef
  b4 <- readIORef frsMembRef
  b5 <- readIORef frsSetRef
  b6 <- readIORef frsFpRef
  b7 <- readIORef frsTexRef
  let cf prev x = if x == 0 then prev else x
      !c1 = cf t0 b1
      !c2 = cf c1 b2
      !c3 = cf c2 b3
      !c4 = cf c3 b4
      !c5 = cf c4 b5
      !c6 = cf c5 b6
      !c7 = cf c6 b7
  writeIORef frsLeafRef [ c1 - t0, c2 - c1, c3 - c2, c4 - c3
                        , c5 - c4, c6 - c5, c7 - c6, tEnd - c7 ]
  writeIORef frsCycRef $! (cyc1 - cyc0)

-- | Read-and-zero the eight leaf spans, the four children, the seven counters
-- and the bracket's thread-cycle delta. A separate take (not a widened tuple)
-- for the same reason @takeEvictSplit@ is separate — a stale caller must fail to
-- compile, not silently read a shifted field.
--
-- Zeroed on read so an odd (non-eviction) frame reports 0 instead of repeating
-- the previous even frame's values. All zero under @OPENGIRL_FRUSTSPLIT=0@: no
-- QPC read is issued at all, which is the NEGCTL arm.
takeFrustSplit :: IO ([Int64], [Int64], [Int], Int64)
takeFrustSplit = do
  ls <- readIORef frsLeafRef;   writeIORef frsLeafRef []
  a  <- readIORef frsDrCallRef; writeIORef frsDrCallRef 0
  b  <- readIORef frsDrPeekRef; writeIORef frsDrPeekRef 0
  c  <- readIORef frsMbCallRef; writeIORef frsMbCallRef 0
  d  <- readIORef frsMbPeekRef; writeIORef frsMbPeekRef 0
  n1 <- readIORef frsCallsRef;  writeIORef frsCallsRef 0
  n2 <- readIORef frsEntRef;    writeIORef frsEntRef 0
  n3 <- readIORef frsLeftRef;   writeIORef frsLeftRef 0
  n4 <- readIORef frsMembNRef;  writeIORef frsMembNRef 0
  n5 <- readIORef frsFpNRef;    writeIORef frsFpNRef 0
  n6 <- readIORef frsFullRef;   writeIORef frsFullRef 0
  n7 <- readIORef frsPathRef;   writeIORef frsPathRef 0
  cy <- readIORef frsCycRef;    writeIORef frsCycRef 0
  pure ( if length ls == 8 then ls else replicate 8 0
       , [a, b, c, d]
       , [n1, n2, n3, n4, n5, n6, n7]
       , cy )
