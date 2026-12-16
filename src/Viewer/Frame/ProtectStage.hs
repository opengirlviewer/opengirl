{-# LANGUAGE BangPatterns #-}

-- |
-- = DP-RELOCATE rung 2 + PROTECT-UNION rung 4 (2026-09-08)
--
-- @_STAGE_RELOCATION_PLAN_2026-09-08.md@ section 5, rungs 2 and 4. This module is the
-- Haskell face of two engine-side stores:
--
-- * __rung 2__ — the @distanceProtect@ near-floor set (the grow-then-swap superset the
--   4-slice shard maintains) now lives in the engine. Haskell still runs the slice
--   /scan/ over the @objectsRaw@ snapshot it already holds, and still owns the cursor
--   and the force-full decision; what moved is the SET ALGEBRA AND OWNERSHIP.
-- * __rung 4__ — the protect UNION and the demote pick's protect argument. The engine
--   3-way merges its own @fp@ (rung 1) and @dp@ (rung 2) with the Haskell remainder and
--   hands the result to the UNCHANGED @mesh_query_oldest_hot_impl@.
--
-- == ⚠ A correction to the plan, stated rather than silently adapted
--
-- Plan section 5 rung 2 says the sharded @nearViewer@ scan "moves to the engine, over
-- the store it already walks". __It cannot, byte-identically__, for two independent
-- reasons found in the current code:
--
-- 1. __Population.__ @distanceProtect@ scans @objectsRaw@, which is __not__
--    @SceneObjectManager::_objects@. It is the Haskell-side /cached and incrementally
--    patched/ marshal of @getNearbyObjects(prevSlC, drawDist)@ — nearby roots plus their
--    child closure, capped, and reused across frames while
--    @curGen == cGen && camDist2 < 16@. @_objects@ is a strict superset.
-- 2. __Position.__ @distanceProtect@'s entire predicate is a POSITION test, and position
--    is the one field plan section 3.5 itself names as volatile. Rung 1 folds @meshID@,
--    which is immutable for an object's lifetime, so its live-store read is identical;
--    a live-store /position/ read differs from the frame-top snapshot on every frame in
--    which anything moved, so an engine-side rescan can never hold EPS=0.
--
-- Re-looking the slice's objects up engine-side (Haskell ships LIDs, engine folds) is
-- also the wrong shape: it __adds__ a hash probe per element to delete a field read,
-- which is exactly the @fpfold-cpp@ measured-negative. So the scan stays where the data
-- already is and the engine takes the set.
--
-- == What that deletes
--
-- @Set.insert@ per hit (16-byte @memcmp@ tree inserts), @Set.union accum partial@,
-- @Set.union published accum'@ (a fresh superset every even frame), the two persistent
-- boxed @Set LLUUID@ IORefs that were cross-frame GC roots — and, with rung 4, the
-- materialisation of the distance set and of @fp@ entirely: the ~6.2k-element
-- @Set.unions@ of five sets and the @Set.toList -> map uuidBytes -> BS.concat@ 99 KB
-- re-flattening at @MeshCache.hs:1783-1785@, on every firing frame.
--
-- == PIN class
--
-- __Every export here is @PIN_RENDER@.__ They are called inline from
-- 'Viewer.Frame.MeshEviction.runMeshEvictionPolicy' and from
-- 'Viewer.MeshCache.evictOldest', both render-thread-only, and the rung-4 query reaches
-- @g_live_mesh_mutex@ and GPU-adjacent tier state through the unchanged ranking code.
-- The engine-side merges are __FREE__ (POD in, POD out) and force no Haskell thunk
-- domain, so @PIN_SOLE_FORCER@ is not engaged. The protect->touch->evict chain stays
-- __@PIN_SEQ(protect)@__, unchanged in order.
--
-- == Why a separate module
--
-- Same reason as "Viewer.Frame.FrustSplit": @runMeshEvictionPolicy@ is one enormous
-- @do@ block whose Core is already at GHC's limit (adding ~30 statements inline drove
-- GHC past 25 GB there, twice). Every export is __@NOINLINE@__ on purpose — one
-- out-of-line call per site is what keeps the host module's Core where it was.
-- It is deliberately NOT added to "Viewer.Frame.FrustSplit": that module is where rung 3
-- (@evict-stage-2026-09-08@) deletes the rung-1 accessor block wholesale, and a new file
-- keeps this rung's rebase surface at zero there.
module Viewer.Frame.ProtectStage
  ( -- * Gates
    dpRelocateOn
  , dpRelocOracleOn
  , dpRelocNegCtlOn
  , protRelocateOn
  , protRelocOracleOn
  , protRelocNegCtlOn
  , protArmNegCtl
    -- * rung 2 — the engine-side distance-protect store
  , dpSliceAdd
  , dpFreeze
  , dpPublishAccum
  , dpPublishFull
  , dpEngineSize
  , dpEngineMembers
  , dpEngineStats
    -- * SC-EV D1 — the shard's slice by index
  , dpMapSliceOn
  , dpSlice
  , dpSliceMap
  , dpSliceList
    -- * rung 2 — the per-frame regressors (CSV dpChunkN/dpHitsN/dpSizeN)
  , dpNoteChunk
  , dpNoteSize
  , takeDpRegressors
    -- * rung 4 — the protect union
  , protectFlagsFor
  , protectUnionSize
  , protectUnionMembers
  , protectEngineStats
    -- * shared marshalling
  , withUuidSet
  , withUuidList
  ) where

import Control.Monad (when)
import Data.IORef
import Data.Word (Word8, Word32, Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BU
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Storable (peek)
import qualified Foreign.Ptr as FP
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID(..), uuidBytes)
import Renderer.FFI
  ( c_engine_dp_slice_add
  , c_engine_dp_freeze
  , c_engine_dp_publish_accum
  , c_engine_dp_publish_full
  , c_engine_dp_size
  , c_engine_dp_members
  , c_engine_dp_negctl_set
  , c_engine_dp_stats
  , c_engine_protect_union_size
  , c_engine_protect_union_members
  , c_engine_protect_negctl_set
  , c_engine_protect_stats
  )

-- ---------------------------------------------------------------------------
-- Gates
-- ---------------------------------------------------------------------------

-- | Rung 2 ships __DEFAULT-ON__; @OPENGIRL_DP_RELOCATE=0@ is the opt-OUT and restores the
-- exact Haskell shard (the boxed @Set.insert@ fold, both @Set.union@s and the two
-- persistent set refs) — byte-identical to the rung-1 tip, and the A\/B baseline arm.
{-# NOINLINE dpRelocateOn #-}
dpRelocateOn :: Bool
dpRelocateOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_DP_RELOCATE"
  pure $! v /= Just "0"

-- | D2 shadow comparator, __DEFAULT-OFF__ (gate legs only — the
-- @readyMemoHashOracleEnabled@ rule). When on, the Haskell shard runs in shadow beside
-- the engine store every pass and the two consumed supersets are diffed with EPS=0.
{-# NOINLINE dpRelocOracleOn #-}
dpRelocOracleOn :: Bool
dpRelocOracleOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_DP_RELOCATE_ORACLE"
  pure $! v == Just "1"

-- | Negative control N-dp, __DEFAULT-OFF__: the engine drops the __smallest__ member from
-- the consumed superset. Deliberately the smallest and not the largest — the pre-existing
-- production negctl on this path (@evictGateNegCtlOn@, @MeshEviction.hs:3583@) is a
-- @Set.deleteMax@ which the shadow arm reproduces, so a @deleteMax@ here would cancel
-- against it and hand back a vacuous zero. Armed once, at the first engine call.
{-# NOINLINE dpRelocNegCtlOn #-}
dpRelocNegCtlOn :: Bool
dpRelocNegCtlOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_DP_RELOCATE_NEGCTL"
  pure $! v == Just "1"

-- | SC-EV D1 (lane-HPC 2026-11-25), __DEFAULT-ON__; @OPENGIRL_DP_MAPSLICE=0@ is the opt-OUT and
-- restores the list form (the pre-D1 code, byte-identical slice).
{-# NOINLINE dpMapSliceOn #-}
dpMapSliceOn :: Bool
dpMapSliceOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_DP_MAPSLICE"
  pure $! v /= Just "0"

-- | The shard's slice @cursor@ (@chunkSz@ elements, ascending key) by INDEX: 'Map.drop' /
-- 'Map.take' are O(log n), so the @cursor * chunkSz@ prefix of 'Map.elems' is no longer walked.
-- Same elements in the same order as 'dpSliceList' for every cursor, including the short last
-- slice and an empty one past the end (m31 gate suite @dp_slice@).
{-# NOINLINE dpSliceMap #-}
dpSliceMap :: Int -> Int -> Map.Map k v -> [v]
dpSliceMap chunkSz cursor m = Map.elems (Map.take chunkSz (Map.drop (cursor * chunkSz) m))

-- | The pre-D1 form: @take chunkSz (drop (cursor * chunkSz) (Map.elems m))@.
{-# NOINLINE dpSliceList #-}
dpSliceList :: Int -> Int -> Map.Map k v -> [v]
dpSliceList chunkSz cursor m = take chunkSz (drop (cursor * chunkSz) (Map.elems m))

-- | The production call site's slice ('dpMapSliceOn' picks the form).
{-# NOINLINE dpSlice #-}
dpSlice :: Int -> Int -> Map.Map k v -> [v]
dpSlice chunkSz cursor m
  | dpMapSliceOn = dpSliceMap chunkSz cursor m
  | otherwise    = dpSliceList chunkSz cursor m

{-# NOINLINE dpNegCtlArmedRef #-}
dpNegCtlArmedRef :: IORef Bool
dpNegCtlArmedRef = unsafePerformIO (newIORef False)

-- | Arm the engine-side negctl mask once. bit0 is __this rung's__ control
-- ('dpRelocNegCtlOn'); bit1 REPRODUCES @evictGateNegCtlOn@'s @Set.deleteMax@
-- (@MeshEviction.hs:3583@), which is behaviour the relocated arm owes — without it
-- @OPENGIRL_EVICTGATE_NEGCTL=1@ would silently mean two different things on the two arms.
-- The caller passes bit1 because the CAF that drives it lives in "Viewer.Frame.MeshEviction"
-- (importing it here would be a module cycle).
{-# NOINLINE dpArmNegCtl #-}
dpArmNegCtl :: Bool -> IO ()
dpArmNegCtl gateNegCtl = do
  armed <- readIORef dpNegCtlArmedRef
  when (not armed) $ do
    let !mask = (if dpRelocNegCtlOn then 1 else 0)
              + (if gateNegCtl      then 2 else 0) :: Word32
    when (mask /= 0) $ c_engine_dp_negctl_set mask
    writeIORef dpNegCtlArmedRef True

-- | Rung 4 ships __DEFAULT-ON__; @OPENGIRL_PROTECT_UNION=0@ is the opt-OUT and restores
-- the exact @Set.unions@ + @BS.concat@ marshal into @mesh_query_oldest_hot@ (v1).
--
-- ⚠ Rung 4 is only meaningful while rung 1 and rung 2 own their components, so it is
-- ANDed with 'dpRelocateOn' at the use site: with the distance shard opted out the engine
-- store is not being maintained and unioning it would be wrong, not merely slower.
{-# NOINLINE protRelocateOn #-}
protRelocateOn :: Bool
protRelocateOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PROTECT_UNION"
  pure $! v /= Just "0"

-- | The rung-4 union oracle (@protIdentDrift@ re-pointed at the engine union),
-- __DEFAULT-OFF__.
{-# NOINLINE protRelocOracleOn #-}
protRelocOracleOn :: Bool
protRelocOracleOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PROTECT_UNION_ORACLE"
  pure $! v == Just "1"

-- | Negative control N-prot, __DEFAULT-OFF__: the engine drops the LARGEST member of the
-- union it hands the demote pick, so @protD@ MUST go non-zero — and, because the member is
-- genuinely removed from the protect set the pick sees, @evictInFrustum@ can go non-zero
-- too when the dropped uuid is in view. ⛔ Never on a ship leg: it deliberately
-- un-protects a mesh. Armed once, at the first union build.
{-# NOINLINE protRelocNegCtlOn #-}
protRelocNegCtlOn :: Bool
protRelocNegCtlOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_PROTECT_UNION_NEGCTL"
  pure $! v == Just "1"

{-# NOINLINE protNegCtlArmedRef #-}
protNegCtlArmedRef :: IORef Bool
protNegCtlArmedRef = unsafePerformIO (newIORef False)

{-# NOINLINE protArmNegCtl #-}
protArmNegCtl :: IO ()
protArmNegCtl = when protRelocNegCtlOn $ do
  armed <- readIORef protNegCtlArmedRef
  when (not armed) $ do
    c_engine_protect_negctl_set 1
    writeIORef protNegCtlArmedRef True

-- ---------------------------------------------------------------------------
-- THE PER-FRAME REGRESSORS (CSV columns dpChunkN / dpHitsN / dpSizeN)
--
-- @distProtMs@ and @evPaDistMs@ are each linear in more than one variable, so a MEAN
-- pooled across arms whose slopes differ manufactures a fixed cost that does not exist.
-- (The texture lane proved this on 2026-09-08: a pooled mean invented a large intercept;
-- only a within-branch per-frame regression settled it.) These three are emitted PER FRAME
-- so the fit is per frame and within arm:
--
--   @distProtMs ~ dpChunkN + dpHitsN@   (scan cost + per-hit cost)
--   @evPaDistMs ~ dpSizeN@              (the set-size cost)
--
-- The rung's claim is a SLOPE change, not a level change: @evPaDistMs@ must be LINEAR in
-- @dpSizeN@ on the opt-out arm (two @Set.union@s over boxed trees, a 16-byte @memcmp@ per
-- comparison) and FLAT in it on the relocated arm (a scalar read). A mean improvement
-- alone would be a much weaker result.
--
-- They live HERE rather than in "Viewer.Frame.MeshEviction" only so
-- "Viewer.Frame.PerfTrace" can read them without importing that module — PerfTrace does
-- not import it today and adding that edge risks a cycle through the mesh-cache graph.
-- ---------------------------------------------------------------------------

-- | Objects the shard slice visited this pass. Written on BOTH arms with identical
-- arithmetic, so @distProtMs ~ dpChunkN@ is comparable across arms.
{-# NOINLINE dpChunkNRef #-}
dpChunkNRef :: IORef Int
dpChunkNRef = unsafePerformIO (newIORef (-1))

-- | RAW uuids the slice handed to the engine this pass. Written on the RELOCATED arm
-- only (see 'takeDpRegressors' for why the opt-out arm keeps the sentinel).
{-# NOINLINE dpHitsNRef #-}
dpHitsNRef :: IORef Int
dpHitsNRef = unsafePerformIO (newIORef (-1))

-- | @|consumed|@ this pass — the set-size regressor.
{-# NOINLINE dpSizeNRef #-}
dpSizeNRef :: IORef Int
dpSizeNRef = unsafePerformIO (newIORef (-1))

{-# NOINLINE dpNoteChunk #-}
dpNoteChunk :: Int -> IO ()
dpNoteChunk n = writeIORef dpChunkNRef $! n

{-# NOINLINE dpNoteSize #-}
dpNoteSize :: Int -> IO ()
dpNoteSize n = writeIORef dpSizeNRef $! n

-- | Read-and-reset the three per-frame regressors for the CSV row.
--
-- ⚠ The reset value is __-1, not 0__, and the distinction is load-bearing: the eviction
-- pass runs on EVEN frames only. -1 means \"not measured this frame\"; 0 would mean
-- \"measured, and it was zero\" — a real and different observation (an empty slice, or an
-- empty near set). A fit that silently treats un-measured rows as zeros is exactly the
-- pooling error this instrument exists to prevent. __Filter @dpChunkN >= 0@ before
-- fitting.__
--
-- @dpHitsN@ is written on the RELOCATED arm only and stays -1 on the opt-out arm,
-- deliberately. The honest regressor is the RAW hit count — both arms pay per raw hit (a
-- boxed @Set.insert@ with a 16-byte @memcmp@ on the old arm, a 16-byte @memcpy@ on the
-- new one) — and the opt-out arm cannot produce it for free: only @Set.size partial@,
-- which is DEDUPED and therefore a different quantity. Emitting a differently-defined
-- number under one column name is the trap; a sentinel is not. Counting raw hits on the
-- baseline arm would add per-element work to the arm being defended, which is worse.
{-# INLINE takeDpRegressors #-}
takeDpRegressors :: IO (Int, Int, Int)
takeDpRegressors = do
  c <- atomicModifyIORef' dpChunkNRef (\n -> (-1, n))
  h <- atomicModifyIORef' dpHitsNRef  (\n -> (-1, n))
  s <- atomicModifyIORef' dpSizeNRef  (\n -> (-1, n))
  pure (c, h, s)

-- ---------------------------------------------------------------------------
-- Shared marshalling
-- ---------------------------------------------------------------------------

-- | Hand a UUID list to the engine as one contiguous 16·N buffer. Same idiom as
-- @flushTouches@ / @evictOldest@ — one 'BS.concat', no per-element crossing.
{-# NOINLINE withUuidList #-}
withUuidList :: [LLUUID] -> (FP.Ptr Word8 -> Word32 -> IO a) -> IO a
withUuidList us k
  | null us   = k FP.nullPtr 0
  | otherwise = do
      let !flat = BS.concat (map uuidBytes us)
          !n    = BS.length flat `div` 16
      BU.unsafeUseAsCStringLen flat $ \(p, _) -> k (FP.castPtr p) (fromIntegral n)

-- | 'withUuidList' over a 'Set.Set'. __The ascending order is load-bearing__:
-- @Set.toList@ on a @Data.Set LLUUID@ is bytewise-ascending and unique, which is exactly
-- the order the engine's merge assumes, so the union is a linear 3-way merge with no
-- sort. (The engine still checks @is_sorted@ defensively.)
{-# NOINLINE withUuidSet #-}
withUuidSet :: Set.Set LLUUID -> (FP.Ptr Word8 -> Word32 -> IO a) -> IO a
withUuidSet s = withUuidList (Set.toList s)

-- | Rebuild a 'Set.Set' from an engine materialiser. The engine hands back SORTED
-- ASCENDING, UNIQUE members, which is exactly @Data.Set@'s element order, so
-- @fromDistinctAscList@ rebuilds the identical tree in linear time with ZERO comparisons.
{-# NOINLINE peekUuidSet #-}
peekUuidSet :: (FP.Ptr Word8 -> Word32 -> IO Word32) -> Int -> IO (Set.Set LLUUID)
peekUuidSet reader n0
  | n0 <= 0   = pure Set.empty
  | otherwise =
      allocaBytes (n0 * 16) $ \buf -> do
        n <- reader buf (fromIntegral n0)
        let !n' = min (fromIntegral n) n0
            go !i acc
              | i < 0 = pure acc
              | otherwise = do
                  !u <- LLUUID <$> BS.packCStringLen (FP.castPtr (buf `FP.plusPtr` (i * 16)), 16)
                  go (i - 1) (u : acc)
        xs <- go (n' - 1) []
        pure $! Set.fromDistinctAscList xs

-- ---------------------------------------------------------------------------
-- Rung 2 — the engine-side distance-protect store
-- ---------------------------------------------------------------------------

-- | @accum := accum UNION this slice's hits@. @cursor@ is passed for the anti-vacuity
-- census only (a @dpD=0@ means nothing unless the cursor was observed advancing
-- 0->1->2->3->0); the cursor itself still lives in @distProtCursorRef@.
--
-- Set semantics make the INPUT order irrelevant to the value, so the engine's
-- sort+unique+merge is the same set the @foldl' Set.insert@ built — that is the
-- byte-identity argument for this rung, and it is by construction, not by measurement.
-- Returns the RAW number of uuids handed over (not the accumulator size): that count is
-- the per-hit regressor 'distProtMs' is fitted against, and 'withUuidList' has already
-- computed it from the flat buffer, so reading it back costs nothing and forces no extra
-- traversal of @hits@.
{-# NOINLINE dpSliceAdd #-}
dpSliceAdd :: Bool -> Int -> [LLUUID] -> IO Int
dpSliceAdd gateNegCtl cursor hits = do
  dpArmNegCtl gateNegCtl
  withUuidList hits $ \p n -> do
    _ <- c_engine_dp_slice_add p n (fromIntegral cursor)
    writeIORef dpHitsNRef $! fromIntegral n
    pure (fromIntegral n)

-- | @consumed := published UNION accum@ — THIS pass's value, frozen where the Haskell
-- shard binds @consumed@.
--
-- ⛔ MUST be called BEFORE 'dpPublishAccum'. The Haskell binding is
-- @consumed = Set.union published accum'@ with @published@ read BEFORE the swap, so on the
-- last slice of a window the consumed value is a strict SUPERSET of the newly published
-- set. Swapping first and then answering @published ∪ accum@ would drop the old published
-- set on exactly that pass — UNDER-INCLUSION, which the shard's own SUPERSET SAFETY note
-- calls fatal (an unprotected visible mesh gets evicted = unbounded artifact).
{-# NOINLINE dpFreeze #-}
dpFreeze :: IO Int
dpFreeze = fromIntegral <$> c_engine_dp_freeze

-- | The boundary swap — @published := accum; accum := empty@.
{-# NOINLINE dpPublishAccum #-}
dpPublishAccum :: IO Int
dpPublishAccum = fromIntegral <$> c_engine_dp_publish_accum

-- | The forced full-scan path (cold bootstrap + the @curN*4 < lastN*3@ TP-cleared
-- detector): @published := the whole scan; accum := empty@.
-- Returns the RAW uuid count handed over, for the same reason as 'dpSliceAdd'.
{-# NOINLINE dpPublishFull #-}
dpPublishFull :: Bool -> [LLUUID] -> IO Int
dpPublishFull gateNegCtl hits = do
  dpArmNegCtl gateNegCtl
  withUuidList hits $ \p n -> do
    _ <- c_engine_dp_publish_full p n
    writeIORef dpHitsNRef $! fromIntegral n
    pure (fromIntegral n)

-- | @|published UNION accum|@ — the SCALAR that replaces @Set.size distanceProtect@.
{-# NOINLINE dpEngineSize #-}
dpEngineSize :: IO Int
dpEngineSize = fromIntegral <$> c_engine_dp_size

-- | Materialise the consumed superset. ⚠ Allocates one fresh 16-byte 'BS.ByteString' per
-- member — the measured-negative shape if run every pass. After rung 4 the ONLY callers
-- are the D2 oracle and the capped mod-60 \/ mod-600 diagnostics.
{-# NOINLINE dpEngineMembers #-}
dpEngineMembers :: IO (Set.Set LLUUID)
dpEngineMembers = do
  n0 <- dpEngineSize
  peekUuidSet c_engine_dp_members n0

-- | Anti-vacuity: @(slices, fulls, hits, publishes, cursorSeenBitmask)@. A gate leg
-- claiming @dpD=0@ must show @cursorSeen == 15@ (0->1->2->3 all observed), @fulls >= 1@
-- and @slices > 0@, or the zero is vacuous.
{-# NOINLINE dpEngineStats #-}
dpEngineStats :: IO (Word64, Word64, Word64, Word64, Word32)
dpEngineStats =
  allocaArray 4 $ \p ->
  allocaArray 1 $ \pc -> do
    let p1 = p `FP.plusPtr` 8; p2 = p `FP.plusPtr` 16; p3 = p `FP.plusPtr` 24
    c_engine_dp_stats p p1 p2 p3 pc
    a <- peek p; b <- peek p1; c <- peek p2; d <- peek p3; e <- peek pc
    pure (a, b, c, d, e)

-- ---------------------------------------------------------------------------
-- Rung 4 — the protect union
-- ---------------------------------------------------------------------------

-- | The union flags, derived from WHICH components the engine actually owns on this run:
-- bit0 = fp (rung 1, @OPENGIRL_FP_RELOCATE@), bit1 = dp (rung 2, @OPENGIRL_DP_RELOCATE@).
--
-- ⛔ This is a SAFETY interlock, not a convenience. A component that the engine is not
-- maintaining must be unioned by Haskell into @extra@ instead — unioning an unmaintained
-- (empty) engine store would produce an UNDER-INCLUSIVE protect set, which is the
-- evict-a-visible-mesh class, not a perf regression. The caller pairs every cleared bit
-- with the matching Haskell set in @extra@.
protectFlagsFor :: Bool -> Bool -> Word32
protectFlagsFor fpOwned dpOwned =
  (if fpOwned then 1 else 0) + (if dpOwned then 2 else 0)
{-# INLINE protectFlagsFor #-}

-- | @|extra UNION fp UNION dp|@ — the SCALAR that replaces @Set.size fullProtect@ /
-- @Set.size extremeProtect@ on the @[MeshLRU]@ \/ @[ColdDiag]@ \/ @[TAM-WARM-LRU]@ lines
-- and at the INCREMENT-1 gated force. Leaves the built union in the engine so a following
-- 'protectUnionMembers' (oracle only) reads the same value.
{-# NOINLINE protectUnionSize #-}
protectUnionSize :: Word32 -> Set.Set LLUUID -> IO Int
protectUnionSize flags extra = do
  protArmNegCtl
  withUuidSet extra $ \p n ->
    fromIntegral <$> c_engine_protect_union_size p n flags

-- | The union the LAST 'protectUnionSize' \/ demote pick built, as a 'Set.Set'. __Oracle
-- only__ — this is precisely the materialisation rung 4 exists to delete.
{-# NOINLINE protectUnionMembers #-}
protectUnionMembers :: IO (Set.Set LLUUID)
protectUnionMembers = do
  n0 <- fromIntegral <$> c_engine_protect_union_members FP.nullPtr 0
  peekUuidSet c_engine_protect_union_members n0

-- | Anti-vacuity: @(unionBuilds, extraUuidsCrossed, unionMembersProduced, v2Queries)@.
{-# NOINLINE protectEngineStats #-}
protectEngineStats :: IO (Word64, Word64, Word64, Word64)
protectEngineStats =
  allocaArray 4 $ \p -> do
    let p1 = p `FP.plusPtr` 8; p2 = p `FP.plusPtr` 16; p3 = p `FP.plusPtr` 24
    c_engine_protect_stats p p1 p2 p3
    a <- peek p; b <- peek p1; c <- peek p2; d <- peek p3
    pure (a, b, c, d)
