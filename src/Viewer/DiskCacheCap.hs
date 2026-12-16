{-# LANGUAGE BangPatterns        #-}
{-# LANGUAGE CPP                 #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.DiskCacheCap — enforced size cap for the on-disk asset cache (task #35).
--
-- == Why this exists
--
-- The on-disk cache (@cache\/textures@ *.j2c, @cache\/meshes@ *.mesh) had **no cap at
-- all** — working or otherwise. Every cap in the codebase before this one
-- (@animCacheCap@, the texture fallback cap, the mesh LRU) is an /in-memory/ bound.
-- The disk trees were unbounded by construction: measured 2026-08-01 at 158,856 files
-- \/ 55.98 GB on BoxName growing ~1.3–2.9 GB\/day, and 216 GB on BoxName before a manual
-- trim.
--
-- == The directory this must operate on
--
-- @cache\/textures@ and @cache\/meshes@ are **relative** paths in
-- "Viewer.TextureCache" and "Viewer.MeshCache", so they resolve against the process
-- working directory — the exe dir, not the repo root. On a box without a junction
-- those are two different directories, and measuring the wrong one is not
-- hypothetical: every @cacheGB=@ provenance stamp this project ever emitted described
-- a stale leftover while the live cache grew past 55 GB.
--
-- ⇒ This module takes the cache root **from the caller**, which passes the same
-- relative path the writer uses, and it **prints the fully-resolved absolute path at
-- startup**. Resolution is by canonicalisation, never by string comparison, so a
-- junctioned deployment (BoxName's topology: all four deployments junction @cache@ to
-- one directory) and a non-junctioned one (BoxName's) both report the true target.
--
-- == Policy
--
-- Least-recently-**accessed** eviction, triggered at write time, down to a low-water
-- mark.
--
-- ⚠ **Access time, never write time.** The cache is read-dominated: a hit returns
-- cached bytes without rewriting the file, so write time carries no recency
-- information whatsoever. On BoxName every file was written on or before a single date
-- while 46.7% had been read within the week — an oldest-write sweep would have
-- discarded the working set essentially at random. This is not a micro-optimisation;
-- keying it wrongly inverts the policy.
--
-- == Where the work happens
--
-- Both writers run on background fetch threads ('Viewer.MeshCache.meshFetchWorker' and
-- the texture HTTP fetch path), never the render thread, so eviction is amortised onto
-- the thread that caused the growth. The render thread never walks the directory and
-- never deletes a file. The one unavoidable full walk happens **once at startup**,
-- before the first frame.
--
-- Two different background threads write concurrently, so the index and its total live
-- behind a single 'MVar' **as one value**. Keeping the running total in a separate
-- 'IORef' would allow the two to drift, and a size accounting that can disagree with
-- its own index is exactly the class of bug this module exists to bound.
-- == One budget, two trees, and why the state is a module global
--
-- The disk budget is ONE budget, but the two trees are owned by two unrelated modules
-- ("Viewer.TextureCache", "Viewer.MeshCache"). Threading a handle through both record
-- types and their constructors would touch a lot of unrelated code to express
-- something that is genuinely global, so the state lives here as a 'MVar' global — the
-- same shape the codebase already uses for @animCacheCap@ and friends.
--
-- ⚠ A global initialised by an explicit @init@ call has an obvious failure mode: the
-- call gets forgotten or removed and every write silently no-ops, leaving a cap that
-- reports nothing and enforces nothing. That is the uninvoked-guard class, which this
-- project has now been bitten by three times. So 'noteCacheWrite' **self-initialises
-- from the known cache root** if 'initDiskCap' never ran, and says so loudly. Missing
-- wiring degrades to "works, with a warning and one late walk" instead of "silently
-- unbounded".
module Viewer.DiskCacheCap
  ( initDiskCap
  , noteCacheWrite
  , noteCacheHit
  , diskCapStats
  , evictDownForTest
  , evictMaxPasses
  , SweepRule(..)          -- [F22] lane-HPFEED 2026-11-29: test seam (disk-cap-trim-selftest)
  , evictDownRuleForTest   -- [F22]
    -- * Free-disk guard (P2, 2026-11-19)
  , cacheWriteAdmit
  , cacheWriteAdmitPeek
  , noteCacheWriteFailed
  , diskFreeStats
  , setDiskNoticeSink
  , reserveBytesFor
  , capEffBytes
    -- * [DISKGUARD-UI] what the viewer shows (lane-DEVTOOLS 2026-12-04): the notice words + the Preferences line
  , DiskGuardView(..)
  , DiskGuardShow(..)
  , diskGuardShow
  , diskNoticeText
  , diskGuardLine
  , diskFreeUpGB
  , NoticeKind(..)
  , noticeLatch
  , FreeView               -- [DISKGUARD-UI] the type only, for the TX9 / TX10 heap checks
  , freeViewForTest        -- [DISKGUARD-UI]
    -- * Test hooks (disk-cap-trim-selftest)
  , DiskCapState
  , newDiskCapStateForTest
  , walkWindowAdmitWith
  , noteCacheWriteSt
  , cacheWriteAdmitSt
  , noteCacheWriteFailedWith
  , diskFreeStatsSt
  , diskCapStatsSt
    -- * Test hooks (disk-cap-trim-selftest, DISKCAP-SCOPE 2026-11-25)
  , noteCacheHitSt
  , indexWalkWith
  , engineTrees
  , entryForTest
  , installCapForTest   -- [MESH-HIT] lane-HPFEED 2026-11-30 (mesh-hit-selftest)
    -- * Test hooks (disk-cap-trim-selftest, [RTREAD] lane-HPFEED 2026-11-29)
  , diskCapStatsPeekSt
  , holdIndexForTest
  , holdFreeForTest     -- [DISKGUARD-UI r3] TX12
    -- * Test hooks (disk-cap-trim-selftest, [TRIM-OFFLOCK] lane-HPFEED 2026-11-30)
  , StepHook
  , noteCacheWriteRuleForTest
  , evictDownStForTest
  ) where

import Viewer.LaunchManifest (maskUserPath)
import           Control.Concurrent      (forkIO, threadDelay)
import           Control.Concurrent.MVar (MVar, newMVar, modifyMVar, modifyMVar_, readMVar, tryReadMVar, putMVar, takeMVar, tryTakeMVar, withMVar)
import           Control.Exception       (SomeException, fromException, try, onException, mask, evaluate)
import           Control.Monad           (forM, unless, when)
import           Data.IORef              (IORef, newIORef, readIORef, atomicModifyIORef', atomicWriteIORef)
import           Data.Char               (isAsciiLower, isAsciiUpper, toUpper)   -- [DISKGUARD-UI]
import           Data.Int                (Int64)
import           Data.List               (isSuffixOf, sortOn)
import           Data.Maybe              (fromMaybe)
import qualified Data.Map.Strict         as Map
import qualified Data.Set                as Set
import           Data.Time.Calendar      (fromGregorian)
import           Data.Time.Clock         (UTCTime(..), getCurrentTime)
import           GHC.Clock               (getMonotonicTime)
import           System.Directory        ( doesDirectoryExist, listDirectory
                                         , canonicalizePath, getAccessTime
                                         , getFileSize )
import           System.Environment      (lookupEnv)
import           System.FilePath         ((</>), takeDirectory, takeDrive, normalise, equalFilePath)
import           System.IO               (hFlush, stdout)
import           System.IO.Error         (isFullError)
import           System.IO.Unsafe        (unsafePerformIO)
import           Text.Read               (readMaybe)
import qualified Viewer.SafeFile         as SF   -- [SAFEFILE] evictDown's delete off unsafe calls
#if defined(mingw32_HOST_OS)
import           Data.Bits               (shiftL, (.&.), (.|.))
import           Data.Word               (Word32, Word64)
import           Foreign.C.String        (CWString, withCWString, peekCWString)
import           Foreign.C.Types         (CInt(..))
import           Foreign.Marshal.Alloc   (allocaBytes)
import           Foreign.Ptr             (Ptr, nullPtr, plusPtr, intPtrToPtr)
import           Foreign.Storable        (peekByteOff)
#endif

-- | Index entry payload: file size in bytes, and last-access time.
type Entry = (Int64, UTCTime)

-- | The index and its running total, held as ONE value so they cannot drift.
data CapIndex = CapIndex
  { ciMap   :: !(Map.Map FilePath Entry)
  , ciTotal :: !Int64
  }

data DiskCapState = DiskCapState
  { dcsIndex   :: !(MVar CapIndex)
  , dcsRoot    :: !FilePath      -- ^ canonicalised cache root
  , dcsCap     :: !Int64         -- ^ high-water in bytes; 0 == disabled
  , dcsLow     :: !Int64         -- ^ the FIXED cap's low mark; the mark in force is 'fvLow'
  , dcsEvictN  :: !(IORef Int)
  , dcsEvictB  :: !(IORef Int64)
  , dcsDelFail :: !(IORef Int)           -- ^ [DISKCAP-SCOPE] evict deletes that failed (their bytes left the total)
    -- [P2 free-disk guard, 2026-11-19]
  , dcsFree     :: !(MVar FreeView)      -- ^ what the last volume read said, and the cap in force. [DISKGUARD-UI] an
                                         --   MVar, written ONLY through 'modifyFree' (the value is forced before it
                                         --   is stored), never a thunk; was an IORef under atomicModifyIORef'
  , dcsReserve  :: !(Maybe Int64)        -- ^ Nothing = the volume rule; Just 0 = guard OFF; Just n = n bytes
  , dcsReadFree :: !(FilePath -> IO (Maybe (Int64, Int64)))
                                         -- ^ @(bytes free to the caller, volume size)@; injected in the selftest
  , dcsRecheckB :: !Int64                -- ^ read the volume again after this many bytes written ...
  , dcsRecheckS :: !Double               -- ^ ... or after this many seconds, whichever comes first
  , dcsSlack    :: !Int64                -- ^ aim this far ABOVE the reserve (see 'writeSlackBytes')
  , dcsRefused  :: !(IORef Int)          -- ^ writes refused by the admit check
  , dcsSaid     :: !(IORef (Bool, Bool)) -- ^ last printed @(clamped, admit)@: the guard line is change-gated
  , dcsStatsLast :: !(IORef (Int, Int64)) -- ^ [RTREAD] the last @(files, bytes)@ a read of the index got ('diskCapStatsPeekSt')
  , dcsDrive    :: !Char                 -- ^ [DISKGUARD-UI] the root's drive letter, '?' when it has none (forced in 'mkState')
  , dcsFreeLast :: !(IORef FreeView)     -- ^ [DISKGUARD-UI r3] the last reading 'diskFreeStatsPeekSt' got; written and
                                         --   read ONLY by it (hs-render). First value = 'mkState''s first 'FreeView'.
  }

-- | The free-disk guard's view of the volume. One 'IORef', so the admit check is one read.
data FreeView = FreeView
  { fvCapEff  :: !Int64    -- ^ the cap in force, bytes: the fixed cap until a volume read says less
  , fvLow     :: !Int64    -- ^ evict down to this
  , fvFree    :: !Int64    -- ^ bytes free at the last read; -1 = no read yet, or the read failed
  , fvReserve :: !Int64    -- ^ the reserve at the last read
  , fvAdmit   :: !Bool     -- ^ may a new cache file be written
  , fvNextAt  :: !Double   -- ^ monotonic seconds: when the next timed read is due
  , fvSince   :: !Int64    -- ^ bytes written since the last read
  }

gib :: Int64
gib = 1024 * 1024 * 1024

-- | The space the cache leaves free on its volume: max(2 GiB, min(5 % of the volume, 10 GiB)).
--
-- This is the ladder cache's rule (engine/ladder_cache_policy.h @disk_reserve_bytes@), repeated here so the two
-- caches agree about the same disk: 256 GB = 10 GiB, 120 GB = 6 GiB. **Change them together.**
reserveBytesFor :: Int64 -> Int64
reserveBytesFor volBytes = max (2 * gib) (min (volBytes `div` 20) (10 * gib))

-- | The cap in force: @min(cap, cacheTotal + free - reserve)@, never negative.
--
-- NOT @min(cap, free - reserve)@: @free@ already excludes the cache's own bytes, so that form would cut a 30 GB
-- cache on a disk with 20 GB free to under 20 GB for no reason. The cache may hold what it holds plus whatever is
-- free above the reserve. @total + free@ does not move when the cache itself writes or evicts, so a value computed
-- at one volume read stays exact until another program uses or frees the disk.
capEffBytes :: Int64 -> Int64 -> Int64 -> Int64 -> Int64
capEffBytes cap total free reserve = max 0 (min cap (total + free - reserve))

-- | The writers write first and account second, and several fetch threads do so at once: up to
-- (threads x one file) lands between the trigger and the trim. The guard therefore aims this far above the reserve,
-- so the reserve itself is not dipped into by our own writes.
writeSlackBytes :: Int64
writeSlackBytes = 64 * 1024 * 1024

-- | Read the volume again after this much written, or this long, whichever comes first. The read also sees what
-- the index cannot: the ladder and BC7 caches, a second viewer, every other program.
recheckBytes :: Int64
recheckBytes = 256 * 1024 * 1024

recheckSecs :: Double
recheckSecs = 30

-- | The fixed cap as a bound: no size cap (@OPENGIRL_CACHE_CAP_GB=0@) = bounded by the disk alone.
capLimit :: DiskCapState -> Int64
capLimit st = if dcsCap st == 0 then maxBound else dcsCap st

fixedLow :: DiskCapState -> Int64
fixedLow st = if dcsCap st == 0 then maxBound else dcsLow st

guardOff :: DiskCapState -> Bool
guardOff st = dcsReserve st == Just 0

-- | No size cap and no free-disk guard: nothing is accounted, as before the guard.
allOff :: DiskCapState -> Bool
allOff st = dcsCap st == 0 && guardOff st

mkState :: MVar CapIndex -> FilePath -> Int64 -> Int64 -> Maybe Int64
        -> (FilePath -> IO (Maybe (Int64, Int64))) -> Int64 -> Double -> Int64 -> IO DiskCapState
mkState idx root capBytes lowBytes reserve reader recB recS slack = do
  evN  <- newIORef 0
  evB  <- newIORef 0
  delF <- newIORef 0
  refN <- newIORef 0
  said <- newIORef (False, True)
  let lim = if capBytes == 0 then maxBound else capBytes
      low = if capBytes == 0 then maxBound else lowBytes
      -- [DISKGUARD-UI] everything 'diskGuardShow' reads on the render thread is forced HERE, on the thread that builds
      -- the state, before it is published: the drive letter, the reserve inside its Maybe, the first 'FreeView', and
      -- (the @$!@ below) every strict field of the state. After this, only writers force anything the render thread sees.
      !drv = driveLetterOf root
      !res = case reserve of { Just !r -> Just r; Nothing -> Nothing }
  let !fv0 = FreeView lim low (-1) 0 True 0 0
  fv   <- newMVar fv0
  fvL  <- newIORef fv0                       -- [DISKGUARD-UI r3] the render-thread peek's last value (evaluated)
  -- [RTREAD] the first value the render-thread peek can return: the index as it is now (the walk's result, before the
  -- startup trim). mkState runs before the state is published, so nobody holds the index here; (0, 0) only if one did.
  ci0  <- tryReadMVar idx
  sl   <- case ci0 of
            Just ci -> let !nF = Map.size (ciMap ci); !nB = ciTotal ci in newIORef (nF, nB)
            Nothing -> newIORef (0, 0)
  pure $! DiskCapState idx root capBytes lowBytes evN evB delF fv res reader recB recS slack refN said sl drv fvL

-- | Default cap, in GB.
--
-- 35 rather than the 15 originally proposed, from the measured access distribution on
-- BoxName: the day-to-day working set is under 1.5 GB (3-day) but the 7-day set is
-- 26.1 GB, because soak days touch tens of GB while ordinary days touch under one.
-- **Sized for the soak week, since that is the week the cap actually binds.** 15 GB
-- clears the daily set comfortably and sits below the weekly one.
--
-- Pre-registered step-down (agreed with BoxName before the measurement runs): compare
-- @diskRate@ at matched venue between 35 and 15; if 15 costs more than ~10 points of
-- hit rate, 35 stands. A cap that can be lowered on evidence beats a cap argued to a
-- number in advance.
defaultCapGB :: Double
defaultCapGB = 35.0

-- | Fraction of the cap to evict down to, so eviction happens in batches instead of
-- one deletion per write while sitting exactly at the boundary.
lowWaterFrac :: Double
lowWaterFrac = 0.9

-- | [P2 free-disk guard] @OPENGIRL_CACHE_RESERVE_GB@: unset = @Right Nothing@ (the volume rule), a non-negative
-- number = @Right (Just bytes)@ (0 = the guard is off), anything else = @Left@ the text (the volume rule; said
-- loudly by 'newDiskCapState'). One parser for the ready state and the walk window ('walkWindowAdmit').
parseReserveGB :: Maybe String -> Either String (Maybe Int64)
parseReserveGB Nothing  = Right Nothing
parseReserveGB (Just s) = case readMaybe s :: Maybe Double of
  Just v | v >= 0 -> Right (Just (round (v * 1024 * 1024 * 1024)))
  _               -> Left s

-- | Build the cap state by walking the cache root once.
--
-- @root@ is the SAME (possibly relative) path the writers use; it is canonicalised
-- here and the absolute result is printed, so the operator can see which directory is
-- actually governed.
--
-- Env: @OPENGIRL_CACHE_CAP_GB@ overrides the default. **Opt-OUT only** (@0@ disables) —
-- never opt-in, per the project's default-on rule. An unparseable value falls back to
-- the default loudly rather than silently disabling the cap: a typo must not quietly
-- remove a bound.
newDiskCapState :: FilePath -> IO DiskCapState
newDiskCapState root = do
  absRoot <- canonicalizePath root
  mEnv    <- lookupEnv "OPENGIRL_CACHE_CAP_GB"
  capGB <- case mEnv of
    Nothing -> pure defaultCapGB
    Just s  -> case readMaybe s :: Maybe Double of
      Just v | v >= 0 -> pure v
      _ -> do
        putStrLn $ "[DISKCAP] WARNING: OPENGIRL_CACHE_CAP_GB=" ++ show s
                ++ " is not a non-negative number - using default " ++ show defaultCapGB
                ++ " GB. A malformed value must not silently remove the cap."
        pure defaultCapGB

  let capBytes = round (capGB * 1024 * 1024 * 1024) :: Int64
      lowBytes = round (fromIntegral capBytes * lowWaterFrac :: Double) :: Int64

  -- [DISKCAP-SCOPE 2026-11-25] The walk skips the engine's own trees ('engineTrees') and is keyed in the
  -- WRITERS' spelling: @root@ as passed (the relative path the writers resolve against the same working
  -- directory), through 'cacheKey'. It walked @absRoot@ before, so no write, hit or drop matched a walked
  -- entry. The total is the sum of the MAP, so two spellings of one file can never count twice.
  (entries, walkMs) <- timed (indexWalkWith engineTrees root)
  let m     = Map.fromList entries
      total = sum (map fst (Map.elems m))

  idx    <- newMVar (CapIndex m total)

  -- [P2 free-disk guard] Env: @OPENGIRL_CACHE_RESERVE_GB@. **Opt-OUT only**: unset = the volume rule
  -- ('reserveBytesFor'), @0@ = the guard is off, a number = that many GB. A malformed value keeps the rule, loudly.
  mRes    <- lookupEnv "OPENGIRL_CACHE_RESERVE_GB"
  reserve <- case parseReserveGB mRes of
    Right r -> pure r
    Left s  -> do
        putStrLn $ "[DISKCAP] WARNING: OPENGIRL_CACHE_RESERVE_GB=" ++ show s
                ++ " is not a non-negative number - using the volume rule."
                ++ " A malformed value must not silently remove the free-disk guard."
        pure Nothing

  putStrLn $ "[DISKCAP] root=" ++ maskUserPath absRoot
  putStrLn $ "[DISKCAP] not indexed (engine caches, each with its own cap and evictor): " ++ unwords engineTrees
  putStrLn $ "[DISKCAP] free-disk reserve: " ++ (case reserve of
      Nothing -> "max(2 GiB, min(5 % of the volume, 10 GiB))"
      Just 0  -> "OFF (OPENGIRL_CACHE_RESERVE_GB=0)"
      Just b  -> showGB b ++ " (OPENGIRL_CACHE_RESERVE_GB)")
  putStrLn $ "[DISKCAP] indexed " ++ show (Map.size m) ++ " files "
          ++ showGB total ++ " in " ++ show walkMs ++ "ms"
          ++ (if fastWalkOn then " walk=fast" else " walk=legacy")
          ++ (if capBytes == 0
                then "  cap=DISABLED (OPENGIRL_CACHE_CAP_GB=0)"
                else "  cap=" ++ showGB capBytes ++ " low=" ++ showGB lowBytes)
  hFlush stdout

  st <- mkState idx absRoot capBytes lowBytes reserve realReadFree recheckBytes recheckSecs writeSlackBytes

  -- An already-oversized cache is trimmed at startup rather than waiting for the next
  -- write. Otherwise a box that is 4x over cap stays over cap for as long as it happens
  -- not to download anything, and the cap would appear to "work" only on busy days.
  when (capBytes > 0 && total > capBytes) $ do
    putStrLn $ "[DISKCAP] over cap at startup (" ++ showGB total ++ " > "
            ++ showGB capBytes ++ ") - trimming now"
    hFlush stdout
    -- [TRIM-OFFLOCK] the only BLOCKING take of 'sweepLock' in production (nothing else is held here; the state is
    -- not CapReady yet, so no other thread notes into it). The sweep takes 'idx' (= this state's dcsIndex) per victim.
    withMVar sweepLock (\_ -> evictDownSt st)

  -- [P2 free-disk guard] The first volume read, on this background thread: a disk that is already under the reserve
  -- clamps the cap (and trims) now, not at the first write.
  refreshFree st

  pure st

-- | Record a successful cache write, then evict if that pushed us over the cap.
--
-- Called from the fetch threads immediately after the file lands. O(log n) in the
-- common case; the sort only happens on the rare write that crosses the high-water.
--
-- [FRZFIX L1] The entry's time is the clock, not the file's access time: the file was
-- written just now, so that IS its access time, and reading it back was directory's
-- getAccessTime -- an unsafe CreateFileW that holds this thread's capability (and so
-- any GC sync) for as long as the volume holds the open.
noteCacheWriteSt :: DiskCapState -> FilePath -> Int64 -> IO ()
noteCacheWriteSt = noteCacheWriteWith SweepF22 noStepHook

-- | [TRIM-OFFLOCK] lane-HPFEED 2026-11-30: 'noteCacheWriteSt' with the sweep rule + step hook as parameters (production =
-- 'SweepF22' + 'noStepHook'; disk-cap-trim-selftest passes its own via 'noteCacheWriteRuleForTest').
-- The insert and the "over" decision run under the index hold, which is RELEASED before the trim (master trimmed
-- inside it, so every hit and every write that arrived during a trim waited the whole trim: 2578 ms measured at the
-- default-cap scale, paper sec 6). A caller that finds 'sweepLock' taken returns at once: the running sweep reads the
-- LIVE total every step, so it covers this caller's bytes too (R5 tail bound: over the cap until the next write or
-- volume read, never growing; no pending flag, Envy call (e)).
noteCacheWriteWith :: SweepRule -> StepHook -> DiskCapState -> FilePath -> Int64 -> IO ()
noteCacheWriteWith rule hook st path sz
  | allOff st = pure ()      -- no size cap and no free-disk guard
  | otherwise = do
      now  <- getCurrentTime
      -- [P2] the cap IN FORCE: the fixed cap, or less when the last volume read said the disk is short.
      capE <- fvCapEff <$> readFree st
      over <- modifyMVar (dcsIndex st) $ \ci -> do
        let ci' = insertEntry (cacheKey path) (sz, now) ci
        ci' `seq` pure (ci', ciTotal ci' > capE)   -- published forced (the sweep reads snapshots off the hold)
      when over $ do
        _ <- trySweepLock $ do
          total <- evictDownStWith rule hook evictMaxPasses st
          -- The trim could not get under a cap the DISK set (every file left was read a moment ago): stop writing
          -- until a volume read says there is room again. [TRIM-OFFLOCK R5] ONLY the trimmer decides, after its
          -- sweep, from a fresh read of the total and of the cap in force; a loser never sets the flag.
          capE' <- fvCapEff <$> readFree st
          when (total > capE' && capE' < capLimit st) $ setAdmit st False
        pure ()
      -- The volume read, when due, is taken here: AFTER the index MVar is released, on this fetch thread.
      due <- claimRecheck st sz
      when due (refreshFree st)

-- ---------------------------------------------------------------------------
-- free-disk guard (P2, 2026-11-19; page ENVY_READ_CACHE_FREEDISK_GUARD C87A980E)
-- ---------------------------------------------------------------------------
--
-- Before this guard the only bound was the fixed cap (35 GB), checked AFTER a write landed: a box with 20 GB free
-- got a full disk from the cache alone, the failed writes were swallowed, and their short files stayed on disk.
-- Threads: every call below runs on a fetch thread or on the startup index thread. The volume read is a `safe`
-- foreign call ("Viewer.SafeFile") and is never taken under the index 'MVar'. Nothing here is on the frame path;
-- 'diskFreeStats' (one 'tryReadMVar' + 'IORef' reads, no call, never a wait: 'diskFreeStatsPeekSt') is the only part
-- the perf readout on the render thread touches.

-- | [DISKGUARD-UI] The ONE way to change the reading. The new 'FreeView' (all fields strict) is forced BEFORE it is
-- stored, so 'dcsFree' never holds a thunk and the writer that makes a reading is its only forcer. Envy [227edc]
-- 2026-12-04: atomicModifyIORef' is not a strict publish; it stores a selector thunk (lane-HPSCENE's heap check,
-- rlv-b2), which the next reader, hs-render included, would force. Only pure code runs inside the hold, so a
-- 'readFree' waits at most for one record update (longer if GHC preempts the holder), so hs-render never calls it:
-- its two readers ('diskGuardShow', 'diskFreeStatsPeekSt') use 'tryReadMVar' and fall back to their last value.
modifyFree :: DiskCapState -> (FreeView -> (FreeView, a)) -> IO a
modifyFree st f = modifyMVar (dcsFree st) $ \fv -> case f fv of (!fv', !r) -> pure (fv', r)

-- | The last reading, for the cache writers and the index thread (a blocking read; see 'modifyFree').
readFree :: DiskCapState -> IO FreeView
readFree st = readMVar (dcsFree st)

-- | Count @sz@ written and say whether a volume read is due; the caller that gets 'True' owns that read.
claimRecheck :: DiskCapState -> Int64 -> IO Bool
claimRecheck st sz
  | guardOff st = pure False
  | otherwise = do
      t <- getMonotonicTime
      modifyFree st $ \fv ->
        let since = fvSince fv + sz
        in if since >= dcsRecheckB st || t >= fvNextAt fv
             then (fv { fvSince = 0, fvNextAt = t + dcsRecheckS st }, True)
             else (fv { fvSince = since }, False)

setAdmit :: DiskCapState -> Bool -> IO ()
setAdmit st b = modifyFree st (\fv -> (fv { fvAdmit = b }, ()))

readVolume :: DiskCapState -> IO (Maybe (Int64, Int64))
readVolume st = do
  r <- try (dcsReadFree st (dcsRoot st)) :: IO (Either SomeException (Maybe (Int64, Int64)))
  pure (either (const Nothing) id r)

-- | The real volume read: the cache root, else its parent, else its drive (on a first start the root is not there
-- yet). The root is canonical, so a junctioned cache reads the volume it really lives on.
realReadFree :: FilePath -> IO (Maybe (Int64, Int64))
realReadFree root = go [root, takeDirectory root, takeDrive root]
  where
    go [] = pure Nothing
    go (d : ds) = do
      r <- SF.driveFreeAndTotal d
      case r of
        Just (a, t) -> pure (Just (clampI a, clampI t))
        Nothing     -> go ds
    clampI :: Integer -> Int64
    clampI = fromInteger . max 0 . min (toInteger (maxBound `div` 4 :: Int64))

-- | Derive and store the cap in force from one volume reading.
installReading :: DiskCapState -> Int64 -> Int64 -> Int64 -> IO ()
installReading st total free vol = do
  let reserve = fromMaybe (reserveBytesFor vol) (dcsReserve st)
      aim     = reserve + dcsSlack st
      capE    = capEffBytes (capLimit st) total free aim
      low | capE >= capLimit st = fixedLow st      -- not clamped: the fixed cap's own low mark
          | otherwise           = round (fromIntegral capE * lowWaterFrac :: Double)
  modifyFree st $ \fv ->
    (fv { fvCapEff = capE, fvLow = low, fvFree = free, fvReserve = reserve, fvAdmit = free > aim }, ())

-- | Read the volume and re-derive the cap in force; trim when the cache is over it.
--
-- A failed read keeps the fixed cap and lets writes through (the behaviour before the guard), and says so once.
-- When the disk is short the cache SHRINKS to give the reserve back, even when other programs filled the disk:
-- everything in it can be downloaded again. With nothing left to evict, writes are refused ('fvAdmit') and the
-- viewer runs from the network; the timed read in 'cacheWriteAdmitSt' lifts that when space returns.
refreshFree :: DiskCapState -> IO ()
refreshFree st
  | guardOff st = pure ()
  | otherwise = do
      m1 <- readVolume st
      case m1 of
        Nothing -> do
          modifyFree st $ \fv ->
            (fv { fvCapEff = capLimit st, fvLow = fixedLow st, fvFree = -1, fvReserve = 0, fvAdmit = True }, ())
          logOnce freeReadFailLogged $ "[DISKCAP] WARNING: free-space read failed on " ++ show (dcsRoot st)
            ++ " - the free-disk guard is NOT enforcing (fixed cap only) until a read succeeds"
        Just (free1, vol1) -> do
          total1 <- ciTotal <$> readMVar (dcsIndex st)
          installReading st total1 free1 vol1
          capE1 <- fvCapEff <$> readFree st
          -- [TRIM-OFFLOCK R5] a busy trimmer = skip this trim AND the post-trim re-read (the first installReading
          -- above stands); the running sweep reads the live total every step. The re-read runs after sweepLock is released.
          ran <- if total1 > capE1 then trySweepLock (evictDownSt st) else pure False
          when ran $ do
            -- The trim changed the volume: read it again so the admit flag describes the disk as it is now.
            total2 <- ciTotal <$> readMVar (dcsIndex st)
            m2 <- readVolume st
            case m2 of
              Just (free2, vol2) -> installReading st total2 free2 vol2
              Nothing            -> installReading st total2 (free1 + (total1 - total2)) vol1
          sayGuard st

-- | The guard's own log line, printed when @(clamped, admit)@ changes, and the one viewer notice per session.
sayGuard :: DiskCapState -> IO ()
sayGuard st = do
  fv <- readFree st
  let clamped = fvCapEff fv < capLimit st
      key     = (clamped, fvAdmit fv)
  changed <- atomicModifyIORef' (dcsSaid st) (\k -> (key, k /= key))
  when changed $ do
    putStrLn $ "[DISKCAP] free-disk guard: free=" ++ showGB (fvFree fv) ++ " reserve=" ++ showGB (fvReserve fv)
            ++ " capEff=" ++ showGB (fvCapEff fv)
            ++ " cap=" ++ (if dcsCap st == 0 then "OFF" else showGB (dcsCap st))
            ++ (if clamped then "  CLAMPED by the disk" else "  not clamped")
            ++ (if fvAdmit fv then "" else "  cache writes PAUSED until space returns")
    hFlush stdout
  -- [DISKGUARD-UI] the same condition as before (clamped under a real cap, or writes paused); the words now say which.
  mapM_ raiseDiskNotice (diskNoticeText (guardViewOf st fv))

-- | May a new cache file be written? Called by the texture and mesh fetch threads BEFORE the write. It also runs
-- the timed volume read when one is due, so a paused cache starts writing again once space returns.
cacheWriteAdmitSt :: DiskCapState -> IO Bool
cacheWriteAdmitSt st
  | guardOff st = pure True
  | otherwise = do
      due <- claimRecheck st 0
      when due (refreshFree st)
      peekAdmit st

peekAdmit :: DiskCapState -> IO Bool
peekAdmit st
  | guardOff st = pure True
  | otherwise = do
      ok <- fvAdmit <$> readFree st
      unless ok $ atomicModifyIORef' (dcsRefused st) (\x -> (x + 1, ()))
      pure ok

-- | A cache write FAILED. Delete what it left, forget it in the index, and say so once per session and kind.
--
-- The short file is deleted only when it is ours: a disk-full error, or a write that failed after "Viewer.SafeFile"'s
-- own create ('SF.isWriteAfterOpenError'). A failed OPEN deletes nothing: with a second viewer on the same cache a
-- sharing violation means the other viewer is writing that very file, and it is good.
noteCacheWriteFailedWith :: Maybe DiskCapState -> FilePath -> SomeException -> IO ()
noteCacheWriteFailedWith mst path e = do
  let full     = maybe False isFullError (fromException e)
      leftover = full || SF.isWriteAfterOpenError e
  when leftover $ do
    _ <- try (SF.removeIfExists path) :: IO (Either SomeException ())
    case mst of
      -- [TRIM-OFFLOCK] published forced ('$!'): the sweep reads index snapshots off the hold.
      Just st | not (allOff st) -> modifyMVar_ (dcsIndex st) (\ci -> pure $! dropEntry (cacheKey path) ci)
      _                         -> pure ()
  logOnce (if full then fullLogged else otherFailLogged) $
    "[DISKCAP] cache write failed" ++ (if full then " (DISK FULL)" else "") ++ ": " ++ show path ++ " : " ++ show e
      ++ (if leftover then " - the short file was deleted" else "")
      ++ "; later failures of this kind are not printed"
  -- A full disk is news the timed read may not have seen yet: read the volume now.
  when full $ maybe (pure ()) refreshFree mst

dropEntry :: FilePath -> CapIndex -> CapIndex
dropEntry path ci = case Map.lookup path (ciMap ci) of
  Just (old, _) -> ci { ciMap = Map.delete path (ciMap ci), ciTotal = ciTotal ci - old }
  Nothing       -> ci

-- | @(free, reserve, capEff, admit, refusedWrites)@ of the guard, or 'Nothing' while it is off or has no reading.
-- The FRESH read: 'readFree' blocks while a writer holds 'dcsFree', so it is for callers OFF the render thread (today:
-- disk-cap-trim-selftest only). The render thread's readout uses 'diskFreeStatsPeekSt'.
diskFreeStatsSt :: DiskCapState -> IO (Maybe (Int64, Int64, Int64, Bool, Int))
diskFreeStatsSt st
  | guardOff st = pure Nothing
  | otherwise = freeStatsOf <$> readFree st <*> readIORef (dcsRefused st)

-- | [DISKGUARD-UI r3] Envy [ff782e] READ 2026-12-04: the same terms as 'diskFreeStatsSt', and it NEVER BLOCKS.
-- PIN_RENDER caller: 'diskFreeStats' runs on hs-render (the periodic perf readout, every 60th frame), and every cache
-- write takes 'dcsFree' in 'claimRecheck'. The hold is pure code, but GHC can preempt the holder inside it, and a
-- 'readMVar' would then stall hs-render for a timeslice or more. 'tryReadMVar'; when a writer holds the reading, the
-- last one this peek got ('dcsFreeLast', the same pattern as 'diskCapStatsPeekSt' / 'dcsStatsLast'), so a busy read
-- never changes the readout's admit / pause key. The stored 'FreeView' is already evaluated ('modifyFree').
diskFreeStatsPeekSt :: DiskCapState -> IO (Maybe (Int64, Int64, Int64, Bool, Int))
diskFreeStatsPeekSt st
  | guardOff st = pure Nothing
  | otherwise = do
      m  <- tryReadMVar (dcsFree st)
      fv <- case m of
        Just fv -> atomicWriteIORef (dcsFreeLast st) fv >> pure fv
        Nothing -> readIORef (dcsFreeLast st)
      freeStatsOf fv <$> readIORef (dcsRefused st)

freeStatsOf :: FreeView -> Int -> Maybe (Int64, Int64, Int64, Bool, Int)
freeStatsOf fv n
  | fvFree fv < 0 = Nothing
  | otherwise     = Just (fvFree fv, fvReserve fv, fvCapEff fv, fvAdmit fv, n)

logOnce :: IORef Bool -> String -> IO ()
logOnce ref msg = do
  first <- atomicModifyIORef' ref (\b -> (True, not b))
  when first (putStrLn msg >> hFlush stdout)

{-# NOINLINE freeReadFailLogged #-}
freeReadFailLogged :: IORef Bool
freeReadFailLogged = unsafePerformIO (newIORef False)

{-# NOINLINE fullLogged #-}
fullLogged :: IORef Bool
fullLogged = unsafePerformIO (newIORef False)

{-# NOINLINE otherFailLogged #-}
otherFailLogged :: IORef Bool
otherFailLogged = unsafePerformIO (newIORef False)

-- | [DISKGUARD-UI] Which notice: the cache is held under its cap (clamped), or new files are not saved (paused).
data NoticeKind = NoticeClamped | NoticePaused deriving (Eq, Show)

-- | [DISKGUARD-UI] Envy [227edc] 2026-12-04: at most TWO notices per session. PAUSED is shown once, always, even
-- after a clamped one: the pause is the state the user needs to hear about. Clamped is shown only while nothing has
-- been shown yet. A paused notice uses up the clamped slot too, so stepping back from paused to clamped says nothing.
-- @(clampedShown, pausedShown) -> kind -> (show it?, new state)@. Pure: disk-cap-trim-selftest TX11.
noticeLatch :: (Bool, Bool) -> NoticeKind -> (Bool, (Bool, Bool))
noticeLatch s@(c, p) k = case k of
  NoticePaused  | not p        -> (True, (True, True))
  NoticeClamped | not (c || p) -> (True, (True, p))
  _                            -> (False, s)

-- | The viewer notices: the sink (a toast, set by the main module once the GUI state exists), the ONE notice that
-- arrived before the sink did (paused wins over clamped; within a kind the first stays), and what was shown.
-- An 'MVar' whose new value is forced before it is stored, like 'dcsFree'; the sink runs after the hold.
data NoticeSt = NoticeSt !(Maybe (String -> IO ())) !(Maybe (NoticeKind, String)) !Bool !Bool

{-# NOINLINE noticeRef #-}
noticeRef :: MVar NoticeSt
noticeRef = unsafePerformIO (newMVar (NoticeSt Nothing Nothing False False))

stepNotice :: (NoticeSt -> (NoticeSt, IO ())) -> IO ()
stepNotice f = do
  act <- modifyMVar noticeRef $ \n -> case f n of (!n', a) -> pure (n', a)
  _ <- try act :: IO (Either SomeException ())
  pure ()

-- | Tell the guard how to show its notices. A notice raised before this call is shown now.
setDiskNoticeSink :: (String -> IO ()) -> IO ()
setDiskNoticeSink f = stepNotice $ \(NoticeSt _ pend c p) -> case pend of
  Just (k, m) | (True, (c', p')) <- noticeLatch (c, p) k -> (NoticeSt (Just f) Nothing c' p', f m)
  _                                                      -> (NoticeSt (Just f) Nothing c p, pure ())

raiseDiskNotice :: (NoticeKind, String) -> IO ()
raiseDiskNotice (k, m) = stepNotice $ \n@(NoticeSt sink pend c p) -> case sink of
  Just f -> case noticeLatch (c, p) k of
    (True, (c', p')) -> (NoticeSt sink pend c' p', f m)
    _                -> (n, pure ())
  Nothing -> (NoticeSt sink (Just (keep pend)) c p, pure ())
  where
    keep (Just old@(NoticePaused, _))                         = old
    keep (Just old@(NoticeClamped, _)) | k == NoticeClamped   = old
    keep _                                                    = (k, m)

-- | TEST HOOK (disk-cap-trim-selftest, free-disk arms): the real guard over an INJECTED index and an injected
-- volume reader. @recheckB@ = bytes between volume reads; the timed read is always due (0 s), so every admit
-- check reads the fake volume and the arms are deterministic. Arguments: cap, reserve (0 = guard off), slack,
-- recheck bytes, reader, index entries.
newDiskCapStateForTest :: Int64 -> Int64 -> Int64 -> Int64 -> (FilePath -> IO (Maybe (Int64, Int64)))
                       -> [(FilePath, (Int64, UTCTime))] -> IO DiskCapState
newDiskCapStateForTest capBytes reserveB slack recheckB reader entries = do
  let m = Map.fromList [ (cacheKey p, e) | (p, e) <- entries ]   -- [DISKCAP-SCOPE] the one key form
  idx <- newMVar (CapIndex m (sum (map fst (Map.elems m))))
  mkState idx "" capBytes (round (fromIntegral capBytes * lowWaterFrac :: Double)) (Just reserveB) reader recheckB 0 slack

-- | Refresh an entry's recency on a disk HIT.
--
-- Without this the index's access times are frozen at startup and the policy degrades
-- to "least recently accessed /as of process start/" — which, over a long soak, is
-- close to arbitrary. Cheap: a map update, no filesystem call, no eviction check (a
-- read cannot grow the cache).
--
-- [FRZFIX L1] "No filesystem call" was FALSE until 2026-11-11: this read the file's
-- access time back through directory's getAccessTime (an unsafe CreateFileW), once per
-- disk hit, on the fetch threads, at the busiest seconds after a teleport. A hit IS an
-- access, now, so the clock is the right value -- and on a volume that does not update
-- access times on read, the old value never moved, so the refresh did nothing there.
noteCacheHitSt :: DiskCapState -> FilePath -> IO ()
noteCacheHitSt st path
  | allOff st = pure ()
  | otherwise = do
      now <- getCurrentTime
      -- [TRIM-OFFLOCK] published forced ('$!'): the sweep reads index snapshots off the hold.
      modifyMVar_ (dcsIndex st) $ \ci ->
        pure $! ci { ciMap = Map.adjust (\(s, _) -> (s, now)) (cacheKey path) (ciMap ci) }

-- | @(files, bytes, capBytes, evictedFiles, evictedBytes)@ for the periodic readout.
--
-- Raw terms, never a pre-divided percentage: a "% of cap" alone cannot distinguish a
-- small cache under a large cap from a large one under a larger cap, and both terms
-- are wanted at the call site.
diskCapStatsSt :: DiskCapState -> IO (Int, Int64, Int64, Int, Int64)
diskCapStatsSt st = do
  ci <- readMVar (dcsIndex st)
  n  <- readIORef (dcsEvictN st)
  b  <- readIORef (dcsEvictB st)
  pure (Map.size (ciMap ci), ciTotal ci, dcsCap st, n, b)

-- | [RTREAD] lane-HPFEED 2026-11-29 (paper lane-HPFEED_FETCHHOLD_DIAG_PAPER_2026-11-29.md sec 22.18 / 22.21). The same
-- terms as 'diskCapStatsSt', and it NEVER BLOCKS. PIN_RENDER caller: 'diskCapStats' runs on hs-render (the periodic perf
-- readout, every 60th frame). Every trim holds 'dcsIndex' for its whole sweep (per-victim access-time call + delete), so
-- the blocking read stalled hs-render for as long as the trim ran: telemetry must never block the render thread.
-- 'tryReadMVar'; when the index is held, the last @(files, bytes)@ a read got ('dcsStatsLast'; first value = the index
-- as 'mkState' found it). The evicted counters are IORefs, always current. 'diskCapStatsSt' stays the FRESH blocking read
-- for callers off the render thread (today: disk-cap-trim-selftest only).
diskCapStatsPeekSt :: DiskCapState -> IO (Int, Int64, Int64, Int, Int64)
diskCapStatsPeekSt st = do
  m <- tryReadMVar (dcsIndex st)
  (nF, nB) <- case m of
    Just ci -> do
      let !f = Map.size (ciMap ci)
          !t = ciTotal ci
      atomicWriteIORef (dcsStatsLast st) (f, t)
      pure (f, t)
    Nothing -> readIORef (dcsStatsLast st)
  n <- readIORef (dcsEvictN st)
  b <- readIORef (dcsEvictB st)
  pure (nF, nB, dcsCap st, n, b)

-- | TEST HOOK (disk-cap-trim-selftest, [RTREAD]): hold 'dcsIndex' for @us@ microseconds, as a trim does. Inside the
-- hold it signals @held@, and the index it puts back has one more entry (@path@, @sz@ bytes), so a read after the hold
-- sees a value the cache cannot have.
holdIndexForTest :: DiskCapState -> FilePath -> Int64 -> MVar () -> Int -> IO ()
holdIndexForTest st path sz held us = do
  now <- getCurrentTime
  modifyMVar_ (dcsIndex st) $ \ci -> do
    putMVar held ()
    threadDelay us
    pure $! insertEntry (cacheKey path) (sz, now) ci

-- | TEST HOOK (disk-cap-trim-selftest TX12, [DISKGUARD-UI r3]): hold 'dcsFree' the way a writer preempted inside
-- 'modifyFree' does: take it, signal @held@, wait for @release@, put the same reading back.
holdFreeForTest :: DiskCapState -> MVar () -> MVar () -> IO ()
holdFreeForTest st held release = do
  fv <- takeMVar (dcsFree st)
  putMVar held ()
  takeMVar release
  putMVar (dcsFree st) fv

-- ---------------------------------------------------------------------------
-- global handle
-- ---------------------------------------------------------------------------

-- | The cache root as the WRITERS spell it — relative, so it resolves against the
-- process working directory exactly as "Viewer.TextureCache" and "Viewer.MeshCache"
-- do. Writing an absolute path here would govern a different directory than the one
-- being written to on any box whose CWD is not the repo root, which is precisely the
-- failure that hid 55GB of unbounded growth behind an 11.6GB provenance stamp.
defaultCacheRoot :: FilePath
defaultCacheRoot = "cache"

-- | Lifecycle of the global. Explicit rather than @Maybe@ because "not started" and
-- "walk in progress" must behave DIFFERENTLY at a write: the first is a wiring bug
-- worth shouting about, the second is normal startup.
data CapPhase
  = CapNotStarted
  | CapBuilding !FilePath       -- ^ walk running on a background thread; the root as the writers spell it
  | CapReady !DiskCapState

{-# NOINLINE capRef #-}
capRef :: MVar CapPhase
capRef = unsafePerformIO (newMVar CapNotStarted)

-- | Writes that arrived while the initial walk was still running, so the undercount is
-- reported rather than inferred.
{-# NOINLINE missedWrites #-}
missedWrites :: IORef Int
missedWrites = unsafePerformIO (newIORef 0)

-- | Initialise the cap: walk the cache root, print the census, trim if already over.
--
-- ⚠ **The walk runs on a BACKGROUND thread**, because it is expensive: measured
-- 28.2 s for 158,856 files on BoxName. @System.Directory@ costs two syscalls per file
-- (@getFileSize@ then @getAccessTime@) where the Win32 directory enumeration returns
-- size and timestamps with the listing itself — so this is ~20x slower than the same
-- walk in PowerShell. Blocking startup for 28 s to install a cap is a worse bug than
-- the one the cap fixes.
--
-- ⇒ Consequence, stated rather than hidden: for the first ~30 s the cap is NOT
-- enforcing, and writes in that window are not accounted. They are counted and
-- reported, and the next startup's walk reconciles the total exactly. A follow-up
-- (persistent index, rider 1's other option) would remove the window entirely.
-- The free-disk guard DOES enforce in the window ('walkWindowAdmit', P2 deviation 7): it needs the
-- volume, not the index.
--
-- Idempotent: a second call while building or ready is ignored rather than re-walking.
initDiskCap :: FilePath -> IO ()
initDiskCap root = do
  start <- modifyMVar capRef $ \ph -> case ph of
    CapNotStarted -> pure (CapBuilding root, True)
    other         -> pure (other, False)
  when start $ do
    putStrLn "[DISKCAP] indexing cache in background (cap not enforcing until it completes)"
    hFlush stdout
    _ <- forkIO $ do
      st <- newDiskCapState root
      -- Install only after the walk AND any startup trim finish, so no write can see a
      -- half-built index and evict from a total that describes part of the directory.
      modifyMVar_ capRef $ \_ -> pure $! CapReady st    -- [DISKGUARD-UI] published evaluated: the render thread only reads
      missed <- readIORef missedWrites
      when (missed > 0) $ do
        putStrLn $ "[DISKCAP] " ++ show missed ++ " writes landed during the index walk "
                ++ "and are not in the total; next startup reconciles."
        hFlush stdout
      refusedW <- readIORef walkRefused
      when (refusedW > 0) $ do
        putStrLn $ "[DISKCAP] " ++ show refusedW ++ " cache writes were refused by the free-disk guard during the index walk."
        hFlush stdout
    pure ()

-- | Record a cache write and evict if it crossed the cap.
--
-- Never blocks on the walk: during 'CapBuilding' the write is counted as missed and
-- returns immediately. A fetch thread stalling for 28 s behind a startup index would
-- be a far worse regression than a brief accounting gap.
noteCacheWrite :: FilePath -> Int64 -> IO ()
noteCacheWrite path sz = do
  ph <- readMVar capRef
  case ph of
    CapReady st   -> noteCacheWriteSt st path sz
    CapBuilding _ -> atomicModifyIORef' missedWrites (\x -> (x + 1, ()))
    CapNotStarted -> do
      -- Wiring bug: the cap was never initialised. Say so; do not silently no-op, and
      -- do not self-initialise on a fetch thread either -- that would move a 28 s walk
      -- onto the download path.
      already <- atomicModifyIORef' missedWrites (\x -> (x + 1, x))
      when (already == 0) $ do
        putStrLn "[DISKCAP] WARNING: cache write before initDiskCap - the cap is NOT enforcing. Startup wiring is missing."
        hFlush stdout

-- | TEST HOOK (mesh-hit-selftest, [MESH-HIT] lane-HPFEED 2026-11-30): install a 'newDiskCapStateForTest' state as the
-- process's READY cap, so the production 'noteCacheHit' (through 'capRef') updates an index the test built. A selftest
-- process only; production never calls it (grep-proven at the build).
installCapForTest :: DiskCapState -> IO ()
installCapForTest st = modifyMVar_ capRef $ \_ -> pure (CapReady st)

-- | Refresh recency on a disk hit. No-op unless the index is ready.
noteCacheHit :: FilePath -> IO ()
noteCacheHit path = do
  ph <- readMVar capRef
  case ph of
    CapReady st -> noteCacheHitSt st path
    _           -> pure ()

-- | @(files, bytes, capBytes, evictedFiles, evictedBytes)@, or 'Nothing' if the cap
-- has not been initialised yet.
--
-- ⚠ **Deliberately does NOT self-initialise, unlike the write path.** This is read from
-- the periodic perf readout, which runs on the RENDER THREAD -- so a self-initialising
-- reader would drag the multi-second startup walk onto the one thread rider 1 forbids
-- it to touch, and it would do so only on boxes where the startup wiring was missing:
-- a stall that appears exclusively in the configuration nobody tested. A reader must
-- never be able to trigger the expensive path.
diskCapStats :: IO (Maybe (Int, Int64, Int64, Int, Int64))
diskCapStats = do
  ph <- readMVar capRef
  case ph of
    CapReady st -> Just <$> diskCapStatsPeekSt st   -- [RTREAD] never blocks (hs-render)
    _           -> pure Nothing

-- | [P2 free-disk guard] May a new cache file be written? For the texture and mesh FETCH THREADS, before the
-- write: it runs the timed volume read when one is due (a `safe` call, and a trim when the disk is short), so it
-- must not be called from the render thread. While the startup walk runs (and before 'initDiskCap') there is no
-- index yet, and the answer comes from 'walkWindowAdmit': the free-disk check needs the volume, not the index.
cacheWriteAdmit :: IO Bool
cacheWriteAdmit = do
  ph <- readMVar capRef
  case ph of
    CapReady st      -> cacheWriteAdmitSt st
    CapBuilding root -> walkWindowAdmit root
    CapNotStarted    -> walkWindowAdmit defaultCacheRoot

-- | As 'cacheWriteAdmit' but ONE 'IORef' read and no call at all: for cache writers whose thread is not known to
-- be off the render thread. The fetch threads keep the flag fresh (in the walk window too: 'walkAdmitRef').
cacheWriteAdmitPeek :: IO Bool
cacheWriteAdmitPeek = do
  ph <- readMVar capRef
  case ph of
    CapReady st -> peekAdmit st
    _           -> do
      ok <- readIORef walkAdmitRef
      unless ok $ atomicModifyIORef' walkRefused (\x -> (x + 1, ()))
      pure ok

-- | [P2 deviation 7] The startup walk window (before the index is ready). No index, but the free-disk check needs
-- none: admit iff the volume read says free > reserve + slack, the ready state's own rule ('installReading'). A
-- failed read admits, as 'refreshFree' does (selftest case J); reserve 0 = the guard is off = admit. One volume read
-- per call (one GetDiskFreeSpaceExW, far cheaper than the file write it guards; the window lasts the walk, ~30 s).
-- The verdict is kept in 'walkAdmitRef' for 'cacheWriteAdmitPeek', which must not make the call. When the index is
-- ready the ready state's first volume read ('newDiskCapState') takes over, with its trim and the one viewer notice.
walkWindowAdmit :: FilePath -> IO Bool
walkWindowAdmit root = do
  mEnv <- lookupEnv "OPENGIRL_CACHE_RESERVE_GB"
  walkWindowAdmitWith (either (const Nothing) id (parseReserveGB mEnv)) writeSlackBytes realReadFree root

-- | 'walkWindowAdmit' with the reserve (@Nothing@ = the volume rule, @Just 0@ = off), the slack and the volume
-- reader passed in. TEST HOOK too (disk-cap-trim-selftest case K).
walkWindowAdmitWith :: Maybe Int64 -> Int64 -> (FilePath -> IO (Maybe (Int64, Int64))) -> FilePath -> IO Bool
walkWindowAdmitWith mRes slack reader root
  | mRes == Just 0 = pure True
  | otherwise = do
      r <- try (reader root) :: IO (Either SomeException (Maybe (Int64, Int64)))
      ok <- case either (const Nothing) id r of
        Nothing          -> pure True
        Just (free, vol) -> do
          let reserve = fromMaybe (reserveBytesFor vol) mRes
              admit   = free > reserve + slack
          unless admit $ do
            atomicModifyIORef' walkRefused (\x -> (x + 1, ()))
            logOnce walkPauseLogged $ "[DISKCAP] free-disk guard (index still building): free=" ++ showGB free
              ++ " reserve=" ++ showGB reserve ++ "  cache writes PAUSED until space returns"
          pure admit
      atomicModifyIORef' walkAdmitRef (const (ok, ()))
      pure ok

-- | The walk window's last verdict, for 'cacheWriteAdmitPeek'. Starts 'True': before the first fetch-thread read
-- there is no reading, and no reading admits (as a failed read does).
{-# NOINLINE walkAdmitRef #-}
walkAdmitRef :: IORef Bool
walkAdmitRef = unsafePerformIO (newIORef True)

-- | Writes the walk window refused, reported when the index is ready.
{-# NOINLINE walkRefused #-}
walkRefused :: IORef Int
walkRefused = unsafePerformIO (newIORef 0)

{-# NOINLINE walkPauseLogged #-}
walkPauseLogged :: IORef Bool
walkPauseLogged = unsafePerformIO (newIORef False)

-- | A cache write failed: see 'noteCacheWriteFailedWith'. Works before the index is ready too (the short file is
-- deleted and the failure printed; only the index upkeep and the volume read wait for the index).
noteCacheWriteFailed :: FilePath -> SomeException -> IO ()
noteCacheWriteFailed path e = do
  ph <- readMVar capRef
  noteCacheWriteFailedWith (case ph of { CapReady st -> Just st; _ -> Nothing }) path e

-- | @(free, reserve, capEff, admit, refusedWrites)@ of the free-disk guard for the periodic readout; 'Nothing'
-- until the index is ready, while the guard is off, or before its first good volume read. No file-system call, and no
-- wait on 'dcsFree' ([DISKGUARD-UI r3]: 'diskFreeStatsPeekSt'; 'capRef' is read as 'diskCapStats' reads it).
diskFreeStats :: IO (Maybe (Int64, Int64, Int64, Bool, Int))
diskFreeStats = do
  ph <- readMVar capRef
  case ph of
    CapReady st -> diskFreeStatsPeekSt st
    _           -> pure Nothing

-- ---------------------------------------------------------------------------
-- [DISKGUARD-UI] what the viewer shows
-- ---------------------------------------------------------------------------
--
-- lane-DEVTOOLS 2026-12-04 (Envy [227edc] ruling: A the notice words split, B a read-only Preferences line,
-- C a pure-text selftest). What the guard does is unchanged: when it is short of space the cache first shrinks, and
-- only when nothing is left to give back are NEW files not saved. Cache reads go on either way, so the words say
-- "new downloads aren't being cached", never "the cache is off".
--
-- Threads (PIN_SOLE_FORCER: the writers of a reading). The reading lives in 'dcsFree', an 'MVar' written only by
-- the cache writers and the index thread, and only through 'modifyFree', which forces the new all-strict record
-- BEFORE it is stored: the MVar never holds a thunk (selftest TX9 checks it on the heap; TX10 shows the selector
-- thunk atomicModifyIORef' leaves, the old way). The constants read beside it ('dcsDrive', 'dcsCap', 'dcsSlack',
-- 'dcsReserve') are forced in 'mkState', and the state is published evaluated ('initDiskCap'). 'diskGuardShow' runs
-- on hs-render (PIN_RENDER, the Preferences line) and only reads: two 'tryReadMVar's, never a wait, no file-system
-- call. The view it builds is new and private to that thread. The line is therefore the LAST reading, as fresh as
-- the writers keep it (every 256 MiB written or 30 s, while they write).
--
-- Not covered: the engine's own guard for the ladder pool and BC7 tier (engine/ladder_cache_policy.h) is log-only
-- with its own thresholds, and no FFI getter exposes it; the line describes the texture + mesh cache guard only.

-- | The guard's last reading as the viewer shows it. All fields strict.
data DiskGuardView = DiskGuardView
  { dgvDrive  :: !Char    -- ^ the cache volume's drive letter, '?' when the root has none
  , dgvFree   :: !Int64   -- ^ bytes free at the last read
  , dgvAim    :: !Int64   -- ^ reserve + write slack: new files are saved while free is above this
  , dgvCapEff :: !Int64   -- ^ the cache limit in force
  , dgvCap    :: !Int64   -- ^ the fixed cap; 0 = none
  , dgvAdmit  :: !Bool    -- ^ are new downloads being saved
  } deriving (Eq, Show)

-- | What the Preferences line has to show.
data DiskGuardShow
  = DGNotRead              -- ^ the index walk is still running, or no good volume read yet
  | DGOff                  -- ^ @OPENGIRL_CACHE_RESERVE_GB=0@
  | DGRead !DiskGuardView
  deriving (Eq, Show)

-- | The view of one reading. Pure; every input is already evaluated (see the section note).
guardViewOf :: DiskCapState -> FreeView -> DiskGuardView
guardViewOf st fv =
  DiskGuardView (dcsDrive st) (fvFree fv) (fvReserve fv + dcsSlack st) (fvCapEff fv) (dcsCap st) (fvAdmit fv)

-- | PIN_RENDER reader for the Preferences line. Never blocks, no file-system call: 'tryReadMVar' on 'capRef' and on
-- 'dcsFree'. When a writer holds either one (a single record update), the line keeps what it showed last frame.
diskGuardShow :: IO DiskGuardShow
diskGuardShow = do
  m <- tryReadMVar capRef
  r <- case m of
    Just (CapReady st)
      | dcsReserve st == Just 0 -> pure (Just DGOff)
      | otherwise -> do
          mf <- tryReadMVar (dcsFree st)
          pure (fmap (\fv -> if fvFree fv < 0 then DGNotRead else DGRead (guardViewOf st fv)) mf)
    Just _  -> pure (Just DGNotRead)       -- not started, or the index walk is running
    Nothing -> pure Nothing                -- 'capRef' held for one of its two instant swaps
  case r of
    Just s  -> s `seq` atomicWriteIORef lastShownRef s >> pure s
    Nothing -> readIORef lastShownRef

-- | TEST HOOK (disk-cap-trim-selftest TX9 HEAP): the reading exactly as stored ('readMVar' forces nothing), for a
-- heap walk.
freeViewForTest :: DiskCapState -> IO FreeView
freeViewForTest = readFree

-- | The line hs-render showed last. Written and read ONLY by hs-render, always an evaluated value.
{-# NOINLINE lastShownRef #-}
lastShownRef :: IORef DiskGuardShow
lastShownRef = unsafePerformIO (newIORef DGNotRead)

-- | Whole GB (2^30 bytes, the unit of every size the viewer prints) to free so new files are saved again:
-- @reserve + slack - free@, rounded up, at least 1.
diskFreeUpGB :: DiskGuardView -> Int64
diskFreeUpGB v = max 1 ((dgvAim v - dgvFree v + gib - 1) `div` gib)

-- | Held under a real cap by the disk (a cap of 0 means no fixed cap, so nothing to be held under).
guardClamped :: DiskGuardView -> Bool
guardClamped v = dgvCap v /= 0 && dgvCapEff v < dgvCap v

-- | The notice this reading calls for, or 'Nothing'. Raised under the same condition as before the split; whether
-- it is SHOWN is 'noticeLatch''s call (paused once, clamped only first, at most two per session).
diskNoticeText :: DiskGuardView -> Maybe (NoticeKind, String)
diskNoticeText v
  | not (dgvAdmit v) = Just (NoticePaused, "Disk almost full: new downloads aren't being cached, so new places will "
                         ++ "load slower next time. Free up " ++ show (diskFreeUpGB v) ++ " GB on " ++ driveText v
                         ++ " to resume.")
  | guardClamped v   = Just (NoticeClamped, "Disk nearly full: the cache is limited to " ++ userGB (dgvCapEff v)
                         ++ " (" ++ userGB (dgvFree v) ++ " free on " ++ driveText v ++ ").")
  | otherwise        = Nothing

-- | The read-only Preferences line (Network tab).
diskGuardLine :: DiskGuardShow -> String
diskGuardLine DGNotRead = "Cache: free space not checked yet."
diskGuardLine DGOff     = "Cache: free-space guard off (OPENGIRL_CACHE_RESERVE_GB=0)."
diskGuardLine (DGRead v)
  | not (dgvAdmit v) = "Cache paused: disk almost full, new downloads aren't being cached. Free up "
                         ++ show (diskFreeUpGB v) ++ " GB on " ++ driveText v ++ " to resume."
  | guardClamped v   = "Cache limited to " ++ userGB (dgvCapEff v) ++ " (" ++ userGB (dgvFree v) ++ " free on "
                         ++ driveText v ++ ")."
  | otherwise        = "Cache: saving normally (" ++ userGB (dgvFree v) ++ " free on " ++ driveText v ++ ")."

driveText :: DiskGuardView -> String
driveText v = if dgvDrive v == '?' then "the cache drive" else [dgvDrive v, ':']

-- | A size for people: one decimal and a space ("12.5 GB"). The log lines keep 'showGB'.
userGB :: Int64 -> String
userGB b =
  let t = round (fromIntegral (max 0 b) * 10 / (fromIntegral gib :: Double)) :: Int64
  in show (t `div` 10) ++ "." ++ show (t `mod` 10) ++ " GB"

-- | The drive letter of a canonical Windows path, upper case; '?' for anything else (a UNC root, a relative path).
driveLetterOf :: FilePath -> Char
driveLetterOf (c : ':' : _) | isAsciiUpper c || isAsciiLower c = toUpper c
driveLetterOf _ = '?'

-- ---------------------------------------------------------------------------
-- internals
-- ---------------------------------------------------------------------------

insertEntry :: FilePath -> Entry -> CapIndex -> CapIndex
insertEntry path e@(sz, _) ci =
  case Map.lookup path (ciMap ci) of
    -- Overwrite of an existing entry: adjust the total by the DELTA, not by the new
    -- size. Adding the full size on a rewrite would inflate the total without bound
    -- and drive eviction from a number that no longer describes the disk.
    Just (old, _) -> ci { ciMap   = Map.insert path e (ciMap ci)
                        , ciTotal = ciTotal ci - old + sz }
    Nothing       -> ci { ciMap   = Map.insert path e (ciMap ci)
                        , ciTotal = ciTotal ci + sz }

-- | Delete least-recently-ACCESSED entries until at or below the low-water mark.
--
-- [TRIM-OFFLOCK] lane-HPFEED 2026-11-30 (paper lane-HPFEED_TRIM_OFFLOCK_PAPER_2026-11-29.md sec 2 / 7 / 8; Envy READ
-- 38A8CBCB + GLANCE of sec 8 D53D3A3D). The sweep no longer runs inside the caller's index hold. The caller holds
-- 'sweepLock' (one trimmer at a time) and NOTHING else. Each pass reads a fresh snapshot ('readMVar') and sorts it
-- outside any hold; each victim's step (exact-entry check, the atime re-check, the delete, the map ops) takes
-- 'dcsIndex' for that ONE victim. A hit or a note waits at most one victim's step, not the whole trim.
-- Lock order: 'sweepLock' < 'dcsIndex', a 2-node DAG (stdout = a leaf, printed with dcsIndex NOT held). Nothing takes
-- 'sweepLock' while holding 'dcsIndex': the trim's type is @DiskCapState -> IO ..@, no longer a @CapIndex -> IO CapIndex@
-- body run inside the caller's modifyMVar, so a caller that still holds the index cannot call it.
-- PIN class: not a frame node (fetch threads, the startup index thread). No new thread. The snapshot is the strict
-- index every writer publishes forced ('$!' / 'seq'); its entry TIMES are forced only by the sweep's sort and
-- re-check = PIN_SOLE_FORCER(disk-index entry times) = the 'sweepLock' holder (one at a time; hits replace a time
-- without forcing the old one).
evictDownSt :: DiskCapState -> IO ()
evictDownSt st = () <$ evictDownStWith SweepF22 noStepHook evictMaxPasses st

-- | [TRIM-OFFLOCK] one trimmer at a time (process-global; production has one state). Taken with NOTHING held:
-- 'trySweepLock' by the note and 'refreshFree' paths (busy = return at once), a blocking take only by the startup
-- trim and the test hooks.
{-# NOINLINE sweepLock #-}
sweepLock :: MVar ()
sweepLock = unsafePerformIO (newMVar ())

-- | Run @act@ holding 'sweepLock' if it is free and say 'True'; 'False' (nothing run) when another trim holds it.
trySweepLock :: IO () -> IO Bool
trySweepLock act = mask $ \restore -> do
  got <- tryTakeMVar sweepLock
  case got of
    Nothing -> pure False
    Just () -> do
      restore act `onException` putMVar sweepLock ()
      putMVar sweepLock ()
      pure True

-- | [TRIM-OFFLOCK] called with 0 right after each pass's pick (snapshot + sort) and with i >= 1 after that pass's
-- victim step i, with NO lock held. Production = 'noStepHook';
-- disk-cap-trim-selftest pauses and times the sweep through it.
type StepHook = Int -> IO ()

noStepHook :: StepHook
noStepHook _ = pure ()

-- | One victim step's outcome (the counts the old 'go' threaded).
data VStep = VStop | VSkip | VKept | VFail | VDel !Int !Int64

-- | How a sweep reads and steps the index. Production: a fresh 'readMVar' per pass and one 'modifyMVar' per victim
-- (the stepped index is published forced).
data IdxOps = IdxOps
  { ixRead :: IO CapIndex
  , ixStep :: (CapIndex -> IO (CapIndex, VStep)) -> IO VStep
  }

liveIdx :: DiskCapState -> IdxOps
liveIdx st = IdxOps
  { ixRead = readMVar (dcsIndex st)
  , ixStep = \f -> modifyMVar (dcsIndex st) (\ci -> do { (ci', r) <- f ci; ci' `seq` pure (ci', r) })
  }

-- | Upper bound on sweeps per eviction.
--
-- [TRIMFIX 2026-11-12, lane-BUG] ONE sweep was not enough. The re-check below KEEPS every
-- candidate whose real access time is newer than the indexed one, and the fast walk's
-- listed times lag the real ones (see 'fastWalkOn'). After a session that read most of the
-- cache, EVERY remaining entry is "kept" and the single sorted pass runs out of candidates
-- above the low mark. Measured on BoxName (kit 5f9be376, cap 5.0 GB, low 4.5 GB): 31,731
-- indexed, 16,413 evicted, 15,318 left at 5.54 GB = each file visited once, the rest all
-- kept, the trim stopped ABOVE THE CAP and never ran again until the next write.
--
-- A kept entry leaves the sweep with its REAL access time in the index. So a second sweep
-- sorts those entries by their true recency and deletes the oldest of them unless the time
-- moved AGAIN (a file read during the sweep itself). 3 sweeps: the second one settles the
-- lagging-index case; the third covers reads that land during the second. If the low mark
-- is still not reached the sweep says so instead of stopping silently.
evictMaxPasses :: Int
evictMaxPasses = 3

-- | [F22] lane-HPFEED 2026-11-29: which 'go' the sweep runs. 'SweepF22' is the only one production runs (no flag:
-- a correctness fix). 'SweepPreF22' = the 'go' before F22, kept ONLY as disk-cap-trim-selftest's NEG arm.
-- 'SweepF22ByPath' = F22 with 9a3b971cf's by-PATH marker delete ('dropMarkerOf'), kept ONLY as the selftest's R NEG arm.
data SweepRule = SweepPreF22 | SweepF22ByPath | SweepF22
  deriving (Eq, Show)

-- | The trim. The caller holds 'sweepLock' and NOTHING else. Returns the index total after it (a fresh read).
evictDownStWith :: SweepRule -> StepHook -> Int -> DiskCapState -> IO Int64
evictDownStWith rule hook maxPasses st = do
  -- [P2 free-disk guard] the low mark and the cap IN FORCE (the fixed ones until a volume read says less).
  fv <- readFree st
  let low = fvLow fv
      capE = fvCapEff fv
  sweepReport rule hook maxPasses st low capE (liveIdx st)

-- | The sweep body (master's 'evictDownTo', per victim). Under 'liveIdx' the passes, the lines and the counters run
-- with dcsIndex NOT held.
sweepReport :: SweepRule -> StepHook -> Int -> DiskCapState -> Int64 -> Int64 -> IdxOps -> IO Int64
sweepReport rule hook maxPasses st low capE ops = do
  fail0 <- readIORef (dcsDelFail st)
  (nDel, bDel, passes, keptLast) <- sweep 1 0 0
  fail1 <- readIORef (dcsDelFail st)
  ci' <- ixRead ops
  when (ciTotal ci' > low) $ do
    putStrLn $ "[DISKCAP] WARNING: trim stopped above the low mark (" ++ showGB (ciTotal ci')
            ++ " > " ++ showGB low ++ ") after " ++ show passes ++ " sweeps; "
            ++ show keptLast ++ " files kept as recently read in the last sweep"
    hFlush stdout
  -- [DISKCAP-SCOPE] a sweep whose deletes all failed prints too. failedDeletes = this session's deletes that
  -- failed; their bytes left the total, so a file still on disk is uncounted until the next walk.
  when (nDel > 0 || fail1 > fail0) $ do
    _ <- atomicModifyIORef' (dcsEvictN st) (\x -> (x + nDel, ()))
    _ <- atomicModifyIORef' (dcsEvictB st) (\x -> (x + bDel, ()))
    putStrLn $ "[DISKCAP] evicted " ++ show nDel ++ " files " ++ showGB bDel
            ++ " (now " ++ showGB (ciTotal ci') ++ " / cap " ++ showGB capE
            ++ ", sweeps " ++ show passes ++ ")"
            ++ (if fail1 > 0 then " failedDeletes=" ++ show fail1 else "")
    hFlush stdout
  pure (ciTotal ci')
  where
    sweep :: Int -> Int -> Int64 -> IO (Int, Int64, Int, Int)
    sweep pass nA bA = do
      -- [TRIM-OFFLOCK R3] a FRESH snapshot per pass, sorted with no hold. A kept step wrote its real time into the
      -- LIVE index, so pass 2 sorts by true recency. Pass 2 must NOT reuse pass 1's list: its entries are stale for
      -- every kept file, the exact-entry check would skip them all, and the sweep would stop above low (TRIMFIX's bug).
      victims <- do
          ci <- ixRead ops
          let vs = sortOn (snd . snd) (Map.toList (ciMap ci))   -- oldest access first
          _ <- evaluate (length vs)                              -- the sort runs HERE, with no hold
          pure vs
      hook 0
      (n1, b1, kept) <- go 0 nA bA 0 victims
      total1 <- ciTotal <$> ixRead ops
      if total1 > low && kept > 0 && pass < maxPasses
        then sweep (pass + 1) n1 b1
        else pure (n1, b1, pass, kept)

    go :: Int -> Int -> Int64 -> Int -> [(FilePath, Entry)] -> IO (Int, Int64, Int)
    go _ !nAcc !bAcc !kept [] = pure (nAcc, bAcc, kept)
    go !i !nAcc !bAcc !kept (v : rest) = do
      r <- ixStep ops (step v)
      hook (i + 1)
      case r of
        VStop    -> pure (nAcc, bAcc, kept)
        VSkip    -> go (i + 1) nAcc bAcc kept rest
        VFail    -> go (i + 1) nAcc bAcc kept rest
        VKept    -> go (i + 1) nAcc bAcc (kept + 1) rest
        VDel n b -> go (i + 1) (nAcc + n) (bAcc + b) kept rest

    -- One victim's step, run inside ONE dcsIndex hold ('ixStep'). The per-victim logic is master's, EXACTLY (F22
    -- skips, the marker skip, the atime re-check right before the delete, failedDeletes, 'dropMarkerOf'), plus the
    -- exact-entry check. The stop test reads the LIVE total, so a loser's bytes noted mid-trim are covered (R5).
    step :: (FilePath, Entry) -> CapIndex -> IO (CapIndex, VStep)
    step (p, (sz, tIdx)) ci
      | ciTotal ci <= low = pure (ci, VStop)
      -- [F22] lane-HPFEED 2026-11-29. An entry this sweep already removed (a marker deleted with its j2c, below) is
      -- not a victim again: without this, the stale list entry would fail its delete and count in dcsDelFail.
      | rule /= SweepPreF22, not (Map.member p (ciMap ci)) = pure (ci, VSkip)
      -- [F22] A texture's ".partial" marker is NEVER a victim by itself: it leaves only WITH its j2c ('dropMarkerOf').
      -- Deleting it alone while its j2c is on disk turns the j2c prefix into what reads as a COMPLETE asset (TC reads
      -- the marker only when the j2c exists). Markers enter the index only through the startup walk, at 0 B with a
      -- walk-time atime and never hit-refreshed, so they sort as the OLDEST victims. An ORPHAN (no j2c indexed or on
      -- disk) is kept too (Envy GLANCE of 0617b48ef, paper 22.18): TEX-WB rewrites a marker IN PLACE before its j2c
      -- lands, and that rewrite's atime is not trustworthy when NTFS last-access updates are off; an orphan costs 0 B
      -- and is harmless. Skipped = not deleted, not counted as kept, left in the index (0 B).
      | rule /= SweepPreF22, Just _ <- partialMarkerTarget p = pure (ci, VSkip)
      -- [TRIM-OFFLOCK] the EXACT-ENTRY check (rider 1, the same-path race). The victim came from a snapshot taken
      -- with no hold; if the LIVE entry is no longer exactly (sz, tIdx), a hit or a re-fetch + note changed it since,
      -- and it is not a victim any more: SKIP. The check, the re-check and the delete sit in ONE dcsIndex hold, and
      -- every note takes that hold, so a note lands either before the check (=> skip) or after the step. A writer
      -- between "fresh file renamed into place" and "its note" is protected only by the atime re-check, as on master.
      | rule /= SweepPreF22, Map.lookup p (ciMap ci) /= Just (sz, tIdx) = pure (ci, VSkip)
      | otherwise = recheck
      where
       recheck = do
          -- RE-CHECK COLDNESS AT THE MOMENT OF DELETION.
          --
          -- The index is NOT a snapshot: the startup walk takes ~29 s on a 159k-file
          -- cache and runs on a background thread while the viewer is already fetching
          -- and serving disk hits. A file visited early in the walk records the atime it
          -- had then, and may have been read seconds later -- so trusting the recorded
          -- value can evict an entry that is actively in use. That is not a rare race:
          -- the walk overlaps precisely the load-in burst, which is when the cache is
          -- read hardest.
          --
          -- One extra stat, and only on eviction candidates (a rare path), buys the
          -- guarantee that we never delete something whose access time moved after we
          -- looked. If it moved, the entry is refreshed and KEPT, and the sweep
          -- continues to the next-oldest. [TRIMFIX] The kept entries are counted: when a
          -- sweep ends above the low mark with any kept, 'sweep' runs again over their
          -- refreshed times (one sweep alone does NOT reach the low mark on a lagging
          -- index; the old comment here claimed it did).
          tNow <- tryAccessTime p
          if tNow > tIdx
            then pure (ci { ciMap = Map.insert p (sz, tNow) (ciMap ci) }, VKept)
            else do
              r <- try (SF.remove p) :: IO (Either SomeException ())
              case r of
                -- A file we could not delete is dropped from the INDEX anyway. Leaving
                -- it in would make it a permanent eviction candidate, re-sorted and
                -- re-attempted on every sweep, with its bytes counted forever against a
                -- cap it can never satisfy.
                -- [DISKCAP-SCOPE 2026-11-25] Its bytes leave the TOTAL with it, so the total is
                -- always the sum of the index. Before, the entry left and the bytes stayed: a
                -- later rewrite of the path added its full size again, and a file already gone
                -- (SF.remove throws on a missing file) stayed counted until the next start. A
                -- file still on disk is now uncounted until the next walk; 'dcsDelFail' counts it.
                Left _  -> do
                  atomicModifyIORef' (dcsDelFail st) (\x -> (x + 1, ()))
                  pure ( ci { ciMap   = Map.delete p (ciMap ci)
                            , ciTotal = ciTotal ci - sz }
                       , VFail )
                Right _ -> do
                  let ci1 = ci { ciMap   = Map.delete p (ciMap ci)
                               , ciTotal = ciTotal ci - sz }
                  -- [F22] the j2c is gone, so its INDEXED marker goes now. The j2c goes FIRST: a crash between the
                  -- two leaves an orphan marker (harmless: TC reads a marker only when its j2c exists), never
                  -- an unmarked prefix. A failed j2c delete (Left, above) leaves the marker alone.
                  (ci2, nM, bM) <- if rule /= SweepPreF22 && ".j2c" `isSuffixOf` p
                                     then dropMarkerOf ci1 p
                                     else pure (ci1, 0, 0)
                  pure (ci2, VDel (1 + nM) (sz + bM))

    -- [F22] lane-HPFEED 2026-11-29. Delete a deleted j2c's marker ONLY when the index holds it, and drop its entry.
    -- Only the startup walk indexes markers, so an indexed marker is a walk-time one = old by construction. An
    -- UNINDEXED marker is left alone (Envy READ of 9a3b971cf, paper 22.16): it may be a writer's NEW marker, written
    -- FIRST (TEX-WB: marker -> admit -> tmp write -> rename) while this uuid's OLD cold j2c is still at the path;
    -- deleting it by path would land the new prefix UNMARKED. An unindexed orphan marker is harmless (TC reads a
    -- marker only when its j2c exists). Count and bytes go to the deleted totals only for a removed marker. A failed
    -- delete counts in dcsDelFail and drops the entry like any failed delete above.
    dropMarkerOf :: CapIndex -> FilePath -> IO (CapIndex, Int, Int64)
    dropMarkerOf ciJ j = do
      let m = j ++ ".partial"
      case Map.lookup m (ciMap ciJ) of
        Just (msz, _) -> do
          r <- try (SF.removeIfExists m) :: IO (Either SomeException ())
          either (const (atomicModifyIORef' (dcsDelFail st) (\x -> (x + 1, ())))) (const (pure ())) r
          pure ( ciJ { ciMap = Map.delete m (ciMap ciJ), ciTotal = ciTotal ciJ - msz }
               , either (const 0) (const 1) r
               , either (const 0) (const msz) r )
        Nothing
          | rule == SweepF22ByPath -> do   -- the R NEG arm only: 9a3b971cf's by-path delete
              r <- try (SF.removeIfExists m) :: IO (Either SomeException ())
              either (const (atomicModifyIORef' (dcsDelFail st) (\x -> (x + 1, ())))) (const (pure ())) r
              pure (ciJ, 0, 0)
          | otherwise -> pure (ciJ, 0, 0)

-- | [F22] lane-HPFEED 2026-11-29. The j2c that a texture's @<uuid>.j2c.partial@ marker belongs to
-- (TC texPartialMarkerPath = the j2c path ++ ".partial"); 'Nothing' for any other file.
partialMarkerTarget :: FilePath -> Maybe FilePath
partialMarkerTarget p
  | ".j2c.partial" `isSuffixOf` p = Just (take (length p - length ".partial") p)
  | otherwise                     = Nothing

-- | TEST HOOK (disk-cap-trim-selftest): run the real eviction sweep over an INJECTED index
-- with a given sweep bound and low mark. @maxPasses = 1@ is the pre-TRIMFIX behaviour (the
-- selftest's negative arm). Returns @(bytes left in the index, files left, files deleted)@.
evictDownForTest :: Int -> Int64 -> [(FilePath, (Int64, UTCTime))] -> IO (Int64, Int, Int)
evictDownForTest maxPasses lowBytes entries = do
  let m  = Map.fromList entries
      ci = CapIndex m (sum (map (fst . snd) entries))
  idx <- newMVar ci
  -- free-disk guard OFF (reserve 0): this hook tests the sweep alone, against the fixed low mark.
  st  <- mkState idx "" (lowBytes + 1) lowBytes (Just 0) (\_ -> pure Nothing) 0 0 0
  -- [TRIM-OFFLOCK] the trim takes the index itself (per victim), under 'sweepLock'; read the result back.
  _   <- withMVar sweepLock (\_ -> evictDownStWith SweepF22 noStepHook maxPasses st)
  ci' <- readMVar idx
  n   <- readIORef (dcsEvictN st)
  pure (ciTotal ci', Map.size (ciMap ci'), n)

-- | TEST HOOK (disk-cap-trim-selftest, [F22] lane-HPFEED 2026-11-29): the real sweep ('evictMaxPasses' sweeps)
-- over an INJECTED index of real files, under a chosen 'SweepRule' (SweepPreF22 / SweepF22ByPath = NEG arms only). Returns the
-- index keys left and the files deleted (dcsEvictN), plus dcsDelFail. The selftest reads the DISK itself.
evictDownRuleForTest :: SweepRule -> Int64 -> [(FilePath, (Int64, UTCTime))] -> IO ([FilePath], Int, Int)
evictDownRuleForTest rule lowBytes entries = do
  let m  = Map.fromList entries
      ci = CapIndex m (sum (map (fst . snd) entries))
  idx <- newMVar ci
  -- free-disk guard OFF (reserve 0), as 'evictDownForTest'.
  st  <- mkState idx "" (lowBytes + 1) lowBytes (Just 0) (\_ -> pure Nothing) 0 0 0
  _   <- withMVar sweepLock (\_ -> evictDownStWith rule noStepHook evictMaxPasses st)   -- [TRIM-OFFLOCK]
  ci' <- readMVar idx
  n   <- readIORef (dcsEvictN st)
  nf  <- readIORef (dcsDelFail st)
  pure (Map.keys (ciMap ci'), n, nf)

-- | TEST HOOK (disk-cap-trim-selftest, [TRIM-OFFLOCK] lane-HPFEED 2026-11-30): the production note path with a chosen
-- 'SweepRule' (NEG arms = selftest only) and a 'StepHook' (pause / time the trim). Production = 'noteCacheWriteSt'.
noteCacheWriteRuleForTest :: SweepRule -> StepHook -> DiskCapState -> FilePath -> Int64 -> IO ()
noteCacheWriteRuleForTest = noteCacheWriteWith

-- | TEST HOOK ([TRIM-OFFLOCK]): one trim of the state's own index under 'sweepLock' (a BLOCKING take, as the startup
-- trim), with a chosen rule, step hook and pass bound. Returns the index total after it.
evictDownStForTest :: SweepRule -> StepHook -> Int -> DiskCapState -> IO Int64
evictDownStForTest rule hook maxPasses st = withMVar sweepLock (\_ -> evictDownStWith rule hook maxPasses st)

-- | [DISKCAP-SCOPE 2026-11-25] The engine's own disk caches under the cache root. Each has its own cap and
-- evictor, and none of their writes reaches 'noteCacheWrite': @textures_bc7@ (engine/tam_bc7_cache.cpp kRoot)
-- and @ladders@ (engine/ladder_pool.cpp cacheDir, the default; an env-moved ladder dir is not known here).
-- Walking them counted them at a warm start and never in-session (a cold start never counted them), and the
-- startup trim deleted their files behind the engine's own index. Every other tree under the root is written
-- by Haskell and stays walked.
engineTrees :: [FilePath]
engineTrees = ["textures_bc7", "ladders"]

-- | [DISKCAP-SCOPE] The ONE key form of the index: the writers' own relative spelling, separators
-- normalised. The walk, a write, a hit and a failed-write drop all key through this, so the entry a walk
-- found is the one a later hit refreshes and a rewrite replaces.
cacheKey :: FilePath -> FilePath
cacheKey = normalise

-- | The index walk: every file under @root@ except the @excluded@ top-level trees, keyed by 'cacheKey'.
-- 'newDiskCapState' runs it with 'engineTrees'. TEST HOOK too: @[]@ = the scope before 2026-11-25.
indexWalkWith :: [FilePath] -> FilePath -> IO [(FilePath, (Int64, UTCTime))]
indexWalkWith excluded root = map (\(p, e) -> (cacheKey p, e)) <$> walkCache excluded root

-- | TEST HOOK (disk-cap-trim-selftest): the index entry for a path, looked up by 'cacheKey'.
entryForTest :: DiskCapState -> FilePath -> IO (Maybe (Int64, UTCTime))
entryForTest st p = Map.lookup (cacheKey p) . ciMap <$> readMVar (dcsIndex st)

-- | Recursive walk collecting @(path, (size, atime))@.
--
-- Errors on individual entries are skipped rather than fatal: a cache directory is
-- untrusted input (files can vanish between listing and stat, and antivirus can hold
-- locks), and a startup crash over one unreadable cache file would be absurd.
-- ⚠ CYCLE-SAFE (2026-08-01, defect found by BoxName's code-walk on the shipped version).
--
-- 'doesDirectoryExist' FOLLOWS reparse points, so the original walk recursed through
-- junctions and symlinks with no visited-set. TWO failure modes, and the second is the
-- quieter one:
--
--   1. A cycle (a junction under @cache\/@ pointing at an ancestor) recurses forever —
--      at startup, on a default-ON path, on a background thread where it would spin and
--      consume memory rather than crash cleanly. This box is exactly the shape that
--      invites it: the cache lives under a @dist-newstyle@ that is ITSELF a junction.
--   2. Even with NO cycle, a junction reaching the same tree by a second path
--      double-counts those bytes. The total then overstates the disk, and the cap
--      over-evicts to satisfy a number that was never real — a wrong answer with no
--      symptom, which is worse than the hang.
--
-- ⇒ Dedupe on the CANONICALISED directory path, which is what the resolution already
-- does for the root. Canonicalisation is one syscall per DIRECTORY (34 of them here:
-- two trees x 16 hex subdirs, plus the roots), not per file, so the cost is noise
-- against a walk that stats 159k files.
walkCache :: [FilePath] -> FilePath -> IO [(FilePath, Entry)]
walkCache excluded root = do
  ok <- doesDirectoryExist root
  if not ok then pure [] else do
    seen <- newIORef Set.empty
    go seen root
  where
    -- [DISKCAP-SCOPE] an excluded top-level tree ('engineTrees' in the shipped walk) is not entered.
    go _ dir
      | any (equalFilePath dir . (root </>)) excluded = pure []
    go seen dir = do
      mc <- try (canonicalizePath dir) :: IO (Either SomeException FilePath)
      case mc of
        Left _     -> pure []
        Right cdir -> do
          dup <- atomicModifyIORef' seen $ \s ->
                   if Set.member cdir s then (s, True) else (Set.insert cdir s, False)
          if dup
            then do
              -- Loud, because a cache containing a link back into itself is a
              -- deployment fact worth knowing, not a condition to absorb silently.
              putStrLn $ "[DISKCAP] skipping already-visited directory (junction or "
                      ++ "symlink loop): " ++ maskUserPath dir ++ " -> " ++ maskUserPath cdir
              hFlush stdout
              pure []
            else walkOne seen dir

    walkOne seen dir
      | fastWalkOn = do
          -- FAST WALK (owner bug #2, 2026-09-29): one FindFirstFileExW enumeration per
          -- directory; size and last-access come WITH the listing (see 'listDirInfo').
          r <- try (listDirInfo dir) :: IO (Either SomeException [(FilePath, Bool, Int64, UTCTime)])
          case r of
            Left _     -> pure []
            Right ents -> do
              nested <- forM ents $ \(n, isDir, sz, at) -> do
                let p = dir </> n
                if isDir then go seen p else pure [(p, (sz, at))]
              pure (concat nested)
      | otherwise = do
          r <- try (listDirectory dir) :: IO (Either SomeException [FilePath])
          case r of
            Left _      -> pure []
            Right names -> do
              nested <- forM names $ \n -> do
                let p = dir </> n
                isDir <- doesDirectoryExist p
                if isDir
                  then go seen p
                  else do
                    e <- try (do s <- getFileSize p
                                 a <- getAccessTime p
                                 pure (p, (fromIntegral s :: Int64, a)))
                           :: IO (Either SomeException (FilePath, Entry))
                    pure (either (const []) (: []) e)
              pure (concat nested)

-- | FAST WALK switch. Default ON; OPENGIRL_DISKCAP_FASTWALK=0 restores the legacy
-- per-file stat walk (also the oracle's reference arm). Non-Windows builds always use
-- the legacy walk.
--
-- WHY (owner bug #2, 2026-09-29, lane B): the legacy walk paid three syscalls per file
-- (doesDirectoryExist, getFileSize, getAccessTime). Measured on BoxName with the same two
-- walks side by side (walkstarve/fastwalk.hs): 107,520 files 25.0 s -> 0.24 s; the live
-- 8k-file cache 1.69 s -> 0.037 s. On BoxName the owner's 108k-file cache took 33-39 s
-- per launch, all of it disk thrash competing with the cold load.
--
-- ORACLE (same program): identical path set and sizes on both trees. Last-access times
-- are identical on the synthetic tree; on the live cache 2,433 of 8,224 differ, ALL of them
-- older in the listing (0 newer), because NTFS refreshes the directory entry's copy lazily
-- -- so the listed time can only lag the file's real one. That is the safe direction for this cap: a lagging index time can only
-- make a file an eviction CANDIDATE sooner, and 'evictDown' re-reads the real atime at the
-- moment of deletion and KEEPS any file whose atime moved (the RE-CHECK there). NEGCTL (one
-- entry dropped) fires on both trees. Cycle safety and junction dedupe are unchanged:
-- every directory, junction or not, still goes through the canonicalised visited-set.
{-# NOINLINE fastWalkOn #-}
fastWalkOn :: Bool
fastWalkOn = unsafePerformIO $ do
  e <- lookupEnv "OPENGIRL_DISKCAP_FASTWALK"
  pure (isWindowsBuild && e `notElem` [Just "0", Just "off", Just "false"])

#if defined(mingw32_HOST_OS)
isWindowsBuild :: Bool
isWindowsBuild = True

-- SAFE calls: no capability is held across the directory I/O.
foreign import ccall safe "windows.h FindFirstFileExW"
  c_FindFirstFileExW :: CWString -> CInt -> Ptr () -> CInt -> Ptr () -> Word32 -> IO (Ptr ())
foreign import ccall safe "windows.h FindNextFileW"
  c_FindNextFileW :: Ptr () -> Ptr () -> IO CInt
foreign import ccall unsafe "windows.h FindClose"
  c_FindClose :: Ptr () -> IO CInt

-- | (name, isDirectory, size, last-access) for every entry of one directory, "." and
-- ".." excluded. WIN32_FIND_DATAW (x64): attributes @0, ftLastAccessTime @12,
-- nFileSizeHigh @28, nFileSizeLow @32, cFileName @44, 592 bytes in all. A directory is
-- FILE_ATTRIBUTE_DIRECTORY, which a directory junction also carries, so junctions still
-- reach 'go' and its canonical dedupe exactly as 'doesDirectoryExist' routed them before.
listDirInfo :: FilePath -> IO [(FilePath, Bool, Int64, UTCTime)]
listDirInfo dir =
  allocaBytes 592 $ \fd ->
  withCWString (dir </> "*") $ \pat -> do
    h <- c_FindFirstFileExW pat 1 {- FindExInfoBasic -} fd 0 {- FindExSearchNameMatch -}
                            nullPtr 2 {- FIND_FIRST_EX_LARGE_FETCH -}
    if h == intPtrToPtr (-1) then pure [] else do
      let one = do
            attr <- peekByteOff fd 0  :: IO Word32
            atLo <- peekByteOff fd 12 :: IO Word32
            atHi <- peekByteOff fd 16 :: IO Word32
            szHi <- peekByteOff fd 28 :: IO Word32
            szLo <- peekByteOff fd 32 :: IO Word32
            name <- peekCWString (fd `plusPtr` 44)
            let ft = (fromIntegral atHi `shiftL` 32) .|. fromIntegral atLo :: Word64
                sz = (fromIntegral szHi `shiftL` 32) .|. fromIntegral szLo :: Int64
            pure (name, attr .&. 0x10 /= 0, sz, SF.fileTimeToUTC ft)   -- [F7a] moved to SafeFile (one copy)
          loop acc = do
            e@(n, _, _, _) <- one
            let acc' = if n == "." || n == ".." then acc else e : acc
            more <- c_FindNextFileW h fd
            if more /= 0 then loop acc' else pure (reverse acc')
      r <- loop [] `onException` c_FindClose h
      _ <- c_FindClose h
      pure r
-- [F7a] lane-HPFEED 2026-11-29: fileTimeToUTC (FILETIME -> UTCTime, exactly as getAccessTime converts; the fast-walk
-- oracle compared them for exact equality) moved to Viewer.SafeFile, unchanged, for SF.getAccessTime.
#else
isWindowsBuild :: Bool
isWindowsBuild = False

listDirInfo :: FilePath -> IO [(FilePath, Bool, Int64, UTCTime)]
listDirInfo _ = pure []
#endif

-- | Access time of a file, falling back to a minimum timestamp on error.
--
-- A file whose atime cannot be read sorts as OLDEST, so it is evicted first. That is
-- the safe direction: treating it as newest would pin unreadable entries in the cache
-- permanently, which is how a cap develops a growing floor it can never reclaim.
--
-- [F7a] lane-HPFEED 2026-11-29: SF.getAccessTime (one SAFE GetFileAttributesExW), not directory's
-- getAccessTime (an UNSAFE CreateFileW, the FRZFIX class above). It runs per victim with dcsIndex held, so
-- under a held volume the unsafe call held the capability: a GC sync waited on it and every thread stalled,
-- hs-render too. Same value (the record's atime, NOT the listing's lagging copy; disk-cap-trim-selftest F7a).
-- OPENGIRL_SAFEFILE=0 restores the old call. 'Nothing' or an exception = 'epochish', as before.
tryAccessTime :: FilePath -> IO UTCTime
tryAccessTime p = do
  r <- try (SF.getAccessTime p) :: IO (Either SomeException (Maybe UTCTime))
  pure (either (const epochish) (fromMaybe epochish) r)

-- | Sorts before any real timestamp.
epochish :: UTCTime
epochish = UTCTime (fromGregorian 1970 1 1) 0

showGB :: Int64 -> String
showGB b =
  let gb = fromIntegral b / (1024 * 1024 * 1024) :: Double
  in show (fromIntegral (round (gb * 100) :: Int) / 100 :: Double) ++ "GB"

-- | Wall-clock elapsed milliseconds. Monotonic, and wall rather than CPU because the
-- walk is I/O bound -- CPU time would report a fraction of the real cost and make a
-- slow startup scan look free.
timed :: IO a -> IO (a, Int)
timed act = do
  t0 <- getMonotonicTime
  a  <- act
  t1 <- getMonotonicTime
  pure (a, round ((t1 - t0) * 1000))
