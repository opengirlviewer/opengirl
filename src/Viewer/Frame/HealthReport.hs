{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Viewer.Frame.HealthReport — [HEALTH] v1, the performance-regression tripwire.
--
-- yeuph mandate (2026-07-12, "gains get silently lost" class): correctness
-- oracles scream, performance oracles don't exist. A default-ON feature (per
-- the FEATURES-SHIP-DEFAULT-ON hard rule) that prints one compact settled-state
-- vital-signs line every ~600 frames AND fires a LOUD tripwire when a load-
-- bearing cache silently regresses below a banked floor.
--
-- Sibling to the [LAUNCH-MANIFEST] env-drift idea (2026-07-03): the manifest
-- catches "which env vars / binaries did this run use"; [HEALTH] catches "did a
-- default that USED to work quietly stop working" (tonight: drawCache hit%
-- silently 5% instead of ~50%, resolveCache 0%, rediscovered days later as
-- archaeology). Both make a silent regression a VISIBLE, greppable line.
--
-- == What it prints
--
-- Every 'healthWindow' frames past cold-load, one line:
--
-- > [HEALTH] f=3600 win=600 drawCacheHit=52% resolveCacheHit=88% workerMs~14.2 age~1.0 feat=[skMt:1 g2:1 w2:1 csB:1 palPW:1 gsk:1 dbuf:1 r2v2:1 anim:1]
--
-- and, when a settled window reads BELOW a banked floor, EVERY window:
--
-- > [HEALTH] *** REGRESSION TRIPWIRE: drawCacheHit 5% < floor 40% ***
--
-- The tripwire class of line is deliberately loud + repeated (not once) so a
-- leg-grep or an owner scanning stdout cannot miss it.
--
-- == Honest / no-false-alarm design
--
--   * Counting is always-on but near-zero cost (a handful of IORef bumps/frame).
--   * The report + tripwire only evaluate on SETTLED windows (frame > 'settleFrame',
--     default 2000) — cold-load's naturally-low hit rates never trip it.
--   * Floors live in a TRACKED file 'perf_baselines.txt' read once at boot, so
--     tuning a floor is a visible commit, not code archaeology.
--
-- No forkIO, no palette work, no crashPhasePtr touch — pure counting + logging
-- on the calling (render) thread.
module Viewer.Frame.HealthReport
  ( -- * Window config
    healthWindow
  , settleFrame
    -- * Counter bumps (called from the per-frame path)
  , bumpDrawCache
  , bumpDrawCacheMask
  , bumpResolveCache
  , accWorker
    -- * Gate-bit legend (draw-cache fire mask)
  , gateBitNames
    -- * Feature map (default-ON load-bearing flags LIVE this session)
  , featureMap
    -- * Floors
  , HealthFloors(..)
  , readHealthFloors
    -- * The report + tripwire
  , runHealthReport
  ) where

import Data.IORef
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Control.Exception (try, SomeException)
import Control.Monad (when, forM_)
import Text.Printf (printf)
import Data.Char (isSpace)
import Data.Bits (testBit, popCount, clearBit)
import Data.Word (Word32)
import Data.List (sortBy)
import Data.Ord (comparing, Down(..))
import Data.Array.IO (IOUArray, newArray, readArray, writeArray, getElems)

-- The load-bearing default-ON feature flags, imported so featureMap reads the
-- EXACT read-once CAFs the frame path uses (single source of truth — no drift
-- between what runs and what [HEALTH] reports).
import Viewer.MeshCache (gpuSkinSplitEnabled)
import qualified Viewer.SceneDoubleBuffer as SDB
import qualified Viewer.Frame.DrawLoopBody as DLB
import qualified Viewer.Skinning.AnimUnitShadow as AUS

-- | Report cadence (frames). ~600 = ~10s at 60fps / ~1min at 10fps @ crowd.
healthWindow :: Int
healthWindow = 600
{-# INLINE healthWindow #-}

-- | Frames of cold-load to skip before the report/tripwire evaluates. Below
-- this the caches are legitimately cold (streaming meshes/textures, TP resume),
-- so a low hit rate is EXPECTED and must not trip the wire.
-- 2026-07-13 BLIND-SPOT FIX (recon surprise #2): at 2000 the first EVALUATED
-- window ended at frame 2600 — beyond standard ~600s crash-chained legs at crowd
-- fps, so the tripwire NEVER evaluated on the very legs it exists to guard (both
-- midbase legs sat below floor printing "cold-load, tripwire held" to the end).
-- [SETTLED] fires ~frame 900 at the reference venue; 1200 is safely past cold-load
-- and the first evaluated window ends at 1800 — inside every standard leg.
settleFrame :: Int
settleFrame = 1200
{-# INLINE settleFrame #-}

-- ---------------------------------------------------------------------------
-- Window counters (always-on, near-zero cost). Reset each report.
-- ---------------------------------------------------------------------------

{-# NOINLINE drawCacheHitRef #-}
drawCacheHitRef :: IORef Int
drawCacheHitRef = unsafePerformIO (newIORef 0)

{-# NOINLINE drawCacheMissRef #-}
drawCacheMissRef :: IORef Int
drawCacheMissRef = unsafePerformIO (newIORef 0)

{-# NOINLINE resolveHitRef #-}
resolveHitRef :: IORef Int
resolveHitRef = unsafePerformIO (newIORef 0)

{-# NOINLINE resolveMissRef #-}
resolveMissRef :: IORef Int
resolveMissRef = unsafePerformIO (newIORef 0)

-- workerMs + bundleAge accumulate as (sumMs, sumAge, count) so we report a
-- window mean.
{-# NOINLINE workerAccRef #-}
workerAccRef :: IORef (Double, Double, Int)
workerAccRef = unsafePerformIO (newIORef (0, 0, 0))

-- | Charge one draw-cache-gate outcome (the exact 'drawCacheHit' gate — THE
-- metric that read silently 5% tonight).
bumpDrawCache :: Bool -> IO ()
bumpDrawCache hit
  | hit       = modifyIORef' drawCacheHitRef  (+1)
  | otherwise = modifyIORef' drawCacheMissRef (+1)
{-# INLINE bumpDrawCache #-}

-- ---------------------------------------------------------------------------
-- Miss ATTRIBUTION (2026-08-06, [DCHIT0] lane) — why a 0% window is 0%.
--
-- The tripwire could say "drawCacheHit 0%" but nothing said WHY: the only
-- attribution ([FBBUILD-WHY], OpenGirl.hs) was opt-in behind OPENGIRL_CACHE_DIAG
-- and so was DARK on every real session. On 2026-08-06 that gap cost a
-- misfiled "standing regression": the shakedown's 0% windows were read as a
-- frozen cache when they were (a) the avatarMoving BYPASS (by design since
-- 2026-03-22) and (b) an EMPTY scene during the zombie window — two different,
-- benign-to-explain causes. Per the project rule that a validity rule which
-- only lives in a report will not be read, the attribution now lives in the
-- harness: always-on, and printed on the same line as the number it explains.
--
-- Two accumulators per gate bit:
--
--   * ANY  — the bit was set on a miss frame (bits overlap; sums exceed misses)
--   * SOLE — the bit was the ONLY set bit, i.e. removing this ONE gate term
--            would have converted that frame to a HIT.
--
-- SOLE is the decisive number. ANY tells you a term is implicated; only SOLE
-- tells you what a fix would actually recover, so a gate term with a big ANY
-- and a zero SOLE is never worth touching.
-- ---------------------------------------------------------------------------

-- | Bit legend of the draw-cache fire mask, LSB first. Must stay in the exact
-- order the mask is built at the gate (app/OpenGirl.hs, @drawCacheFireMask@).
gateBitNames :: [String]
gateBitNames =
  [ "upload", "standIn", "mouseLk", "visFP", "noDraws", "mod31", "resync"
  , "avMove", "postTP", "evictDelta", "evictCap", "nrReady", "pendReady"
  , "matEvent", "texAnim", "bit15", "skinPair" ]

nGateBits :: Int
nGateBits = length gateBitNames

-- | Index of the @noDraws@ bit — the VACUOUS marker. A window whose misses are
-- dominated by it has no cached draws to hit in the first place (dead/empty
-- scene), so its \"0%\" is arithmetic, not a regression.
noDrawsBit :: Int
noDrawsBit = 4

-- | 0..n-1 = ANY counts, n..2n-1 = SOLE counts. Reset every report window.
{-# NOINLINE missAttrArr #-}
missAttrArr :: IOUArray Int Int
missAttrArr = unsafePerformIO (newArray (0, 2 * nGateBits - 1) 0)

-- | Charge the FULL fire mask of one draw-cache decision. Inert on a hit
-- (mask 0); on a miss, ~13 branch-and-maybe-bump — negligible per frame, and
-- unconditional so a 0% window can never again be unexplained.
bumpDrawCacheMask :: Word32 -> IO ()
bumpDrawCacheMask m
  | m == 0    = pure ()
  | otherwise = do
      -- CANONICALISE before the sole-cause test. 'resyncEveryN' DEFAULTS TO 31,
      -- so the mod31 bit and the resync bit are the SAME predicate and fire on
      -- the same frames. Left raw, those frames carry popCount 2 and would be
      -- charged to NOTHING -- which would make a perfectly healthy ~96.8% window
      -- (its only miss cause IS the mod-31 refresh) report "sole: none" and hide
      -- the one control that proves the counter works. Collapse the redundant
      -- pair to its mod31 representative for SOLE; ANY still counts both.
      let soleM = if testBit m 5 && testBit m 6 then clearBit m 6 else m
          sole  = popCount soleM == 1
      forM_ [0 .. nGateBits - 1] $ \i -> do
        when (testBit m i) $ do
          v <- readArray missAttrArr i
          writeArray missAttrArr i (v + 1)
        when (sole && testBit soleM i) $ do
          s <- readArray missAttrArr (nGateBits + i)
          writeArray missAttrArr (nGateBits + i) (s + 1)
{-# INLINE bumpDrawCacheMask #-}

-- | Charge one resolve-transform cache outcome (SceneResolve transformCacheHit).
bumpResolveCache :: Bool -> IO ()
bumpResolveCache hit
  | hit       = modifyIORef' resolveHitRef  (+1)
  | otherwise = modifyIORef' resolveMissRef (+1)
{-# INLINE bumpResolveCache #-}

-- | Accumulate this frame's worker build time (ms) + bundle age (frames).
accWorker :: Double -> Int -> IO ()
accWorker !ms !age = modifyIORef' workerAccRef
  (\(s, a, n) -> (s + ms, a + fromIntegral age, n + 1))
{-# INLINE accWorker #-}

-- ---------------------------------------------------------------------------
-- Feature map — the load-bearing defaults actually LIVE this session.
-- ---------------------------------------------------------------------------

-- | Read-once bitmap of the load-bearing default-ON perf features. Built from
-- the same CAFs the frame path branches on, so it reports GROUND TRUTH — if a
-- feature silently defaulted off (env drift, a bad pull), the bit reads 0 here.
--
-- Legend: skMt=palette-solve MT · g2=readiness-sig gate · w2=scene worker#2 ·
-- csB=cull-sort bucket · rdyI=worker ready-incr · palPW=palette-prep worker ·
-- gsk=GPU skin split · jlk=[JLKILL] boxed-jointLookup gating.
-- (dbuf/r2v2/anim are runtime-scope locals in OpenGirl and are appended by the
-- caller; keep this set to the CAF-readable flags.)
featureMap :: String
featureMap = "feat=[" ++ unwords (map one bits) ++ "]"
  where
    one (nm, b) = nm ++ ":" ++ (if b then "1" else "0")
    bits =
      [ ("skMt",  AUS.palSolveMtEnabled)
      , ("g2",    DLB.readySigGateEnabled)
      , ("w2",    SDB.worker2Enabled)
      , ("csB",   SDB.cullSortBucketEnabled)
      , ("rdyI",  SDB.workerReadyIncrEnabled)
      , ("palPW", DLB.palPrepWorkerEnabled)
      , ("gsk",   gpuSkinSplitEnabled)
      , ("jlk",   SDB.jlKillEnabled)
      ]
{-# INLINE featureMap #-}

-- ---------------------------------------------------------------------------
-- Floors — banked in a TRACKED file so tuning is a visible commit.
-- ---------------------------------------------------------------------------

data HealthFloors = HealthFloors
  { hfDrawCacheHit :: !Double   -- fraction 0..1
  , hfResolveHit   :: !Double
  } deriving (Show)

-- | v1 honest defaults (used if the file is missing/unreadable). Tonight's
-- broken build read ~0.05 / 0.00, so these floors FIRE the tripwire on it.
defaultFloors :: HealthFloors
defaultFloors = HealthFloors { hfDrawCacheHit = 0.40, hfResolveHit = 0.30 }

-- | Read @perf_baselines.txt@ (tracked, repo root next to the perf CSVs).
-- Format: one @metric floor@ per line; @#@ comments + blanks ignored.
-- Unknown metrics ignored; missing metrics keep the default. Missing/unreadable
-- file => defaults (loud one-liner so the boot log shows what floors are live).
readHealthFloors :: FilePath -> IO HealthFloors
readHealthFloors path = do
  r <- try (readFile path) :: IO (Either SomeException String)
  case r of
    Left _  -> do
      putStrLn $ "[HEALTH] floors file not found (" ++ path
        ++ ") — using v1 defaults drawCacheHit=0.40 resolveCacheHit=0.30"
      hFlush stdout
      pure defaultFloors
    Right s -> do
      let f = foldl apply defaultFloors (map words (filter useful (lines s)))
          useful l = case dropWhile isSpace l of
                       ('#':_) -> False
                       []      -> False
                       _       -> True
          apply acc [k, v] = case reads v of
            [(d, _)] -> case k of
              "drawCacheHit"    -> acc { hfDrawCacheHit = d }
              "resolveCacheHit" -> acc { hfResolveHit = d }
              _                 -> acc
            _ -> acc
          apply acc _ = acc
      putStrLn $ "[HEALTH] floors loaded from " ++ path
        ++ ": drawCacheHit=" ++ show (hfDrawCacheHit f)
        ++ " resolveCacheHit=" ++ show (hfResolveHit f)
      hFlush stdout
      pure f

-- ---------------------------------------------------------------------------
-- The report + tripwire.
-- ---------------------------------------------------------------------------

pct :: Int -> Int -> Int
pct hit miss = let tot = hit + miss in if tot == 0 then 0 else hit * 100 `div` tot

-- | Emit the [HEALTH] line for this window and (on a settled window below floor)
-- the LOUD repeated tripwire, then reset the window counters. Call once per
-- frame; it self-gates on the window cadence, so it is inert on non-report
-- frames (one cheap @mod@). @extraFeat@ is the caller-appended runtime-scope
-- feature bits (dbuf/r2v2/anim) spliced into the feat= list.
runHealthReport :: HealthFloors -> Int -> String -> IO ()
runHealthReport floors frameCount extraFeat =
  when (frameCount > 0 && frameCount `mod` healthWindow == 0) $ do
    dcH <- readIORef drawCacheHitRef
    dcM <- readIORef drawCacheMissRef
    rH  <- readIORef resolveHitRef
    rM  <- readIORef resolveMissRef
    (wS, aS, wN) <- readIORef workerAccRef
    let dcPct = pct dcH dcM
        rPct  = pct rH rM
        wMean = if wN == 0 then 0 else wS / fromIntegral wN
        aMean = if wN == 0 then 0 else aS / fromIntegral wN
        -- splice the runtime-scope bits into the CAF feature map
        featStr = case extraFeat of
                    "" -> featureMap
                    _  -> init featureMap ++ " " ++ extraFeat ++ "]"
        settled = frameCount > settleFrame
    -- n= is load-bearing: 'pct' returns 0 for BOTH "every sample missed" and
    -- "the counter observed NOTHING", and the tripwire is suppressed in the
    -- second case — so a bare "0%" could not be told apart from a blind
    -- counter. Print the sample count so it always can be.
    putStrLn $ printf
      "[HEALTH] f=%d win=%d drawCacheHit=%d%% n=%d resolveCacheHit=%d%% workerMs~%.1f age~%.1f %s%s"
      frameCount healthWindow dcPct (dcH + dcM) rPct wMean aMean featStr
      (if settled then "" else " (cold-load, tripwire held)" :: String)
    -- Miss attribution: always-on, printed next to the number it explains.
    attrs <- getElems missAttrArr
    let anyC    = take nGateBits attrs
        soleC   = drop nGateBits attrs
        nz xs   = sortBy (comparing (Down . snd))
                    [ (nm, c) | (nm, c) <- zip gateBitNames xs, c > 0 ]
        render  = unwords . map (\(nm, c) -> nm ++ "=" ++ show c)
        -- VACUOUS: no cached draws existed to hit. Arithmetic, not a regression.
        vacuous = dcM > 0 && (anyC !! noDrawsBit) * 10 >= dcM * 9
        topSole = case nz soleC of { ((nm, _):_) -> nm ; [] -> "mixed" }
    when (dcM > 0) $
      putStrLn $ "[HEALTH-MISS] f=" ++ show frameCount ++ " miss=" ++ show dcM
        ++ " | sole: " ++ (case nz soleC of { [] -> "none (every miss had >1 gate set)" ; xs -> render xs })
        ++ " | any: " ++ render (nz anyC)
        ++ (if vacuous then "  [VACUOUS: no cached draws to hit]" else "")
    -- TRIPWIRE: only on a settled window, and LOUD + every window it stays low.
    when settled $ do
      let floorPctD = round (hfDrawCacheHit floors * 100) :: Int
          floorPctR = round (hfResolveHit   floors * 100) :: Int
      -- only judge a metric that actually observed samples this window
      when ((dcH + dcM) > 0 && dcPct < floorPctD) $
        putStrLn $ printf
          "[HEALTH] *** REGRESSION TRIPWIRE: drawCacheHit %d%% < floor %d%% (sole cause: %s)%s ***"
          dcPct floorPctD topSole
          (if vacuous then " -- VACUOUS, empty scene, NOT a cache regression" else "" :: String)
      when ((rH + rM) > 0 && rPct < floorPctR) $
        putStrLn $ printf
          "[HEALTH] *** REGRESSION TRIPWIRE: resolveCacheHit %d%% < floor %d%% ***"
          rPct floorPctR
    hFlush stdout
    -- reset window counters
    forM_ [drawCacheHitRef, drawCacheMissRef, resolveHitRef, resolveMissRef]
      (\ref -> writeIORef ref 0)
    writeIORef workerAccRef (0, 0, 0)
    forM_ [0 .. 2 * nGateBits - 1] (\i -> writeArray missAttrArr i 0)
