{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE BangPatterns #-}
-- | [BMAP] — the live bottleneck map (2026-08-05).
--
-- WHY: every number needed to say "what is this frame actually spending itself on"
-- already exists, but in three logs that nobody can join in real time —
-- [THREAD-LEDGER] (per-OS-thread CPU, engine-side), [RTSATTR] (per-phase CPU on
-- hs-render, Haskell-side) and [DBUF-BUILD] (per-stage wall on the scene worker).
-- Reading them meant post-hoc log archaeology, one window at a time, by hand. This
-- module joins them on the ledger's own window boundary and prints ONE ranked map,
-- so a storm names itself while it is happening.
--
-- THE HEADLINE NUMBER is core utilisation: process CPU over the window divided by
-- (cores x wall), printed against BOTH the logical (12) and physical (6) core
-- counts, plus the idle-core count that is the whole point of driving it up.
--
-- ── The merge, and why it does not double-count ────────────────────────────────
--
-- The ledger's per-thread CPU rows are the AUTHORITY for the total. Sub-rows
-- REDISTRIBUTE their parent's measured CPU; they never add to it. Three sources,
-- three disjoint parents:
--
--   * hs-render (one named ledger row, direct CPU) is REPLACED by its 16 [RTSATTR]
--     phases. The phases are retired-cycle counters on that same thread, so the
--     thread's measured CPU-ms is split by cycle share: sum(phases) == the row,
--     exactly, by construction. The thread itself is never also a row.
--
--   * the anonymous pool (every `tid-*` ledger row summed, direct CPU) is where the
--     scene double-buffer worker lives — a GHC green thread that migrates across
--     capability OS threads, which is exactly why the ledger cannot name it. Its
--     [DBUF-BUILD] stages claim a share of that pool; whatever is left becomes one
--     explicit `anon-other` row. The worker thread is never also a row.
--
--   * named engine threads are their own rows, GROUPED BY POOL (a trailing index is
--     stripped): eight j2c-decode threads at 3% each are invisible individually and
--     a 24% bottleneck together, and the ungrouped view was hiding that.
--
-- UNIT HONESTY, stated once and re-stated on the tile line every window: the ledger
-- rows and the phase split are thread CPU; the worker stages are WALL brackets. On
-- this workload they are close (the worker is CPU-burn, and [RTSATTR] measured
-- wall ~ CPU on every hs-render phase), but they are not the same quantity. So the
-- worker's wall claim is CLAMPED to the anonymous pool it is claiming from: it can
-- never inflate the process total, and if it ever exceeds the pool the line says so
-- with an explicit weight instead of silently rescaling reality.
--
-- Cost: one relaxed-atomic load + compare per frame (the FFI poll returns -1 with
-- nothing written until a window closes) plus, once per ~600 frames, a 5 KB copy and
-- some list arithmetic. It reuses counters that already tick; it adds no sampling.
--
-- Default ON (project rule); opt-OUT with @OPENGIRL_BMAP=0@. Cadence follows the
-- ledger's own window, so @OPENGIRL_THREAD_LEDGER_EVERY@ moves both together and
-- @OPENGIRL_THREAD_LEDGER=0@ silences both (no window, no map).
module Viewer.Frame.BottleneckMap
  ( bmapTick
  , bmapCoreUtil
  ) where

import Control.Monad (when, forM)
import Data.Bits ((.&.), shiftR, testBit)
import Data.Char (isDigit)
import Data.IORef
import Data.Int (Int64)
import Data.List (foldl', isPrefixOf, sortBy)
import Data.Ord (comparing, Down(..))
import Data.Word (Word32, Word64)
import Foreign.C.String (peekCAString)
import Foreign.C.Types (CChar, CInt(..))
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (peekElemOff)
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import qualified Data.Map.Strict as Map
import qualified Viewer.Frame.ThreadCpuAttr as TCA
import qualified Viewer.SceneDoubleBuffer as SDB
import qualified Viewer.Frame.SeMax as SeMax

-- ── Engine pull ────────────────────────────────────────────────────────────────

-- | See @renderer_c_api.h@. Returns -1 (nothing written) until a window newer than
-- @haveSeq@ has been printed — that -1 path is the per-frame cost of this module.
foreign import ccall unsafe "renderer_thread_ledger_rows"
  c_ledgerRows :: Word32 -> Ptr CChar -> Ptr Word32 -> CInt -> Ptr Word32 -> IO CInt

maxRows :: Int
maxRows = 128

nameStride :: Int
nameStride = 32

{-# NOINLINE g_names #-}
g_names :: Ptr CChar
g_names = unsafePerformIO $ do
  p <- mallocBytes (maxRows * nameStride)
  fillBytes (castPtr p :: Ptr CChar) 0 (maxRows * nameStride)
  pure p

{-# NOINLINE g_vals #-}
g_vals :: Ptr Word32
g_vals = unsafePerformIO $ do
  p <- mallocBytes (maxRows * 2 * 4)
  fillBytes (castPtr p :: Ptr CChar) 0 (maxRows * 2 * 4)
  pure p

{-# NOINLINE g_meta #-}
g_meta :: Ptr Word32
g_meta = unsafePerformIO $ do
  p <- mallocBytes (8 * 4)
  fillBytes (castPtr p :: Ptr CChar) 0 (8 * 4)
  pure p

-- ── Cross-window state (render-thread only) ────────────────────────────────────

-- | Last consumed ledger window sequence (0 = none yet).
{-# NOINLINE g_seenSeq #-}
g_seenSeq :: IORef Word32
g_seenSeq = unsafePerformIO (newIORef 0)

-- | Window bases for the two cumulative Haskell counter sets.
{-# NOINLINE g_phaseBase #-}
g_phaseBase :: IORef [Word64]
g_phaseBase = unsafePerformIO (newIORef [])

{-# NOINLINE g_stageBase #-}
g_stageBase :: IORef (Int64, [Int64])
g_stageBase = unsafePerformIO (newIORef (0, []))

-- | Previous window's ms/frame per row name — the trend markers' only input.
{-# NOINLINE g_prevRows #-}
g_prevRows :: IORef (Map.Map String Double)
g_prevRows = unsafePerformIO (newIORef Map.empty)

-- | Last computed core utilisation @(logicalPct, physicalPct, busyCores, logical,
-- physical)@ for the GUI. All zero until the first window closes.
{-# NOINLINE g_coreUtil #-}
g_coreUtil :: IORef (Double, Double, Double, Int, Int)
g_coreUtil = unsafePerformIO (newIORef (0, 0, 0, 0, 0))

{-# NOINLINE g_enabled #-}
g_enabled :: Bool
g_enabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_BMAP"
  pure (v /= Just "0")            -- default ON, opt-OUT only

-- | Core utilisation for the GUI: @(logicalPct, physicalPct, busyCores,
-- logicalCores, physicalCores)@ from the last closed window; all zero before that.
bmapCoreUtil :: IO (Double, Double, Double, Int, Int)
bmapCoreUtil = readIORef g_coreUtil

-- ── Row model ──────────────────────────────────────────────────────────────────

-- | One entry in the ranked map. @rSrc@ is the provenance tag printed with the row
-- so a reader never has to guess whether a number is CPU or wall:
-- @c@ = direct thread CPU, @p@ = CPU split of a thread by phase cycle share,
-- @w@ = wall bracket reconciled against a directly-measured CPU pool.
data BRow = BRow { rName :: !String, rMs :: !Double, rSrc :: !Char }

-- | Strip a trailing pool index so `j2c-decode-3` and `j2c-decode-7` rank as one
-- pool. Never returns the empty string (a purely numeric name keeps itself).
poolName :: String -> String
poolName s =
  let noDigits = reverse (dropWhile isDigit (reverse s))
      noSep    = reverse (dropWhile (\c -> c == '-' || c == '_') (reverse noDigits))
  in if null noSep then s else noSep

-- ── The tick ───────────────────────────────────────────────────────────────────

-- | Call once per frame on the render thread, after the frame's last [RTSATTR] mark.
-- Prints nothing until the engine closes a [THREAD-LEDGER] window.
bmapTick :: IO ()
bmapTick = when g_enabled $ do
  have <- readIORef g_seenSeq
  n    <- c_ledgerRows have g_names g_vals (fromIntegral maxRows) g_meta
  when (n > 0) (emit (fromIntegral n))

emit :: Int -> IO ()
emit nRows = do
  meta <- forM [0 .. 7] (peekElemOff g_meta)
  let [seqNo, rowsTotal, procCentiMs, wallCentiMs, nLogicalMeta, nPhysicalW, winFramesW, totMcyc]
        = map fromIntegral meta :: [Int]
  writeIORef g_seenSeq (fromIntegral seqNo)

  ledger <- forM [0 .. nRows - 1] $ \i -> do
    nm <- peekCAString (g_names `plusPtr` (i * nameStride))
    cm <- peekElemOff g_vals (i * 2)
    pure (nm, fromIntegral cm / 100.0 :: Double)     -- centi-ms -> ms

  -- Window deltas of the two cumulative Haskell counter sets. First window: the base
  -- is process start, which is within a frame or two of the ledger's own priming.
  phaseNow <- TCA.attrPhaseSnapshot
  phaseOld <- readIORef g_phaseBase
  writeIORef g_phaseBase phaseNow
  (bundlesNow, stageNow) <- SDB.workerStageSnapshot
  (bundlesOld, stageOld) <- readIORef g_stageBase
  writeIORef g_stageBase (bundlesNow, stageNow)

  let sub a b   = if a >= b then a - b else a
      phaseCyc  = if null phaseOld then phaseNow else zipWith sub phaseNow phaseOld
      stageUs   = if null stageOld then stageNow else zipWith sub stageNow stageOld
      bundles   = bundlesNow - bundlesOld

      winFrames = max 1 winFramesW
      frames    = fromIntegral winFrames :: Double
      procMs    = fromIntegral procCentiMs / 100.0 :: Double
      wallMs    = max 1e-9 (fromIntegral wallCentiMs / 100.0) :: Double
      -- The engine preserves the eight-word ABI by packing carried-span metadata
      -- into the otherwise-unused high bits of the logical-core word.
      nLogicalW = nLogicalMeta .&. 0xffff
      spanWindows = 1 + ((nLogicalMeta `shiftR` 16) .&. 0x7fff)
      carrySaturated = if testBit nLogicalMeta 31 then (1 :: Int) else 0
      nLogical  = max 1 nLogicalW
      -- Physical is 0 when the Win32 topology query is unavailable. Never faked:
      -- the line prints "?" and omits the physical share rather than assume SMT.
      nPhysical = nPhysicalW

      busyCores = procMs / wallMs
      utilLog   = 100.0 * busyCores / fromIntegral nLogical
      utilPhy   = if nPhysical > 0 then 100.0 * busyCores / fromIntegral nPhysical else 0.0
      idleCores = fromIntegral nLogical - busyCores

      -- ---- partition the ledger rows into the three disjoint parents ----------
      isAnon (nm, _) = "tid-" `isPrefixOf` nm
      isHs   (nm, _) = nm == "hs-render"
      hsMs      = sum [ms | r@(_, ms) <- ledger, isHs r]
      anonMs    = sum [ms | r@(_, ms) <- ledger, isAnon r]
      namedRows = [r | r <- ledger, not (isHs r), not (isAnon r)]
      namedMs   = sum (map snd namedRows)

      -- ---- source 1: hs-render, split into phases by retired-cycle share -------
      totCyc    = sum phaseCyc
      hsRows
        | hsMs <= 0     = []
        | totCyc == 0   = [BRow "hs-render" hsMs 'c']     -- RTSATTR silent: keep the thread
        | otherwise     = [ BRow ("hs:" ++ nm)
                                 (hsMs * fromIntegral c / fromIntegral totCyc) 'p'
                          | (nm, c) <- zip TCA.attrPhaseNames phaseCyc, c > 0 ]

      -- ---- source 2: the anonymous pool, named by the worker's stages ----------
      wRawMs   = [fromIntegral us / 1000.0 :: Double | us <- stageUs]
      wRawTot  = sum wRawMs
      -- Clamp, never inflate: the wall claim may not exceed the CPU pool it claims
      -- from. wgt < 1 means the worker's wall exceeded the anonymous CPU measured
      -- for the same window -- real when the worker BLOCKS (its resolve stage makes
      -- a synchronous FFI call) -- and the line publishes the weight it applied.
      wgt      = if wRawTot > anonMs && wRawTot > 0 then anonMs / wRawTot else 1.0
      wMs      = map (* wgt) wRawMs
      wTot     = sum wMs
      anonOther = max 0 (anonMs - wTot)
      workerRows = [ BRow ("worker:" ++ nm) ms 'w'
                   | (nm, ms) <- zip SDB.workerStageNames wMs, ms > 0 ]
      otherRow   = [BRow "anon-other" anonOther 'c' | anonOther > 0]
      -- [SEMAX] window terms (2026-08-18): pinned-class masses this window
      -- already tiled. engine-frame CPU = PIN_ENGINE; the SDB "resolve" stage
      -- wall (raw, pre-clamp) = PIN_SOLE_FORCER(resolve), its first measurement;
      -- the hs:imgui phase is the PIN_RENDER fallback when the perf log is off.
      semaxEngineMs     = sum [ms | (nm, ms) <- namedRows, nm == "engine-frame"]
      semaxResolveMs    = if length wRawMs > 1 then wRawMs !! 1 else 0
      semaxImguiPhaseMs = sum [rMs r | r <- hsRows, rName r == "hs:imgui"]

      -- ---- source 3: named engine threads, grouped by pool ---------------------
      poolMap = foldl' (\m (nm, ms) -> Map.insertWith addP (poolName nm) (ms, 1 :: Int) m)
                       Map.empty namedRows
      addP (a, x) (b, y) = (a + b, x + y)
      engineRows = [ BRow (if k > 1 then nm ++ "x" ++ show k else nm) ms 'c'
                   | (nm, (ms, k)) <- Map.toList poolMap, ms > 0 ]

      allRows = hsRows ++ workerRows ++ otherRow ++ engineRows
      ranked  = take 6 (sortBy (comparing (Down . rMs)) allRows)

      -- ---- trend, vs the same row name in the previous window -------------------
      curMap = Map.fromList [(rName r, rMs r / frames) | r <- allRows]

      f1 v = showFFloat (Just 1) v ""
      f2 v = showFFloat (Just 2) v ""
      pctOf v = 100.0 * v / max 1e-9 procMs

  prev <- readIORef g_prevRows
  writeIORef g_prevRows curMap
  writeIORef g_coreUtil (utilLog, utilPhy, busyCores, nLogical, nPhysical)

  let trend r = case Map.lookup (rName r) prev of
        Nothing -> "new"
        Just p | p <= 0            -> "new"
               | cur > p * 1.10    -> "up"
               | cur < p * 0.90    -> "down"
               | otherwise         -> "flat"
          where cur = rMs r / frames
      cell (i, r) = show (i :: Int) ++ "." ++ rName r
                 ++ " " ++ f2 (rMs r / frames) ++ "ms/f "
                 ++ f1 (pctOf (rMs r)) ++ "% " ++ [rSrc r] ++ " " ++ trend r

  -- HEADLINE: utilisation first (the number to drive up), then the ranked burners.
  putStrLn $ "[BMAP] f=" ++ show seqNo ++ "w win=" ++ show winFrames ++ "f wall="
    ++ f1 wallMs ++ "ms | win=" ++ show spanWindows ++ " frames=" ++ show winFrames
    ++ " wallMs=" ++ f1 wallMs ++ " carrySaturated=" ++ show carrySaturated
    ++ " coreUtil=" ++ f1 utilLog ++ "%of" ++ show nLogical ++ "L "
    ++ (if nPhysical > 0 then f1 utilPhy ++ "%of" ++ show nPhysical ++ "P"
                         else "?of?P")
    ++ " busy=" ++ f2 busyCores ++ "cores IDLE=" ++ f2 idleCores ++ "cores"
    ++ " procCpu=" ++ f2 (procMs / frames) ++ "ms/f | "
    ++ concatMap (\c -> c ++ " | ") (map cell (zip [1 ..] ranked))

  -- TILE: the audit line. Every ms of process CPU lands in exactly one parent, and
  -- each parent's sub-rows sum back to it. residual != ~0 means the map is lying.
  let hsPhaseSum = sum (map rMs hsRows)
      accounted  = hsMs + anonMs + namedMs
      residual   = procMs - accounted
  putStrLn $ "[BMAP] tile: procCpu=" ++ f2 procMs ++ "ms = hs-render " ++ f2 hsMs
    ++ "(" ++ f1 (pctOf hsMs) ++ "%) + anon " ++ f2 anonMs
    ++ "(" ++ f1 (pctOf anonMs) ++ "%) + engineNamed " ++ f2 namedMs
    ++ "(" ++ f1 (pctOf namedMs) ++ "%) + residual " ++ f2 residual
    ++ "(" ++ f1 (pctOf residual) ++ "%)"
    ++ " | hsPhases=" ++ f2 hsPhaseSum ++ " vs row " ++ f2 hsMs
    ++ " | workerWall=" ++ f2 wRawTot ++ "->" ++ f2 wTot ++ " wgt=" ++ f2 wgt
    ++ " anonOther=" ++ f2 anonOther ++ " bundles=" ++ show bundles
    ++ " | rows=" ++ show nRows ++ "/" ++ show rowsTotal
    ++ " totMcyc=" ++ show totMcyc
  SeMax.semaxOnWindow seqNo winFrames procMs busyCores hsMs semaxEngineMs semaxResolveMs semaxImguiPhaseMs
  hFlush stdout
