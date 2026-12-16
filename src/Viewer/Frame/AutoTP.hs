{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE BangPatterns #-}
-- | Viewer.Frame.AutoTP
--
-- Phase 0F Wave 11 extraction (2026-05-27) — function-driven peak lever
-- against the @app\/OpenGirl.hs@ main do-block @-O2@ codegen heap peak
-- (the ~6700-line do-block OOMs at codegen on memory-constrained
-- machines; lifting coarse once-per-frame blocks out of @main@ and
-- marking them @{-# INLINABLE #-}@ lets GHC decline to re-inline the
-- large bodies back into @main@, which was the build-OOM cause).
--
-- == Scope of this wave
--
-- Wave 11 lifts the AUTO-TP stress-test block out of the
-- @app\/OpenGirl.hs@ main do-block (verbatim from
-- @app\/OpenGirl.hs:4398-4455@, the @-- === AUTO-TP STRESS TEST ===@
-- comment through the trailing @writeIORef autoTPCountRef (tpCount + 1)@).
-- It is a wall-clock-driven stress harness that, when enabled
-- (@autoTPEnabledRef@), fires a configurable number of teleports at a
-- configurable interval, logging draw counts / FPS / palette count before
-- each hop for degradation tracking, and disables itself once
-- @autoTPCountRef >= autoTPMaxRef@.
--
-- The block runs, in order:
--
--   1. Reads 'atEnabledRef'; the whole body is gated by @when enabled@.
--   2. Reads 'atCountRef' \/ 'atMaxRef'; if count >= max, logs
--      @[AUTO-TP] DONE@ (with final draw counts + fps) and writes
--      @atEnabledRef False@.
--   3. If count < max, reads the wall clock + 'atLastTimeRef', computes
--      elapsed + a @shouldTP@ predicate (first sight arms the clock, then
--      every @atIntervalVal@ seconds). On @shouldTP@: auto-resets a stuck
--      C++ TP (>60s via 'teleportReset'), and if no TP is active fires a
--      teleport — sets the F8 'atBaselineDumpRef', records the time, marks
--      the C++ TP in-flight via 'teleportSetRequested', then
--      'sendTeleportToRegion' to the next @OPENGIRL_AUTO_TP_DESTS@ entry,
--      logs @[AUTO-TP] #N\/M@, and bumps 'atCountRef'. No list = no TP
--      (AUTO-TP PLAN 2026-11-29: the old Home\/private-venue fallback is gone;
--      see 'autoTPDests').
--
-- == Returns @()@
--
-- The block is purely side-effecting. Every binding it introduces
-- (@tpCount@, @tpMax@, @now@, @elapsed@, @curRegion@, the @prevDC'@\/
-- @prevSDC'@\/@palCnt@\/@preTpFps@ log inputs, …) is scoped inside this
-- block's nested @do@\/@when@ and nothing escapes to @main@ downstream.
-- @atCountRef@ is the only mutated state read later in @main@ (the
-- crash-survivor poke at @~4222@), but it is re-read there via a fresh
-- 'readIORef', not threaded out of this block. So 'runAutoTP' returns @()@.
--
-- == /CRITICAL — teleport-trigger fidelity/
--
-- > This is teleport-adjacent code. 'sendTeleportToRegion' and
-- > 'teleportSetRequested' INITIATE teleports and are preserved VERBATIM.
-- > (The hardcoded fallback region handle and 'sendTeleportHome'
-- > were REMOVED 2026-11-29 on an Envy card: that handle is a private venue's region,
-- > which our registry marks DISABLED. Do not re-add a default destination.)
-- > Effect ordering, the @writeIORef atBaselineDumpRef True@ +
-- > @writeIORef atLastTimeRef (Just now)@ + @teleportSetRequested@
-- > sequence, and every log string are byte-for-byte identical to the
-- > original @main@ body.
--
-- > **No @pokePhase@ inside this block.** The nearest @pokePhase@ (2)
-- > lives at @~4571@, AFTER this cut, and stays in @main@.
--
-- > **'paletteInvalidQueueRef' is NOT touched here.** This block only
-- > /reads/ 'atSgPaletteIdCacheRef' via 'Map.size' for the log line.
--
-- > **No /new/ 'forkIO'.** The block adds no concurrency.
--
-- == GHC INLINE discipline
--
-- 'runAutoTP' carries @{-# INLINABLE #-}@ (NOT @{-# INLINE #-}@). The
-- whole point of this wave is that @INLINABLE@ lets GHC decline to inline
-- the body back into @main@ (force-inlining was the build-OOM driver);
-- the body runs 1x\/frame so there is ~no perf cost to an out-of-line
-- call.
--
module Viewer.Frame.AutoTP
  ( -- * Context (all borrowed-state inputs)
    AutoTPCtx(..)
    -- * Entry point
  , runAutoTP
    -- * Startup plan check (AUTO-TP PLAN, lane-HPSCENE 2026-11-29)
  , autoTPReportPlan
  ) where

import Data.IORef
import Data.Bits ((.&.), shiftR, xor)
import Data.Char (isSpace)
import Data.List (intercalate)
import Control.Monad (when, unless)
import Data.Time.Clock (getCurrentTime, diffUTCTime, UTCTime)
import Data.Word (Word32, Word64)
import Numeric (showFFloat)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import qualified Data.Map.Strict as Map

import Renderer.MeshBuffersFFI (MeshBuffersH)
import LLCommon.UUID (LLUUID)

import Viewer.UdpCircuit (UdpConfig, ucRegionName, sendTeleportToRegion)
import Viewer.TeleportFFI (teleportIsActive, teleportSetRequested, teleportReset)

-- ---------------------------------------------------------------------------
-- AutoTPCtx — all inputs to the AUTO-TP stress-test block
-- ---------------------------------------------------------------------------

-- | Bundle of every input the AUTO-TP block reads. Built fresh each
-- frame in @app\/OpenGirl.hs@ main.
--
-- All fields are /borrowed/ — the caller retains ownership.
-- 'runAutoTP' allocates and frees nothing of its own.
data AutoTPCtx = AutoTPCtx
  { -- | Master enable flag for the auto-TP harness (read first; gates
    -- the whole body). Written 'False' when the run completes.
    atEnabledRef         :: !(IORef Bool)
    -- | Total TPs completed so far. Compared against 'atMaxRef'; bumped
    -- by 1 after each fired teleport.
  , atCountRef           :: !(IORef Int)
    -- | Configured total TP count; the run ends when count >= max.
  , atMaxRef             :: !(IORef Int)
    -- | Wall-clock time of the last auto-TP (or 'Nothing' at start).
  , atLastTimeRef        :: !(IORef (Maybe UTCTime))
    -- | Seconds between auto-TPs (let-bound @autoTPIntervalVal@ in main).
  , atIntervalVal        :: !Double
    -- | This frame's frame counter (read for the first-TP @> 600@ gate).
  , atFrameCount         :: !Int
    -- | Cached non-skinned draw count (logged before each TP).
  , atDrawCacheCountRef   :: !(IORef Int)
    -- | Cached skinned draw count (logged before each TP).
  , atDrawCacheSkinnedRef :: !(IORef Int)
    -- | Current FPS (logged before each TP + in the DONE line).
  , atFpsRef             :: !(IORef Float)
    -- | Scene-graph palette-id cache; only 'Map.size' is read for the
    -- @palettes=@ log field. NOT mutated here.
  , atSgPaletteIdCacheRef :: !(IORef (Map.Map (MeshBuffersH, LLUUID) Word32))
    -- | F8 baseline-dump trigger; set 'True' before each TP for
    -- auto-verification.
  , atBaselineDumpRef    :: !(IORef Bool)
    -- | Teleport destination position (set before each TP to the
    -- @Just (x,y,z)@ of the circuit entry).
  , atTpDestPosRef       :: !(IORef (Maybe (Float, Float, Float)))
    -- | UDP circuit config (region name read + teleport sends issued).
  , atUdpCfg             :: !UdpConfig
    -- | Register one logical TP request with the shared three-attempt budget,
    -- then issue the supplied exact send action.
  , atTeleportStartRequest :: !(IO () -> IO ())
  }

-- ---------------------------------------------------------------------------
-- Destination circuit (TP device-lost arc, 2026-06-10)
-- ---------------------------------------------------------------------------

-- | @OPENGIRL_AUTO_TP_DESTS="handle:x:y:z;handle:x:y:z;…"@ — the harness
-- cycles this circuit (indexed @tpCount `mod` length@). Built for the 5-TP
-- device-lost gate (TestVenue↔FSI↔spaceship) so the test runs hands-off through
-- the backend TP path with no UI involvement (yeuph's ask).
--
-- AUTO-TP PLAN (lane-HPSCENE 2026-11-29, Envy card): the list is the ONLY
-- source of destinations. Unset, empty, or ANY bad entry = 'Left' = auto-TP
-- stays OFF; there is no fallback region. (The old fallback was one
-- fixed region handle, a private venue's region; our
-- destination registry has marked it DISABLED since 2026-11-09. A bad entry
-- used to be dropped silently, so a one-entry typo TP'd there.) An entry is
-- @handle:x:y:z@: a Word64 region handle whose two grid words are each a
-- NON-ZERO multiple of 256 (a region corner, in metres), then three finite
-- Floats.
{-# NOINLINE autoTPDests #-}
autoTPDests :: Either String [(Word64, Float, Float, Float)]
autoTPDests = unsafePerformIO (parseAutoTPDests <$> lookupEnv "OPENGIRL_AUTO_TP_DESTS")

-- | Pure parse behind 'autoTPDests'. 'Left' carries the reason that is
-- printed in the @[AUTO-TP] DISABLED@ line.
parseAutoTPDests :: Maybe String -> Either String [(Word64, Float, Float, Float)]
parseAutoTPDests Nothing = Left "OPENGIRL_AUTO_TP_DESTS is unset"
parseAutoTPDests (Just s) =
  case filter (not . all isSpace) (splitOn ';' s) of
    []   -> Left "OPENGIRL_AUTO_TP_DESTS is empty"
    segs -> traverse parseDest (zip [0 :: Int ..] segs)
  where
    splitOn c str = case break (== c) str of
      (a, [])      -> [a]
      (a, _:rest)  -> a : splitOn c rest
    finite v = not (isNaN v || isInfinite v)
    -- One grid word (global metres, high = X, low = Y): a region corner is a
    -- NON-ZERO multiple of 256. Both words are checked (h == 0 is covered).
    cornerWord w = w /= 0 && w .&. 0xFF == 0
    bad i d why = Left ("entry [" ++ show i ++ "] " ++ show d ++ ": " ++ why)
    parseDest (i, d) = case splitOn ':' d of
      [hT, xT, yT, zT] ->
        case (,,,) <$> readMaybe hT <*> readMaybe xT <*> readMaybe yT <*> readMaybe zT of
          Nothing -> bad i d "not handle:x:y:z numbers"
          Just (h, x, y, z)
            | not (all finite [x, y, z]) -> bad i d "non-finite coordinate"
            | not (cornerWord (h `shiftR` 32) && cornerWord (h .&. 0xFFFFFFFF)) ->
                bad i d "region handle is not a region corner"
            | otherwise -> Right (h, x, y, z)
      _ -> bad i d "not 4 ':' fields"

-- | Startup check, called once from ViewerStateInit when OPENGIRL_AUTO_TP=1,
-- BEFORE any TP can fire (TP #1 is one interval after the harness starts).
-- Prints exactly one line and returns whether auto-TP may run:
--   @[AUTO-TP] PLAN dests=N max=M [0]=h:x:y:z … order=0,1,0@  -> True
--   @[AUTO-TP] DISABLED — <reason>; no TP will fire (no fallback region)@ -> False
-- @order=@ is the destination index of TP #1..#M (capped at 64 entries).
autoTPReportPlan :: Int -> IO Bool
autoTPReportPlan tpMax = do
  ok <- case autoTPDests of
    Left why -> do
      putStrLn $ "[AUTO-TP] DISABLED — " ++ why ++ "; no TP will fire (no fallback region)"
      pure False
    Right ds -> do
      let n = length ds
          shown = min 64 (max 0 tpMax)
          one (i, (h, x, y, z)) = " [" ++ show i ++ "]=" ++ show h ++ ":" ++ show x
                                  ++ ":" ++ show y ++ ":" ++ show z
      putStrLn $ "[AUTO-TP] PLAN dests=" ++ show n ++ " max=" ++ show tpMax
        ++ concatMap one (zip [0 :: Int ..] ds)
        ++ " order=" ++ intercalate "," [show (k `mod` n) | k <- [0 .. shown - 1]]
        ++ (if tpMax > shown then ",…" else "")
      pure True
  hFlush stdout
  pure ok
{-# INLINE autoTPReportPlan #-}

-- | Optional account-safety cadence for live circuits.
--
-- @OPENGIRL_AUTO_TP_JITTER="SEED:MIN:MAX"@ selects a deterministic,
-- uniformly distributed delay in @[MIN,MAX)@ seconds for each logical TP.
-- The TP count is the sample index, so identical control/fixed launches with
-- the same seed get the same schedule without a mutable RNG or another
-- thread.  Unset/invalid values preserve the historical fixed interval.
{-# NOINLINE autoTPJitter #-}
autoTPJitter :: Maybe (Word64, Double, Double)
autoTPJitter = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_AUTO_TP_JITTER"
  let splitOn c s = case break (== c) s of
        (a, [])      -> [a]
        (a, _:rest)  -> a : splitOn c rest
      parseJitter s = case splitOn ':' s of
        [seedText, minText, maxText] -> do
          seed <- readMaybe seedText
          lo <- readMaybe minText
          hi <- readMaybe maxText
          if lo > 0 && hi > lo && not (isNaN lo || isNaN hi)
             && not (isInfinite lo || isInfinite hi)
            then Just (seed, lo, hi)
            else Nothing
        _ -> Nothing
  pure (mv >>= parseJitter)

-- SplitMix64's output permutation gives a stable full-width sample for each
-- independent (seed,index) pair. Word64 overflow is intentional here.
mixAutoTP64 :: Word64 -> Word64
mixAutoTP64 z0 =
  let z1 = (z0 `xor` (z0 `shiftR` 30)) * 13787848793156543929
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 10723151780598845931
  in z2 `xor` (z2 `shiftR` 31)

autoTPDelaySeconds :: Int -> Double -> Double
autoTPDelaySeconds tpCount fallback = case autoTPJitter of
  Nothing -> fallback
  Just (seed, lo, hi) ->
    let sample = mixAutoTP64
          (seed + 11400714819323198485 * (fromIntegral tpCount + 1))
        unit = fromIntegral (sample `shiftR` 11) / 9007199254740992.0
    in lo + (hi - lo) * unit

-- ---------------------------------------------------------------------------
-- Entry point
-- ---------------------------------------------------------------------------

-- | Run the AUTO-TP stress-test block. Purely side-effecting; returns
-- @()@.
--
-- Verbatim from @app\/OpenGirl.hs:4398-4455@.
runAutoTP :: AutoTPCtx -> IO ()
runAutoTP AutoTPCtx{..} = do
  let autoTPEnabledRef  = atEnabledRef
      autoTPCountRef    = atCountRef
      autoTPMaxRef      = atMaxRef
      autoTPLastTimeRef = atLastTimeRef
      autoTPIntervalVal = atIntervalVal
      drawCacheCountRef   = atDrawCacheCountRef
      drawCacheSkinnedRef = atDrawCacheSkinnedRef
      fpsRef            = atFpsRef
      sgPaletteIdCacheRef = atSgPaletteIdCacheRef
      baselineDumpRef   = atBaselineDumpRef
      tpDestPosRef      = atTpDestPosRef
      udpCfg            = atUdpCfg
      startTeleportRequest = atTeleportStartRequest

  -- === AUTO-TP STRESS TEST ===
  -- Wall-clock based, uses C++ teleport state machine.
  -- Auto-TP: configurable TPs at configurable interval. Logs draw counts for degradation tracking.
  autoTPEnabled <- readIORef autoTPEnabledRef
  when autoTPEnabled $ do
    tpCount <- readIORef autoTPCountRef
    tpMax <- readIORef autoTPMaxRef
    when (tpCount >= tpMax) $ do
      prevDC' <- readIORef drawCacheCountRef
      prevSDC' <- readIORef drawCacheSkinnedRef
      finalFps <- readIORef fpsRef
      putStrLn $ "[AUTO-TP] DONE — " ++ show tpMax ++ " TPs complete. Final draws: dc=" ++ show prevDC' ++ " sdc=" ++ show prevSDC' ++ " fps=" ++ showFFloat (Just 1) finalFps ""
      hFlush stdout
      writeIORef autoTPEnabledRef False
    -- AUTO-TP PLAN (2026-11-29): no destination list = no TP. ViewerStateInit
    -- already refuses to enable the harness on a 'Left'; this guard keeps a
    -- later writer of the enable ref from reaching a TP send without a list.
    when (tpCount < tpMax) $ case autoTPDests of
     Left _ -> writeIORef autoTPEnabledRef False
     Right dests -> do
      now <- getCurrentTime
      lastTP <- readIORef autoTPLastTimeRef
      -- Circuit mode (TP device-lost gate): the legacy frame>600 first-fire is
      -- fps-dependent and fired TP #1 mid-cold-load at 0.5 FPS — the arrival
      -- handshake raced and the server wedged the agent's TP state
      -- (expired_tport, then every later TeleportLocationRequest silently
      -- ignored; 2026-06-10 gate run 1). Arm the wall clock on first sight
      -- instead: TP #1 fires one full interval after the harness starts.
      -- (The frame>600 first-fire belonged to the removed fallback; with a
      -- list, first sight only arms the clock.)
      when (lastTP == Nothing) $
        writeIORef autoTPLastTimeRef (Just now)
      let elapsed = case lastTP of
            Nothing -> 0
            Just t  -> realToFrac (diffUTCTime now t) :: Double
          requiredWait = autoTPDelaySeconds tpCount autoTPIntervalVal
          shouldTP = case lastTP of
            Nothing -> False
            Just _  -> elapsed >= requiredWait
      when shouldTP $ do
        tpActive <- teleportIsActive
        -- Auto-reset if stuck for >60s
        when (tpActive && elapsed >= 60.0) $ do
          putStrLn "[AUTO-TP] C++ TP stuck >60s, resetting"
          teleportReset
        tpActive' <- teleportIsActive
        unless tpActive' $ do
          -- Log draw counts + FPS before TP for degradation tracking
          prevDC' <- readIORef drawCacheCountRef
          prevSDC' <- readIORef drawCacheSkinnedRef
          palCnt <- Map.size <$> readIORef sgPaletteIdCacheRef
          preTpFps <- readIORef fpsRef
          -- Trigger F8 baseline dump before TP (auto-verification)
          writeIORef baselineDumpRef True
          writeIORef autoTPLastTimeRef (Just now)
          teleportSetRequested  -- mark TP in-flight in C++
          curRegion <- readIORef (ucRegionName udpCfg)
          -- 'Right' is never empty ('parseAutoTPDests' returns 'Left' for that).
          let k = tpCount `mod` length dests
              (h, x, y, z) = dests !! k
          writeIORef tpDestPosRef (Just (x, y, z))
          startTeleportRequest $ sendTeleportToRegion udpCfg h x y z
          putStrLn $ "[AUTO-TP] #" ++ show (tpCount + 1) ++ "/" ++ show tpMax
            ++ " -> circuit[" ++ show k ++ "] handle=" ++ show h
            ++ " waitSec=" ++ showFFloat (Just 3) requiredWait ""
            ++ " (from " ++ curRegion ++ ") dc=" ++ show prevDC' ++ " sdc=" ++ show prevSDC'
            ++ " palettes=" ++ show palCnt ++ " fps=" ++ showFFloat (Just 1) preTpFps ""
          hFlush stdout
          writeIORef autoTPCountRef (tpCount + 1)
-- INLINABLE (not INLINE): coarse once-per-frame body; force-inlining into main was
-- a build-OOM driver, ~no perf benefit. Teleport-stress harness, runs 1x/frame.
{-# INLINABLE runAutoTP #-}
