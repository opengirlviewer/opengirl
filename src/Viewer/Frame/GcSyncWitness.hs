{-# LANGUAGE BangPatterns #-}
-- | [GC-SYNC] witness (lane-HPSCENE, 2026-12-13; Envy ruling (1) on FRAME_IO_PAPER finding 3).
--
-- One stdout line per GC whose synchronisation phase (every capability stopping before
-- the collection) took longer than the threshold, so a long frame with an engine
-- joinWait of ~0 can be named "hs-render stopped in a GC sync", or ruled out.
--
--   [GC-SYNC] armed thresholdMs=<x.xx> rtsStats=<on|off>          (once, at startup)
--   [GC-SYNC] kind=gc syncMs=<x.xx> gcMs=<x.xx> gen=<g> gcsDelta=<k> gcs=<n> frame=<f> readEpochMs=<n>
--   [GC-SYNC] kind=nonmoving syncMs=<x.xx> frame=<f> readEpochMs=<n>
--
-- kind=gc: GHC.Stats' last-GC details (gcdetails_sync_elapsed_ns), examined only when
--   the GC count changed since the previous read. gcsDelta > 1 = several GCs ended since
--   the previous read and only the LAST one's sync is visible (the RTS's own
--   --long-gc-sync=0.1 stderr lines, opengirlH.cabal, still cover parallel-GC syncs).
-- kind=nonmoving: the -xn collector's post-mark sync pause, which also stops every
--   mutator and is not counted in gcs: the growth of the cumulative
--   nonmoving_gc_sync_elapsed_ns since the previous read (a sum if several ended).
-- frame = frameCountRef at the read. The read runs at the top of frameLoop, so the GC
--   ended before this frame began (in the previous iteration or the gap before it).
-- readEpochMs = wall clock at the read (ms since the Unix epoch), for joins against an
--   out-of-process sampler; the GC itself ended up to one frame earlier.
--
-- DEFAULT ON, PERMANENT. OPENGIRL_GC_SYNC_MS is a threshold TUNING knob (default 500 ms;
-- a value <= 0 or unparsable keeps 500), NOT an on/off gate. It needs RTS stats (-T is in
-- the opengirl exe's -with-rtsopts); without them the armed line says rtsStats=off.
--
-- PIN class: FREE (POD in: one RTSStats snapshot; POD out: one line). Called on hs-render,
-- which alone reads and writes its two IORefs (strict Word32 / Int64; no shared thunk
-- domain). Per frame: one getRTSStats (copies the RTS counters, no I/O) and two compares;
-- the clock read and the print happen only above the threshold. stdout goes through LOGQ,
-- which never blocks the writer.
module Viewer.Frame.GcSyncWitness
  ( GcSyncState
  , newGcSyncState
  , gcSyncCheck
  ) where

import Control.Monad (when)
import Data.Int (Int64)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32)
import GHC.Stats (getRTSStats, getRTSStatsEnabled, RTSStats(..), GCDetails(..))
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

data GcSyncState = GcSyncState
  { gssThreshMs :: !Double
  , gssRtsOn    :: !Bool
  , gssLastGcs  :: !(IORef Word32)
  , gssLastNmNs :: !(IORef Int64)
  }

-- | Read the knob, check RTS stats, take the baseline, print the armed line.
newGcSyncState :: IO GcSyncState
newGcSyncState = do
  e <- lookupEnv "OPENGIRL_GC_SYNC_MS"
  let thresh = case e >>= readMaybe of
        Just v | v > 0 -> v
        _              -> 500
  rtsOn <- getRTSStatsEnabled
  (g0, nm0) <- if rtsOn
    then do s <- getRTSStats
            pure (gcs s, nonmoving_gc_sync_elapsed_ns s)
    else pure (0, 0)
  gRef  <- newIORef g0
  nmRef <- newIORef nm0
  putStrLn ("[GC-SYNC] armed thresholdMs=" ++ f2 thresh
            ++ " rtsStats=" ++ (if rtsOn then "on" else "off"))
  pure (GcSyncState thresh rtsOn gRef nmRef)
{-# INLINE newGcSyncState #-}

-- | Once per frame, on hs-render. Prints only when a sync exceeded the threshold.
gcSyncCheck :: GcSyncState -> Int -> IO ()
gcSyncCheck st frame = when (gssRtsOn st) $ do
  s <- getRTSStats
  prevG <- readIORef (gssLastGcs st)
  let !g = gcs s
  when (g /= prevG) $ do
    writeIORef (gssLastGcs st) g
    let d = gc s
        !syncMs = nsToMs (gcdetails_sync_elapsed_ns d)
    when (syncMs > gssThreshMs st) $ do
      t <- epochMs
      putStrLn ("[GC-SYNC] kind=gc syncMs=" ++ f2 syncMs
                ++ " gcMs=" ++ f2 (nsToMs (gcdetails_elapsed_ns d))
                ++ " gen=" ++ show (gcdetails_gen d)
                ++ " gcsDelta=" ++ show (g - prevG)
                ++ " gcs=" ++ show g
                ++ " frame=" ++ show frame
                ++ " readEpochMs=" ++ show t)
  prevNm <- readIORef (gssLastNmNs st)
  let !nm = nonmoving_gc_sync_elapsed_ns s
  when (nm /= prevNm) $ do
    writeIORef (gssLastNmNs st) nm
    let !nmMs = nsToMs (nm - prevNm)
    when (nmMs > gssThreshMs st) $ do
      t <- epochMs
      putStrLn ("[GC-SYNC] kind=nonmoving syncMs=" ++ f2 nmMs
                ++ " frame=" ++ show frame
                ++ " readEpochMs=" ++ show t)
{-# INLINE gcSyncCheck #-}

nsToMs :: Int64 -> Double
nsToMs n = fromIntegral n / 1000000

f2 :: Double -> String
f2 x = showFFloat (Just 2) x ""

epochMs :: IO Integer
epochMs = (\p -> floor (p * 1000)) <$> getPOSIXTime
