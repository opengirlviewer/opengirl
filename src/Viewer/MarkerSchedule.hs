{-# LANGUAGE BangPatterns #-}
-- | Path 4 (Option C + F4 INTEGRATED, 2026-05-22): driver-side PCAP-FRAME-TIME
-- sync via pre-determined deterministic markers. Eliminates oracle
-- snapshot-phase-asymmetry between BG and FS (the 98s wall_ts gap class
-- confirmed in v07_empirical_arc_2026-05-22_afternoon_completion_7of7.md).
--
-- Two env-var-gated modes (mutually exclusive in practice):
--
--   OPENGIRL_MARKER_EXTRACTION_ONLY=1
--     Pre-pass: record per-UUID terse-update arrivals and write
--     <iter_dir>/markers.tsv + pre_pass_complete.sentinel at pcap EOF,
--     then exit.
--
--   OPENGIRL_GEOMETRY_ORACLE_SCHEDULED_MARKERS=<path/to/markers.tsv>
--     Smoke: read schedule; signal when next marker is reached so main
--     loop can fire triggerOracleExport at exactly that pcap-stream
--     position (same in BG + FS → identical snapshot phase).
--
-- Design doc: D:/firestorm-replay-oracle/design/f_best_driver_pcap_frame_time_sync_2026-05-22.md
module Viewer.MarkerSchedule
  ( -- * Extractor (Component 1)
    MarkerExtractor
  , initMarkerExtractor
  , recordTerseEvent
  , finalizeMarkerExtractor
  , markerExtractionOnlyMode
    -- * Scheduler (Component 4)
  , MarkerScheduler
  , initMarkerScheduler
  , isMarkerReached
  , consumeNextMarker
  , ScheduledMarker (..)
    -- * localId → UUID map (populated from ObjectUpdate / Compressed paths)
  , recordObjectUuid
  , lookupObjectUuid
    -- * Output directory env (Component 2 hand-off)
  , markerOutputDir
  ) where

import Control.Monad (when, unless)
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (sortBy)
import Data.Ord (comparing)
import System.Environment (lookupEnv)
import System.IO
import System.IO.Unsafe (unsafePerformIO)
import System.Directory (renameFile, doesFileExist, createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory)
import Data.Word (Word32, Word64)
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)

-- ----------------------------------------------------------------------------
-- localId → UUID map
--
-- Populated from parseObjectBlocks / parseCompressedBlocks (the *only*
-- places where both the localId and the dashed-hex UUID are simultaneously
-- known from the wire). parseTerseBlob looks up here at terse-update time
-- to resolve the UUID for marker scheduling. Singleton IORef so the
-- impl doesn't have to thread additional state through UdpConfig.
--
-- Required because the Haskell SceneGraph TVar is NOT updated by the
-- standard ObjectUpdate / Compressed paths (those write directly to the
-- C engine via ucSceneBuffer). The TVar only sees writes from a small
-- set of cache/teleport-management modules, so >99% of terse localIds
-- never resolve via Map.lookup on it.
{-# NOINLINE g_localid_uuid_ref #-}
g_localid_uuid_ref :: IORef (Map.Map Word32 String)
g_localid_uuid_ref = unsafePerformIO (newIORef Map.empty)

-- | Record the localId → UUID mapping for one object. Called from
-- parseObjectBlocks + parseCompressedBlocks once per object on wire-arrival.
recordObjectUuid :: Word32 -> String -> IO ()
recordObjectUuid localId uuid =
  atomicModifyIORef' g_localid_uuid_ref
    (\m -> (Map.insert localId uuid m, ()))

-- | Look up the UUID for a given localId. Returns Nothing if the object's
-- ObjectUpdate hasn't been seen yet (e.g., terse arrives before initial
-- ObjectUpdate, or for synthetic-only localIds).
lookupObjectUuid :: Word32 -> IO (Maybe String)
lookupObjectUuid localId =
  Map.lookup localId <$> readIORef g_localid_uuid_ref

-- | Cohort role for downstream T1/T2/T3 generality tests.
data TargetRole = CohortAnchor | OscillatingTest | StaticControl
  deriving (Show, Eq, Ord)

roleString :: TargetRole -> String
roleString CohortAnchor    = "cohort_anchor"
roleString OscillatingTest = "oscillating_test"
roleString StaticControl   = "static_control"

-- | V0.7 cohort anchor UUIDs (dashed-hex form). Per
-- v07_empirical_arc_2026-05-22_afternoon_completion_7of7.md + stuck-report
-- memos. Overridable via OPENGIRL_MARKER_ANCHOR_UUIDS=u1,u2,...
defaultAnchorUuids :: Set.Set String
defaultAnchorUuids = Set.fromList
  [ "66c5bb57-5d40-a345-c528-66ac52efa93f"
  , "72b25585-eb42-fc87-562d-d479f2a9b54e"
  , "2d1d26a4-f44e-b066-9c44-79ecafc2e0fa"
  , "5d8b9055-e0bf-8d86-e3d9-f41d47e9c4ce"
  ]

-- | Control UUID (parent_pcode=0, ZERO terse-updates expected) for T3
-- generality test. Overridable via OPENGIRL_MARKER_CONTROL_UUIDS=u1,u2,...
defaultControlUuids :: Set.Set String
defaultControlUuids = Set.fromList
  [ "6650c45d-e046-ecbf-1951-a0ff155fe676"
  ]

parseCsv :: String -> Set.Set String
parseCsv = Set.fromList . filter (not . null) . splitOn ','
  where
    splitOn c s = case break (== c) s of
      (a, [])       -> [a]
      (a, _ : rest) -> a : splitOn c rest

-- ----------------------------------------------------------------------------
-- Component 1: Extractor
-- ----------------------------------------------------------------------------

-- | A recorded terse-update event during extraction.
data RawEvent = RawEvent
  { reFrameNum  :: !Word32
  , reUuid      :: !String
  , reUpdateSeq :: !Word64
  , reOpcode    :: !Word32
  } deriving (Show)

-- | Extractor state.
data MarkerExtractor = MarkerExtractor
  { meEventsRef    :: !(IORef [RawEvent])
  , meCountersRef  :: !(IORef (Map.Map String Word64))
  , meOutputPath   :: !FilePath
  , meSentinelPath :: !FilePath
  , meSubsampleK   :: !Word64
  , meAnchorUuids  :: !(Set.Set String)
  , meControlUuids :: !(Set.Set String)
  , meMinOscThresh :: !Word64
  }

#ifndef BG_DEV_TOOLS
-- [DEVTOOLS] user flavor: the marker pre-pass and scheduler exist only in the dev flavor
-- (cabal -f +dev-tools -> BG_DEV_TOOLS). Both inits answer Nothing (the dev build's answer
-- with the env unset), so no marker is recorded and markers.tsv is never written.
{-# INLINE markerExtractionOnlyMode #-}
markerExtractionOnlyMode :: IO Bool
markerExtractionOnlyMode = pure False

{-# INLINE initMarkerExtractor #-}
initMarkerExtractor :: IO (Maybe MarkerExtractor)
initMarkerExtractor = pure Nothing

{-# INLINE markerOutputDir #-}
markerOutputDir :: IO FilePath
markerOutputDir = pure ""
#else
-- | True iff the process should run in extraction-only mode.
markerExtractionOnlyMode :: IO Bool
markerExtractionOnlyMode = do
  v <- lookupEnv "OPENGIRL_MARKER_EXTRACTION_ONLY"
  pure (v == Just "1")

-- | Initialize the extractor. Returns Nothing if the env var is unset.
-- Output dir defaults to OPENGIRL_GEOMETRY_ORACLE_DIR or "./markers" if neither
-- is set. K defaults to 100. Anchor/control sets default to V0.7 cohort.
initMarkerExtractor :: IO (Maybe MarkerExtractor)
initMarkerExtractor = do
  enabled <- markerExtractionOnlyMode
  if not enabled
    then pure Nothing
    else do
      outDir <- markerOutputDir
      createDirectoryIfMissing True outDir
      kEnv <- lookupEnv "OPENGIRL_MARKER_SUBSAMPLE_K"
      let k = fromMaybe 100 (kEnv >>= readMaybe)
      minOscEnv <- lookupEnv "OPENGIRL_MARKER_MIN_OSCILLATING_THRESHOLD"
      let minOsc = fromMaybe 100 (minOscEnv >>= readMaybe)
      anchorEnv <- lookupEnv "OPENGIRL_MARKER_ANCHOR_UUIDS"
      let anchors = case anchorEnv of
            Just s | not (null s) -> parseCsv s
            _                     -> defaultAnchorUuids
      controlEnv <- lookupEnv "OPENGIRL_MARKER_CONTROL_UUIDS"
      let controls = case controlEnv of
            Just s | not (null s) -> parseCsv s
            _                     -> defaultControlUuids
      eventsR <- newIORef []
      countersR <- newIORef Map.empty
      let me = MarkerExtractor
            { meEventsRef    = eventsR
            , meCountersRef  = countersR
            , meOutputPath   = outDir </> "markers.tsv"
            , meSentinelPath = outDir </> "pre_pass_complete.sentinel"
            , meSubsampleK   = k
            , meAnchorUuids  = anchors
            , meControlUuids = controls
            , meMinOscThresh = minOsc
            }
      hPutStrLn stderr $ "[MarkerExtractor] enabled; output=" ++ meOutputPath me
                       ++ " K=" ++ show k
                       ++ " anchors=" ++ show (Set.size anchors)
                       ++ " controls=" ++ show (Set.size controls)
                       ++ " minOsc=" ++ show minOsc
      pure (Just me)

-- | Where pre-pass writes markers.tsv. Honors OPENGIRL_MARKER_OUTPUT_DIR
-- first, then OPENGIRL_GEOMETRY_ORACLE_DIR, then "./markers".
markerOutputDir :: IO FilePath
markerOutputDir = do
  mDir <- lookupEnv "OPENGIRL_MARKER_OUTPUT_DIR"
  case mDir of
    Just d | not (null d) -> pure d
    _ -> do
      mOracleDir <- lookupEnv "OPENGIRL_GEOMETRY_ORACLE_DIR"
      case mOracleDir of
        Just d | not (null d) -> pure d
        _                     -> pure "./markers"

#endif

-- | Record one terse-update event. Always increments the per-UUID counter
-- (so we know which UUIDs are oscillating); only events for UUIDs in the
-- target set will be emitted at finalize-time.
recordTerseEvent :: MarkerExtractor -> Word32 -> String -> Word32 -> IO ()
recordTerseEvent me pcapFrame uuid opcode = do
  newSeq <- atomicModifyIORef' (meCountersRef me) $ \m ->
    let !s = fromMaybe 0 (Map.lookup uuid m) + 1
    in (Map.insert uuid s m, s)
  let ev = RawEvent { reFrameNum  = pcapFrame
                    , reUuid      = uuid
                    , reUpdateSeq = newSeq
                    , reOpcode    = fromIntegral opcode
                    }
  modifyIORef' (meEventsRef me) (ev :)

#ifndef BG_DEV_TOOLS
{-# INLINE finalizeMarkerExtractor #-}
finalizeMarkerExtractor :: MarkerExtractor -> IO ()
finalizeMarkerExtractor _ = pure ()
#else
-- | Finalize the pre-pass: filter to target UUIDs, sub-sample, atomic-write
-- markers.tsv, then atomic-write the sentinel. Caller should exitSuccess
-- after this returns.
finalizeMarkerExtractor :: MarkerExtractor -> IO ()
finalizeMarkerExtractor me = do
  events    <- reverse <$> readIORef (meEventsRef me)
  counters  <- readIORef (meCountersRef me)
  let anchors  = meAnchorUuids me
      controls = meControlUuids me
      k        = meSubsampleK me
      minOsc   = meMinOscThresh me

      isAnchor u  = Set.member u anchors
      isControl u = Set.member u controls
      total u     = fromMaybe 0 (Map.lookup u counters)
      isOscillating u =
        not (isAnchor u) && not (isControl u) && total u >= minOsc

      roleOf u
        | isAnchor u      = Just CohortAnchor
        | isControl u     = Just StaticControl
        | isOscillating u = Just OscillatingTest
        | otherwise       = Nothing

      keep ev =
        let mr = roleOf (reUuid ev)
        in case mr of
             Nothing -> Nothing
             Just r  ->
               -- Sub-sample for ALL roles (anchors, oscillating,
               -- control). Empirically, V0.7 "static control" 6650c45d
               -- DOES receive 1597 terses across the pcap (per
               -- v07_empirical_arc_2026-05-22_afternoon_completion_7of7.md);
               -- single-emit at update_seq=1 would skip all subsequent
               -- terse-time snapshots needed for cross-side comparison.
               if k <= 1 || reUpdateSeq ev `mod` k == 0
                 then Just (ev, r)
                 else Nothing

      filtered = [ (ev, r) | Just (ev, r) <- map keep events ]
      sorted   = sortBy (comparing (\(ev, _) -> (reFrameNum ev, reUuid ev, reUpdateSeq ev))) filtered

      header = "pcap_frame_num\tuuid_dashed_hex\tupdate_seq\topcode\ttarget_role"
      rowOf (ev, r) =
        show (reFrameNum ev) ++ "\t"
        ++ reUuid ev ++ "\t"
        ++ show (reUpdateSeq ev) ++ "\t"
        ++ show (reOpcode ev) ++ "\t"
        ++ roleString r

      out      = meOutputPath me
      outTmp   = out ++ ".tmp"
      sentinel = meSentinelPath me
      sentTmp  = sentinel ++ ".tmp"

  withFile outTmp WriteMode $ \h -> do
    hSetBuffering h LineBuffering
    hPutStrLn h header
    mapM_ (hPutStrLn h . rowOf) sorted
    hFlush h
  renameFile outTmp out

  -- Sentinel content: total markers + per-UUID counts for diagnostic.
  withFile sentTmp WriteMode $ \h -> do
    hPutStrLn h ("markers_written=" ++ show (length sorted))
    hPutStrLn h ("total_terse_events=" ++ show (length events))
    hPutStrLn h ("uuids_seen=" ++ show (Map.size counters))
    hFlush h
  renameFile sentTmp sentinel

  hPutStrLn stderr $ "[MarkerExtractor] finalize: wrote " ++ show (length sorted)
                   ++ " markers from " ++ show (length events)
                   ++ " events (" ++ show (Map.size counters) ++ " UUIDs); "
                   ++ "out=" ++ out

#endif

-- ----------------------------------------------------------------------------
-- Component 4: Scheduler
-- ----------------------------------------------------------------------------

-- | A single scheduled marker (parsed from markers.tsv).
data ScheduledMarker = ScheduledMarker
  { smFrame     :: !Word32
  , smUuid      :: !String
  , smUpdateSeq :: !Word64
  , smOpcode    :: !Word32
  , smRole      :: !String
  } deriving (Show)

-- | Scheduler state: pending markers indexed by (uuid, update_seq) + per-UUID
-- observed counter + last-hit marker (for consumeNextMarker post-fire log).
--
-- Map-keyed by (uuid, update_seq) so any terse-update can fire its matching
-- marker independently of ordering — terses arrive in pcap-stream order
-- (uuid-interleaved), NOT in markers.tsv (frame, uuid, seq)-sorted order, so
-- head-only matching would deadlock waiting for the "next" marker that never
-- becomes head.
data MarkerScheduler = MarkerScheduler
  { msPendingRef  :: !(IORef (Map.Map (String, Word64) ScheduledMarker))
  , msCountersRef :: !(IORef (Map.Map String Word64))
  , msTotalRef    :: !(IORef Int)
  , msRemainRef   :: !(IORef Int)
  , msLastHitRef  :: !(IORef (Maybe ScheduledMarker))
  }

#ifndef BG_DEV_TOOLS
{-# INLINE initMarkerScheduler #-}
initMarkerScheduler :: IO (Maybe MarkerScheduler)
initMarkerScheduler = pure Nothing
#else
-- | Parse markers.tsv. Skips header + blank lines. Bad rows are silently
-- skipped (logged to stderr).
loadMarkersFile :: FilePath -> IO [ScheduledMarker]
loadMarkersFile path = do
  exists <- doesFileExist path
  if not exists
    then do
      hPutStrLn stderr $ "[MarkerScheduler] markers file not found: " ++ path
      pure []
    else do
      contents <- readFile path
      let ls = lines contents
          dataLines = case ls of
            (h:rest) | take 14 h == "pcap_frame_num" -> rest
            _                                         -> ls
          parseRow row = case words (map tabToSpace row) of
            [a,b,c,d,e] -> do
              f <- readMaybe a :: Maybe Word32
              s <- readMaybe c :: Maybe Word64
              o <- readMaybe d :: Maybe Word32
              pure ScheduledMarker
                { smFrame = f, smUuid = b, smUpdateSeq = s
                , smOpcode = o, smRole = e
                }
            _ -> Nothing
          tabToSpace '\t' = ' '
          tabToSpace c    = c
          parsed = [ m | row <- dataLines, not (null row)
                       , Just m <- [parseRow row] ]
      pure parsed

-- | Initialize the scheduler. Returns Nothing if env var unset OR if the
-- referenced file is missing/empty.
initMarkerScheduler :: IO (Maybe MarkerScheduler)
initMarkerScheduler = do
  mPath <- lookupEnv "OPENGIRL_GEOMETRY_ORACLE_SCHEDULED_MARKERS"
  case mPath of
    Nothing   -> pure Nothing
    Just ""   -> pure Nothing
    Just path -> do
      ms <- loadMarkersFile path
      if null ms
        then do
          hPutStrLn stderr $ "[MarkerScheduler] empty schedule from: " ++ path
          pure Nothing
        else do
          let pmap = Map.fromList [ ((smUuid m, smUpdateSeq m), m) | m <- ms ]
          pendingR <- newIORef pmap
          countersR <- newIORef Map.empty
          totalR <- newIORef (length ms)
          remainR <- newIORef (length ms)
          lastHitR <- newIORef Nothing
          hPutStrLn stderr $ "[MarkerScheduler] loaded " ++ show (length ms)
                           ++ " markers from " ++ path
          pure (Just (MarkerScheduler pendingR countersR totalR remainR lastHitR))

#endif

-- | Per-terse callback in scheduler mode. Increments the per-UUID
-- update_seq counter; if a pending marker matches (uuid, update_seq),
-- atomically remove it from pending + stash it for consumeNextMarker, and
-- return True. Caller fires triggerOracleExport on True. pcapFrame param
-- retained for future tuple-strict matching but currently unused for
-- match decision — see comment on the Map.lookup below.
isMarkerReached :: MarkerScheduler -> Word32 -> String -> IO Bool
isMarkerReached ms _pcapFrame uuid = do
  newSeq <- atomicModifyIORef' (msCountersRef ms) $ \m ->
    let !s = fromMaybe 0 (Map.lookup uuid m) + 1
    in (Map.insert uuid s m, s)
  -- Lookup by (uuid, seq) ignoring pcap_frame: NetReplay.replayCurrentFrameIdx
  -- as called from inside parseTerseBlob reflects the LAST advanced-to frame,
  -- which can be stale relative to the per-pcap-record advance the marker
  -- was recorded against during pre-pass. The (uuid, seq) tuple alone is
  -- unique per pcap (per-uuid sequence is monotonic + deterministic across
  -- replays), so matching ignoring frame is correct.
  mHit <- atomicModifyIORef' (msPendingRef ms) $ \pmap ->
    case Map.lookup (uuid, newSeq) pmap of
      Just m  -> (Map.delete (uuid, newSeq) pmap, Just m)
      Nothing -> (pmap, Nothing)
  case mHit of
    Just m -> do
      writeIORef (msLastHitRef ms) (Just m)
      pure True
    Nothing -> pure False

-- | Consume the last-hit marker stashed by isMarkerReached. Returns the
-- marker + remaining pending count for caller logging.
consumeNextMarker :: MarkerScheduler -> IO (Maybe (ScheduledMarker, Int))
consumeNextMarker ms = do
  mLast <- atomicModifyIORef' (msLastHitRef ms) (\x -> (Nothing, x))
  case mLast of
    Nothing -> pure Nothing
    Just m  -> do
      rem' <- atomicModifyIORef' (msRemainRef ms)
                (\n -> let !n' = n - 1 in (n', n'))
      pure (Just (m, rem'))
