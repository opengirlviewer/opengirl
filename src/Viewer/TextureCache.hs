{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
-- | Texture download, decode, and upload cache.
-- Downloads SL textures via HTTP, decodes J2K via OpenJPEG,
-- queues them for Vulkan GPU upload via the renderer's texture pipeline.
-- Features:
--   * Persistent J2C disk cache (cache/textures/) — eliminates re-downloads on revisit
--   * Decode/download separation — download slots freed immediately after HTTP,
--     J2K decode runs in a separate QSem-throttled pool
module Viewer.TextureCache
  ( TextureCache
  , BakedRequestResult(..)
  , newTextureCache
  , setFallbackCap
  , setRefitVendorGate
  , setTextureCacheDistMap
  , pushTextureDistances
  , setTextureCacheSizeMap
  , setTextureCacheViewportH
  , setTextureCacheInFrustumSet
  , getTextureCacheInFrustumSet
  , setTextureVramPressure
  , setTextureVramFast
  , setTextureVramDevice
  , setSelfBakedTextures
  , setHudPinnedTextures
  , getTexDiscardHist
  , getResidencyGauge
  , getScreenFloorGauge
    -- M46 R0: read-only inputs for the off-frustum fill census and
    -- first-seen -> target-discard latency instrument.  These snapshots add
    -- no queue, worker, or lock edge; the engine maps use the same ordered
    -- bulk shared-lock reads as the existing TAM census/refit pass.
  , VramFillTextureSnapshot(..)
  , snapshotVramFillDecoded
  , snapshotVramFillTextureState
  , snapshotVramFillTargets
  , screenFloorDiscard
  , bc7BytesFor
    -- TAM INC-2a: the banded residency census (instrument only, zero behaviour).
  , runTamCensus
  , runMapSharpCensus
  , tamCensusEnabled
    -- TAM INC-2c: classification sets for the noConsumer breakdown (instrument only).
  , setTamClassSets
  , requestTextures
  , requestTexturesPrio
  , prioRequestLapsed
  , frameSnapshotsWarm
  , requestEnvironmentTextures
  , requestBakedTextures
  , getTextureCacheGeneration
  , setTexCacheFrame
  , textureCacheStats
  , textureDiskStats
  , textureCacheCensus
  , snapshotResolvedTextures
  , snapshotFailedTextures
  , clearTextureCache
  , dropWaitingTextures
    -- RE-FIT (Increment 3): adaptive-texture re-fit policy.
  , runTextureRefitPass
  , texRefitEnabled
  , getRefitCount
  , sharpenPassEligible
  , refitBatch
  , vramSetPoint
    -- t3 async-refit (2026-07-04): off-render-thread sharpen/selfbake decode.
  , refitAsyncEnabled
  , getRefitAsyncCounters
  , refitDemoteBusy
    -- [ALLOCBRACKET] (2026-07-30): GHC-heap allocation attribution for the
    -- 'tcInflightSince' mutation sites. EXCLUSION-ONLY — see the block above
    -- 'texFetchWorkers' before reading anything it prints.
  , textureAllocBracketReadout
    -- [UPLREJECT-TOTAL] exit-time reject totals by kind (row 69 v3, 2026-12-17).
  , uplRejectFinal
    -- For the Gate's damaged-cache rows (HUNTC 2026-12-22): the real fetches and the real decode-failure path.
  , fetchJ2CData
  , fetchFromUrl
  , noteDecodeFailure
  , texDiskCachePath
  ) where

import Control.Monad (when, unless, forever, foldM, forM_)
import Data.List (sortOn, foldl', intercalate)
import Text.Read (readMaybe)
import Control.Concurrent (threadDelay)
import Control.Concurrent (forkIO)
import GHC.Clock (getMonotonicTime, getMonotonicTimeNSec)
import Control.Concurrent.QSem (QSem, newQSem, waitQSem, signalQSem)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (SomeException, try, bracket_, finally, onException, mask)

import Data.IORef
import GHC.Exts (reallyUnsafePtrEquality#, isTrue#)
-- [ALLOCBRACKET] (2026-07-30): the bracket read + the non-allocating unboxed
-- accumulator slab. 'getAllocationCounter' needs no RTS flag (it is the
-- allocation-limit counter, always maintained), unlike 'GHC.Stats'.
import GHC.Conc (getAllocationCounter)
import GHC.Exts (MutableByteArray#, RealWorld, Int(..), newAlignedPinnedByteArray#,
                 setByteArray#, fetchAddIntArray#, readIntArray#, (*#), (+#))
import GHC.IO (IO(..))
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import Numeric (showFFloat, showHex)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO, unsafeInterleaveIO)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import qualified Viewer.SafeFile as SF
import Foreign (ForeignPtr, withForeignPtr, castPtr, Ptr, nullPtr, mallocBytes, copyBytes, free, peekByteOff, alloca, peek, poke, allocaBytes, plusPtr)
import Foreign.C.Types (CFloat)
import Foreign.Marshal.Array (withArrayLen, allocaArray, peekArray)
import Data.Bits ((.|.), shiftL, shiftR)
import Data.Int (Int64, Int32)
import Data.Word (Word8, Word32, Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Viewer.ReplayHttpClient as HC
import qualified Viewer.QueueMerge as QM
import qualified Viewer.QueueForce as QF   -- PIN_SOLE_FORCER queue writes
import qualified Network.HTTP.Client.TLS as TLS

import LLCommon.UUID (LLUUID(..), uuidBytes, uuidToString, isNull, nullUUID)
import LLImage.OpenJPEG (decodeJ2K, decodeJ2KDiscard)
import Renderer.Types (defaultVfov)
import Renderer.FFI (rendererDemandNumericTexture, rendererGetPendingTextureUploadBytes, rendererGetPendingTextureUploadBytesCap, rendererTextureMarkBake, rendererGetUploadRejectDiag, rendererQueueTextureUpload,rendererQueueTextureUploadJ2C, rendererGpuVendorId, rendererGetTextureResolution, rendererTextureMaxRepeat, rendererSnapshotMaxRepeats, rendererGetPendingTextureUploadCount, rendererSnapshotResolvedTextures, rendererSnapshotInFlightTextures, rendererSnapshotResolution, rendererSnapshotPermanentlyDropped, rendererTextureTryClaim, rendererTextureReleaseClaim, rendererTextureClearClaims, rendererTextureMarkFailed, rendererSnapshotFailedTextures, rendererTextureClearFailed, rendererJ2cDrainCompletions, rendererJ2cSubmit, rendererJ2cStats, rendererSetHudPinnedTextures, rendererDrainTextureDiscardEvents, rendererUpdateTextureDistances)
import Viewer.HttpThrottle (HttpThrottle, withHttpSlot, httpResponseToOffHeapBS, readFileOffHeap)
import qualified Viewer.NetworkReplay as NetReplay
import qualified Viewer.ReplayAssets as RA
import Viewer.DiskCacheCap (noteCacheWrite, noteCacheHit, cacheWriteAdmit, noteCacheWriteFailed)
import Viewer.LaunchManifest (redactCapUrl)
-- REFITSCAN-MT (2026-09-05): the C++ candidate-scan kernel behind runTextureRefitPass.
import Viewer.RefitScanFFI (RefitScanParams(..), RefitScanStats(..), refitScanAbiOk, refitScanRun, refitScanEngineTables)
import qualified Viewer.RefitDemoteQueue as RDQ
import qualified Viewer.Frame.TelPhase as TPH  -- [TELPHASE R5 2026-09-14] diagnostic-cadence de-clustering
-- MAT S3 (2026-10-30): "Sharp material maps" SAVE mode (map-only textures at 1 texel/px).
import Viewer.MapSharp (isMapSaveTexture, mapSaveTextures, mapSharpOn, getMapOnlyTextures)

-- C4 cache-migration: the CacheEntry type (CEFailed-only, the last surviving Haskell
-- texture cache state) is DELETED. C1 had already moved RESOLVED (C0) + IN-FLIGHT/CLAIM
-- (C1) to the engine; C4 moves the terminal-FAIL reason set to the engine too
-- (rendererTextureMarkFailed / rendererSnapshotFailedTextures), so the render thread
-- reads NO Haskell cache TVar. The worker retry-gating reads only the primitive
-- tcAttempts/tcRetryReady (Int/Double — the downgraded residual, retired in C5).

-- | Texture cache: tracks download/decode/upload state per UUID.
-- C4 cache-migration: tcEntries (the worker-only CEFailed map) is RETIRED — the
-- terminal-FAIL reason set moved to the engine (rendererTextureMarkFailed /
-- rendererSnapshotFailedTextures), so the render thread reads no Haskell cache TVar
-- for the failed-exemption. The CacheEntry type is deleted too.
data TextureCache = TextureCache
  { tcManager    :: !HC.Manager
  , tcDownloads  :: !(TVar Int)   -- ^ Active download count (TVar for thread safety)
  , tcDecoded    :: !(IORef Int)  -- ^ Total decoded count
  , tcFailed     :: !(IORef Int)  -- ^ Total failed count
  -- C1 (cache-lineage migration): tcDimensions RETIRED — the engine owns texture
  -- dims (rendererGetTextureResolution); the worker no longer writes a Haskell shadow.
  , tcFallbackCap :: !(IORef String)  -- ^ ViewerAsset cap URL for 403 fallback
  , tcAttempts   :: !(TVar (Map.Map LLUUID Int))  -- ^ Per-UUID attempt count (persists across retries)
  , tcThrottle   :: !HttpThrottle  -- ^ Global HTTP connection limiter
  , tcGeneration :: !(IORef Int)   -- ^ TP generation: bumped on clearTextureCache, stale downloads discarded
  , tcDiskCache  :: !FilePath      -- ^ Disk cache directory for J2C texture data
  , tcDiskHits   :: !(IORef Int)   -- ^ Total disk cache hits
  -- | Total disk cache MISSES (every entry into the HTTP fetch path).
  --
  -- WHY THIS EXISTS (2026-08-01, prerequisite for the on-disk cache cap, task #35):
  -- 'tcDiskHits' has been incremented since the disk cache was written and is read by
  -- NOBODY -- no printer, no consumer, anywhere in the tree. A counter with no reader
  -- is the same dead-instrument class as a guard with no caller, and it left the disk
  -- hit rate -- the exact quantity an eviction policy must not regress -- unobservable.
  --
  -- WHY A MISS COUNTER AND NOT JUST THE HIT COUNT: a hit total alone has no denominator,
  -- so it cannot answer "did eviction hurt?" -- hits fall when the cache gets worse AND
  -- when the session simply requests fewer textures. hits/(hits+misses) separates those.
  -- Counted at the fetch funnel rather than at the branch, so the corrupted-entry
  -- re-download (which IS a miss the policy should see) is included by construction
  -- rather than by remembering to add a third call site.
  , tcDiskMiss   :: !(IORef Int)   -- ^ Total disk cache misses (HTTP fetch path entries)
  , tcDecodeSem  :: !QSem          -- ^ Semaphore limiting concurrent J2K decodes (CPU-bound)
  , tcDistMapRef :: !(IORef (Map.Map LLUUID Float))  -- ^ Slot 3: camera-relative distSq map for nearest-first upload ordering
  , tcInFrustumRef :: !(IORef (Set.Set LLUUID))  -- ^ Session-37 axis-2: set of texture UUIDs whose owners intersect camera frustum (refreshed by OpenGirl every ~60 frames). Drives engine texUploads* in/out counters.
  , tcInFrustumVersionRef :: !(IORef Int)  -- ^ Stamp-reduce (2026-07-05 spike-map row 4): monotonic version bumped by 'setTextureCacheInFrustumSet' ONLY when the published set actually CHANGES (identity re-publishes from the frTex ~8-query-frame republisher do NOT bump — red-team #4). The stamp call site version-stamps its serialized byte buffer against this so a parked/stable camera re-serializes the ~unique set at most once (reduction #3). NOT a residency gate — soft upload/protect hint only.
  , tcRefitVendorGate :: !(IORef Bool)  -- ^ RE-FIT VENDOR GATE (NVJ-DELETE r2, 2026-10-28; was tcNvjAvailable :: Bool). True iff the engine's selected Vulkan device is NVIDIA (vendorID 0x10DE). Gates re-fit ('refitDecodeAndUpload'), sharpen, demote, F2 and the side batch exactly where tcNvjAvailable did; nothing here touches the DECODE route (see 'tcEngineJ2cAvailable'). False from 'newTextureCache' (StageCaches, BEFORE renderer_init selects the device) until 'setRefitVendorGate' runs right after rendererInit; no refit pass runs before the first frame.
  , tcEngineJ2cAvailable :: !Bool  -- ^ INC-1(b-sync): the engine can decode J2C itself. TRUE unconditionally — 'renderer_queue_texture_upload_j2c' now falls back to the engine's own OpenJPEG decoder (renderer_c_api.cpp, '::j2c::decodeToRGBA') when nvJPEG2000 is unavailable, so every box has an engine decode path, not just NVIDIA ones. Opt-OUT via OPENGIRL_ENGINE_J2C=0, which restores the in-process Haskell OpenJPEG decode (the A/B control arm). DELIBERATELY SEPARATE FROM 'tcRefitVendorGate' (was 'tcNvjAvailable'): that flag also gates the re-fit pipeline at ':2050', so reusing it would silently switch re-fit on for the first time on non-NVIDIA hardware — a user-visible rendering change riding a memory fix, with its own byte-uncapped downgrade bucket. One flag, one feature.
  -- Texture pump (2026-06-03, mirrors the mesh pump): persistent workers drain a
  -- distance-sorted queue with inline decode (backpressure) + a wall-clock reaper,
  -- replacing the per-call start-8 model that stranded ~2900 textures at TestVenue.
  , tcNeededQueue   :: !(TVar [LLUUID])               -- ^ distance-sorted nearest-first, republished per frame by requestTextures
  , tcStickyRef     :: !(IORef [(LLUUID, Double)])
    -- ^ [TEXQ-MERGE] the PRIORITY producers' still-needed items ('requestTexturesPrio': the asset-collect arrival
    -- delta, the HUD prefetch, terrain detail). Kept at the queue head across the authoritative full republish
    -- until each is resident / in flight / dropped / terminally failed. Render thread only.
  , tcEnvironmentQueue :: !(TVar [LLUUID])
    -- ^ Event-driven EEP texture lane.  Parcel/region changes publish here so
    -- the per-frame scene republisher cannot overwrite custom celestial assets.
    -- PIN_SOLE_FORCER(env-queue): each writer ('requestEnvironmentTextures', called from
    -- several callback threads) forces every cell before the write ('QF.writeQueue');
    -- the fetch workers only match evaluated cells. Never write this TVar with an
    -- unforced list (2026-11-06: the old @queued ++ added@ left the spine to the workers).
  , tcEnvironmentWanted :: !(TVar (Set.Set LLUUID))
    -- ^ The pictures of the newest environment. No face in the world asks for one of them
    -- again, so after a failed answer or a refused upload it goes back into 'tcEnvironmentQueue' ('environmentAgain').
  -- t3 async-refit (2026-07-04): the render-thread refit pass SELECTS + stamps cooldown +
  -- enqueues strict (uuid,target,distSqF,allowDowngrade,gen) jobs here; a dedicated pool of
  -- 'refitWorker's drains it (disk-read + GPU decode + queueUpload OFF the render thread),
  -- mirroring tcNeededQueue/texFetchWorker but with NO HTTP (re-fit never re-downloads).
  -- PIN_SOLE_FORCER(refit-queue): the writer (hs-render, 'enqueueRefitJobs') forces every
  -- element and every cell before the write ('QF.appendQueue'); the refitWorker pool only
  -- matches evaluated cells. Never write this TVar with an unforced list (2026-11-06: the
  -- old @modifyTVar' (q ++ jobs)@ left the (++) cells to the workers).
  , tcRefitQueue    :: !(TVar [(LLUUID, Int, Float, Word8, Int)])
  , tcGetTexCapRef  :: !(IORef String)                -- ^ worker-visible GetTexture cap (set before each publish)
  , tcInflightSince :: !(IORef (Map.Map LLUUID Double)) -- ^ monotonic-s each in-flight FETCH began (reaper input)
  , tcRetryReady    :: !(IORef (Map.Map LLUUID Double)) -- ^ non-blocking 5s/15s backoff stamp (no threadDelay)
  , tcFrameCounter  :: !(IORef Int)                   -- ^ drives the every-20-frame reaper + every-60-frame telemetry
  -- RE-FIT (Increment 3): adaptive-texture re-fit policy state.
  , tcDecodedDiscardRef :: !(IORef (Map.Map LLUUID Int))
    -- ^ Discard level each RESIDENT texture was last decoded at (uuid → discard;
    -- higher = smaller). Written by the decode path on upload-success; read by
    -- 'runTextureRefitPass' to find textures sharper than current pressure wants,
    -- and by the decode path's sticky floor (don't re-sharpen what re-fit shrank).
  , tcRefitCooldownRef  :: !(IORef (Map.Map LLUUID Int))
    -- ^ Per-uuid last re-fit frame — damps thrash (analog of LOD_SWAP_COOLDOWN).
  -- VRAM residency (Step 2b): inputs to the per-texture screen-space floor.
  , tcSizeMapRef        :: !(IORef (Map.Map LLUUID Float))
    -- ^ Per-texture owning-object world radius (sqrt(sx²+sy²+sz²)/2), folded
    -- alongside 'tcDistMapRef' in OpenGirl's per-frame pass. The re-fit screen-space
    -- floor uses it to estimate each texture's projected on-screen pixel size.
  , tcViewportHRef      :: !(IORef Float)
    -- ^ Client viewport pixel height (Hpx), refreshed per frame. Screen-space floor input.
  -- Ranged texture fetch (Phase A progressive cold-load, 2026-06-11).
  , tcPartialRef        :: !(IORef (Map.Map LLUUID Int))
    -- ^ uuid → byte length of the disk-cached PARTIAL J2C prefix (absent = the
    -- cached bytes are the FULL asset). Mirrors the on-disk @.partial@ sidecar
    -- markers; rebuilt lazily from them on disk hits after a restart. Read by
    -- the decode path (byte-implied discard cap + decode-fail fallback) and the
    -- sharpen pass (bytes-insufficient → full refetch).
  -- C1 review-fix (MAJOR 3 + MAJOR 6): per-frame publish-filter snapshot cache.
  -- requestTextures + requestBakedTextures both build their `needed` filter from the
  -- engine resolved / in-flight / permanently-dropped sets. requestBakedTextures runs
  -- inside a per-avatar forM_ (AssetCollect), so a 50-avatar crowd would take ~150
  -- bulk engine snapshots per asset-collect pass (each snapshotInFlight holds the
  -- claim+pending mutexes, serializing all 8 workers). This cache snapshots the three
  -- sets AT MOST ONCE per render frame (keyed on tcFrameCounter's value) and both
  -- paths reuse them — collapsing the per-avatar + double-per-frame snapshots to ONE
  -- triple per frame. (Int, sets) = (frame the snapshot was taken on, the three sets.)
  -- C4 cache-migration: the per-frame snapshot is now a QUAD (resolved, inflight,
  -- dropped, FAILED). The failed set was the tcEntries CEFailed map (now the engine
  -- terminal-FAILED set, rendererSnapshotFailedTextures) — folded into the same
  -- once-per-frame cache so the per-avatar requestBakedTextures path doesn't re-snapshot.
  , tcSnapCacheRef      :: !(IORef (Int, Set.Set LLUUID, Set.Set LLUUID, Set.Set LLUUID, Set.Set LLUUID))
  -- C1 review-fix (MAJOR 3/6): the CURRENT render frame, written once per asset-collect
  -- pass ('setTexCacheFrame') and used as the snapshot-cache key. Decoupled from
  -- tcFrameCounter (which only advances inside requestTextures, frozen during the
  -- baked-only frames 5-29 → would otherwise serve a stale snapshot across passes).
  , tcRenderFrameRef    :: !(IORef Int)
  , tcForceFullRef      :: !(IORef (Set.Set LLUUID))
    -- ^ uuids whose NEXT fetch must be a FULL fetch (no Range header, bypass a
    -- partial disk entry): scheduled by 'prefixFailFallback' (undecodable
    -- prefix) and 'scheduleRefineRefetch' (sharpen wants more than the prefix
    -- holds). Cleared per-uuid when the full fetch lands. In-memory only — on
    -- restart a pending intent degrades to "ranged fetch again" (prefix-fail
    -- case deletes its bad disk prefix up front, so no stale bytes survive).
  --
  -- BAKE-ADMIT (2026-09-13): the BAKED-texture fetch slots, uuid -> fork start
  -- time.  Bakes used to be admitted against 'tcDownloads', which the 8 texture
  -- PUMP workers also increment and which covers the whole fetch+async-decode
  -- backlog; at a crowded stop that sits at 8..1787, so
  -- @canStart = maxConcurrent - tcDownloads@ was 0 for hundreds of consecutive
  -- frames and heads/mouths never got their HEAD bake (the engine HEADGUARD then
  -- fails open to flat white).  'requestTextures' was moved off that model when it
  -- stranded ~2900 textures; this is the same move for bakes.  A MAP, not a plain
  -- counter, on purpose: insert/delete are idempotent, so balance does not depend
  -- on exactly-once execution, and the timestamps let admission prune a stamp that
  -- somehow outlived its fork (see 'bakeStuckSecs') so the cap can never wedge shut.
  , tcBakeInflight      :: !(TVar (Map.Map LLUUID Double))
  }

-- | Create a new texture cache with a TLS HTTP manager and persistent disk cache.
{-# INLINE newTextureCache #-}
newTextureCache :: HttpThrottle -> IO TextureCache
newTextureCache throttle = do
  mgr <- HC.newManager (TLS.tlsManagerSettings
    { HC.managerConnCount = 16
    , HC.managerResponseTimeout = HC.responseTimeoutMicro (15 * 1000000)  -- 15s timeout
    })
  downloads <- newTVarIO 0
  decoded <- newIORef 0
  failed <- newIORef 0
  fallback <- newIORef ""
  attempts <- newTVarIO Map.empty
  gen <- newIORef 0
  -- Persistent J2C disk cache — survives restarts, eliminates re-downloads
  let cacheDir = "cache/textures"
  createDirectoryIfMissing True cacheDir
  mapM_ (\c -> createDirectoryIfMissing True (cacheDir </> [c]))
    (['0'..'9'] ++ ['a'..'f'])
  diskHits <- newIORef 0
  diskMiss <- newIORef 0
  decodeSem <- newQSem 8  -- 8 concurrent J2K decodes (CPU-bound)
  distMapRef <- newIORef Map.empty
  inFrustumRef <- newIORef Set.empty
  inFrustumVersionRef <- newIORef 0  -- Stamp-reduce: version of the published in-frustum set

  -- NVJ-DELETE r2: the re-fit vendor gate starts CLOSED. The Vulkan device does not
  -- exist yet (this runs at StageCaches, before renderer_init), so the vendor is
  -- read by 'setRefitVendorGate', which OpenGirl.hs calls right after rendererInit.
  refitGateRef <- newIORef False
  -- INC-1(b-sync): the engine decodes J2C itself now (its own OpenJPEG, CPU; the
  -- nvJPEG2000 lane was deleted 2026-10-28), so the decode route is available on EVERY box.
  -- Opt-OUT only: OPENGIRL_ENGINE_J2C=0 restores the Haskell in-process decode,
  -- which is the A/B control arm. Features ship default-ON (CLAUDE.md hard rule).
  engineJ2cEnv <- lookupEnv "OPENGIRL_ENGINE_J2C"
  let engineJ2cAvail = engineJ2cEnv /= Just "0"
  putStrLn $ "[INC1] engine-side J2C decode "
          ++ (if engineJ2cAvail
                then "ON (default; OPENGIRL_ENGINE_J2C=0 for the Haskell CPU decode)"
                else "OFF (OPENGIRL_ENGINE_J2C=0) -- Haskell OpenJPEG in-process decode")
  hFlush stdout
  neededQueue   <- newTVarIO []
  stickyRef     <- newIORef []
  environmentQueue <- newTVarIO []
  environmentWanted <- newTVarIO Set.empty
  refitQueue    <- newTVarIO []            -- t3 async-refit: render→worker job queue
  getTexCapRef  <- newIORef ""
  inflightSince <- newIORef Map.empty
  retryReady    <- newIORef Map.empty
  frameCounter  <- newIORef 0
  decodedDiscardRef <- newIORef Map.empty  -- RE-FIT: uuid → resident discard level
  refitCooldownRef  <- newIORef Map.empty  -- RE-FIT: uuid → last re-fit frame
  sizeMapRef        <- newIORef Map.empty  -- VRAM residency Step 2b: uuid → object radius
  viewportHRef      <- newIORef 0          -- VRAM residency Step 2b: viewport pixel height
  partialRef        <- newIORef Map.empty  -- ranged fetch: uuid → PARTIAL prefix byte length
  -- C1/C4 review-fix: per-frame publish-filter snapshot cache (frame=-1 = empty).
  -- C4: 5-tuple — (frame, resolved, inflight, dropped, FAILED).
  snapCacheRef      <- newIORef (-1, Set.empty, Set.empty, Set.empty, Set.empty)
  renderFrameRef    <- newIORef 0          -- C1 review-fix (MAJOR 3/6): snapshot-cache key
  forceFullRef      <- newIORef Set.empty  -- ranged fetch: uuids whose next fetch must be FULL
  bakeInflight      <- newTVarIO Map.empty -- BAKE-ADMIT: baked-fetch slots, uuid -> fork start time
  putStrLn $ "[TEX] In-process off-heap texture loading with J2C disk cache + decode pool"
  putStrLn $ if rangedFetchEnabled
               then "[TEX] Ranged-prefix fetch ENABLED — first fetch = "
                    ++ show (texPrefixBytes `div` 1024)
                    ++ "KB prefix, sharpen pass refines (OPENGIRL_TEX_PREFIX_KB=0 disables)"
               else "[TEX] Ranged-prefix fetch DISABLED (OPENGIRL_TEX_PREFIX_KB=0)"
  putStrLn "[TEX] J2C decode: OpenJPEG CPU only (nvJPEG2000 lane deleted 2026-10-28); re-fit vendor gate is set after renderer_init"
  hFlush stdout
  let tc = TextureCache
        { tcManager           = mgr
        , tcDownloads         = downloads
        , tcDecoded           = decoded
        , tcFailed            = failed
        , tcFallbackCap       = fallback
        , tcAttempts          = attempts
        , tcThrottle          = throttle
        , tcGeneration        = gen
        , tcDiskCache         = cacheDir
        , tcDiskHits          = diskHits
        , tcDiskMiss          = diskMiss
        , tcDecodeSem         = decodeSem
        , tcDistMapRef        = distMapRef
        , tcInFrustumRef      = inFrustumRef
        , tcInFrustumVersionRef = inFrustumVersionRef
        , tcRefitVendorGate   = refitGateRef
        , tcEngineJ2cAvailable = engineJ2cAvail
        , tcNeededQueue       = neededQueue
        , tcStickyRef         = stickyRef
        , tcEnvironmentQueue  = environmentQueue
        , tcEnvironmentWanted = environmentWanted
        , tcRefitQueue        = refitQueue
        , tcGetTexCapRef      = getTexCapRef
        , tcInflightSince     = inflightSince
        , tcRetryReady        = retryReady
        , tcFrameCounter      = frameCounter
        , tcDecodedDiscardRef = decodedDiscardRef
        , tcRefitCooldownRef  = refitCooldownRef
        , tcSizeMapRef        = sizeMapRef
        , tcViewportHRef      = viewportHRef
        , tcPartialRef        = partialRef
        , tcSnapCacheRef      = snapCacheRef
        , tcRenderFrameRef    = renderFrameRef
        , tcForceFullRef      = forceFullRef
        , tcBakeInflight      = bakeInflight
        }
  -- [UPLGATE] force the config CAFs HERE, on the init thread, before any worker exists: the fetch workers and
  -- hs-render both read them, and no two threads may be the first to force one thunk. Also pins the banner to init.
  -- v4: uplGateBakeOverCap too (uplGateCap's banner forces it first; the seq keeps that true if the banner moves).
  uplGateBakeOverCap `seq` uplGateCap `seq` uplRejectHoldOn `seq` pure ()
  -- Spawn the persistent texture-pump workers (= LL per-host download ceiling).
  mapM_ (\_ -> forkIO (texFetchWorker tc)) [1 .. texFetchWorkers]
  -- t3 async-refit (2026-07-04): spawn the dedicated refit-decode pool alongside the fetch
  -- workers. Kept SMALL (default 2, clamp 1-4) so refit yields GPU decode slots to the 8
  -- fetch workers during cold-load. INERT when OPENGIRL_REFIT_ASYNC=0 (the render-thread
  -- pass never enqueues, so the workers just block at zero CPU on the empty STM queue).
  when refitAsyncEnabled $ do
    mapM_ (\_ -> forkIO (refitWorker tc)) [1 .. refitWorkerCount]
    putStrLn $ "[TEX] Async re-fit ENABLED — " ++ show refitWorkerCount
             ++ " off-render-thread sharpen/selfbake decode worker(s) (OPENGIRL_REFIT_ASYNC=0 disables)"
    hFlush stdout
  pure tc

-- | Set the ViewerAsset fallback capability URL for retrying 403s.
{-# INLINE setFallbackCap #-}
setFallbackCap :: TextureCache -> String -> IO ()
setFallbackCap tc url = writeIORef (tcFallbackCap tc) url

-- | NVJ-DELETE r2 (2026-10-28): open the re-fit vendor gate iff the engine's
-- selected Vulkan device is NVIDIA (vendorID 0x10DE). This is the same population
-- that tcNvjAvailable used to open it for. Call ONCE, on the render thread, right
-- after rendererInit: before that, no device is selected and the engine answers 0.
-- Prints the startup line with the vendor and the gate.
{-# INLINE setRefitVendorGate #-}
setRefitVendorGate :: TextureCache -> IO ()
setRefitVendorGate tc = do
  vid <- rendererGpuVendorId
  let gate = vid == 0x10DE
  writeIORef (tcRefitVendorGate tc) $! gate
  putStrLn $ "[TEX] GPU vendor 0x" ++ showHex vid ""
          ++ (case vid of { 0x10DE -> " (NVIDIA)"; 0x1002 -> " (AMD)"; 0x8086 -> " (Intel)"; 0 -> " (NO DEVICE YET)"; _ -> "" })
          ++ (if gate then " -> re-fit vendor gate ON (re-fit / sharpen / demote / F2 / side)"
                      else " -> re-fit vendor gate OFF (re-fit is NVIDIA-only), own avatar "
                             ++ (if selfTexAnyCardEnabled then "ON" else "OFF (OPENGIRL_SELFTEX_ANYCARD=0)"))
  hFlush stdout

-- | Slot 3: refresh the camera-relative distSq map.
-- OpenGirl's per-frame distMap rebuild calls this so decodeAndUploadJ2K
-- can attach a distance hint to each engine queueUpload, letting the
-- engine drain its pending pool nearest-first instead of by hash bucket.
{-# INLINE setTextureCacheDistMap #-}
setTextureCacheDistMap :: TextureCache -> Map.Map LLUUID Float -> IO ()
setTextureCacheDistMap tc m = writeIORef (tcDistMapRef tc) m

-- | VRAM residency (Step 2b): refresh the per-texture owning-object world-radius
-- map (folded alongside the distSq map in the same OpenGirl pass). The re-fit
-- screen-space floor uses it to estimate each texture's projected on-screen size.
{-# INLINE setTextureCacheSizeMap #-}
setTextureCacheSizeMap :: TextureCache -> Map.Map LLUUID Float -> IO ()
setTextureCacheSizeMap tc m = writeIORef (tcSizeMapRef tc) m

-- | VRAM residency (Step 2b): refresh the client viewport pixel height (Hpx) for
-- the re-fit screen-space floor.
{-# INLINE setTextureCacheViewportH #-}
setTextureCacheViewportH :: TextureCache -> Float -> IO ()
setTextureCacheViewportH tc h = writeIORef (tcViewportHRef tc) h

-- | Session-37 axis-2: refresh the in-frustum texture-UUID set.
-- OpenGirl folds over the post-frustum-cull visible list to collect each
-- visible object's face textures, then calls this. decodeAndUploadJ2K
-- consults the set at upload time and passes the in-frustum bool to the
-- engine, which accumulates the texUploads* counters surfaced via
-- FrameStats_C. Refreshing every ~60 frames is sufficient for diagnostic
-- granularity (1-second staleness on rotating camera).
--
-- Stamp-reduce (2026-07-05 spike-map row 4): the stamp call site now READS this set
-- (via 'getTextureCacheInFrustumSet') as the deduped source for the visible-texture LRU
-- stamp, so the write bumps 'tcInFrustumVersionRef' — but ONLY when the set actually
-- CHANGES (red-team must-fix #4). The frTex publisher re-publishes the IDENTICAL cached
-- set object on non-rebuild reQuery frames (MeshEviction.hs:1670 reads frustTexCacheRef
-- and passes it straight through — the SAME heap object already held here), and during an
-- ORBIT (yeuph's target regime) that is most reQuery frames; an unconditional bump would
-- defeat the serialized-buffer cache exactly there. We gate the bump on an O(1) POINTER
-- identity check (not a structural O(n) Set '==', which would walk the whole set on every
-- identity re-publish): a genuine rebuild (fSet/dSet at :1657/:1665, or the 60-frame
-- `visible`-exact publisher's fresh Set) is a DIFFERENT object ⇒ write + bump ⇒
-- re-serialize; an identity re-publish is the SAME object ⇒ skip both (buffer cache stays
-- warm). 'reallyUnsafePtrEquality#' is false-negative-safe: a spurious "different" (e.g. a
-- structurally-equal fresh Set) only costs one redundant bump / re-serialize, never wrong
-- protection; with the -xn non-moving GC objects don't relocate so it is stable in
-- practice. Parked frames don't call this at all (the eps-skip at :1561 returns early), so
-- the version is frozen and the buffer serializes once.
{-# INLINE setTextureCacheInFrustumSet #-}
setTextureCacheInFrustumSet :: TextureCache -> Set.Set LLUUID -> IO ()
setTextureCacheInFrustumSet tc s = do
  old <- readIORef (tcInFrustumRef tc)
  unless (isTrue# (reallyUnsafePtrEquality# s old)) $ do
    writeIORef (tcInFrustumRef tc) s
    modifyIORef' (tcInFrustumVersionRef tc) (+ 1)
    noteInFrustumHighWater (Set.size s)

-- | [INFRUSTUM-HW] PROTECTED-SET HIGH-WATER WITNESS (2026-07-31, BoxName's M1 review rider).
--
-- This IORef is the whole protection story: OpenGirl serializes it into
-- 'rendererStampVisibleTextures', the ONLY writer of the engine's LRU eviction protection
-- (@m_lastStampInFrustum@). Protection-on-arrival (the M1 fix) does not remove eviction
-- pressure, it MOVES it -- a set that correctly grows is a new RETENTION term in the vram
-- ledger, and an unwitnessed retention term surfaces later as an unexplained ledger line
-- rather than as a decision someone made. So the level is witnessed here, at the single
-- sink, where BOTH publishers (the collect swap and the MeshEviction frTex lane) pass
-- through and neither can bypass it.
--
-- No cap: protection is CORRECTNESS (an under-protected on-screen texture is evicted and
-- drops to white), so the set is never trimmed to hit a number -- the witness is what makes
-- growth visible instead. LEVEL, not event: printed only on a NEW peak, and only when the
-- peak advances by >=5% or >=64 entries, so a set that ratchets up one entry at a time
-- cannot spam. Hard-capped at 'hwMaxPrints' lines for the process lifetime. 'Set.size' is
-- O(1) on Data.Set, so an unprinted call costs one comparison.
{-# NOINLINE inFrustumHwRef #-}
inFrustumHwRef :: IORef (Int, Int)   -- ^ (peak entries, lines printed)
inFrustumHwRef = unsafePerformIO (newIORef (0, 0))

{-# INLINE noteInFrustumHighWater #-}
noteInFrustumHighWater :: Int -> IO ()
noteInFrustumHighWater n = do
  (peak, printed) <- readIORef inFrustumHwRef
  when (n > peak) $ do
    let bigStep = n >= peak + 64 || n * 100 >= peak * 105
        printed' = if bigStep && printed < hwMaxPrints then printed + 1 else printed
    writeIORef inFrustumHwRef (n, printed')
    when (printed' /= printed) $ do
      -- Bytes are the STAMP BUFFER's own cost (16 B/UUID, the exact serialized form
      -- handed to the engine) plus a ~48 B/entry Data.Set node estimate -- the two
      -- terms that actually appear in the host ledger when this set grows.
      putStrLn $ "[INFRUSTUM-HW] peak=" ++ show n
              ++ " entries stampBytes=" ++ show (n * 16)
              ++ " setBytesApprox=" ++ show (n * 48)
              ++ " (protected/in-frustum texture set; LEVEL on new peak,"
              ++ " print " ++ show printed' ++ "/" ++ show hwMaxPrints ++ ")"
      hFlush stdout
  where
    hwMaxPrints = 40 :: Int

-- | Stamp-reduce (2026-07-05 spike-map row 4): read the current published in-frustum
-- texture-UUID set together with its version. The version increments only on an actual
-- set change (see 'setTextureCacheInFrustumSet'), letting the stamp call site cache its
-- serialized byte buffer and re-serialize only when the set genuinely changed. This is a
-- SOFT hint (upload-priority / LRU-protect), never a residency gate; a stale read only
-- protects a slightly older superset for one stamp cadence.
{-# INLINE getTextureCacheInFrustumSet #-}
getTextureCacheInFrustumSet :: TextureCache -> IO (Int, Set.Set LLUUID)
getTextureCacheInFrustumSet tc = do
  v <- readIORef (tcInFrustumVersionRef tc)
  s <- readIORef (tcInFrustumRef tc)
  pure (v, s)

-- | VRAM residency arc (P0): residency GAUGE over the current in-frustum set.
-- Folds tcDecodedDiscardRef (uuid -> resident discard level) across
-- tcInFrustumRef, bucketing each in-frustum UUID by its CURRENT resident discard
-- (0 = full ... 4 = 1/16 and coarser), plus a count of in-frustum UUIDs with NO
-- resident decode (absent = the gray tail). A SNAPSHOT of what is resident NOW,
-- unlike getTexDiscardHist (cumulative lifetime flow). Read-only.
{-# INLINE getResidencyGauge #-}
getResidencyGauge :: TextureCache -> IO (Int, Int, Int, Int, Int, Int)
getResidencyGauge tc = do
  inFr <- readIORef (tcInFrustumRef tc)
  dd   <- readIORef (tcDecodedDiscardRef tc)
  let go (d0,d1,d2,d3,d4,absent) u =
        case Map.lookup u dd of
          Just d -> case max 0 (min 4 d) of
                      0 -> (d0+1,d1,d2,d3,d4,absent)
                      1 -> (d0,d1+1,d2,d3,d4,absent)
                      2 -> (d0,d1,d2+1,d3,d4,absent)
                      3 -> (d0,d1,d2,d3+1,d4,absent)
                      _ -> (d0,d1,d2,d3,d4+1,absent)
          Nothing -> (d0,d1,d2,d3,d4,absent+1)
  pure $! Set.foldl' go (0,0,0,0,0,0) inFr

-- | VRAM residency (Step 2b) telemetry: over the in-frustum resident set, how many
-- textures are still SHARPER than their screen-space target (demote work remaining)
-- vs already AT/below it (done). When sharperThanFloor → 0 while vramFast is STILL
-- over the set-point, the scene is in the "screen-matched-ALL doesn't fit" regime —
-- the signal that priority-demote BELOW the screen floor is needed (vs the bet that
-- everything fits at its screen match). Read-only; mirrors getResidencyGauge.
--
-- C1 (cache-lineage migration): the decoded dims read for nd now comes from the
-- engine (NOT the retired tcDimensions TVar). C1 review-fix (MAJOR 1): via ONE bulk
-- 'rendererSnapshotResolution' (one engine shared_lock) folded into a Map, NOT a
-- per-uuid find()+lock over the in-frustum set — the hot-loop-per-texture-lock the
-- C1 constraint forbade.
{-# INLINE getScreenFloorGauge #-}
getScreenFloorGauge :: TextureCache -> IO (Int, Int)
getScreenFloorGauge tc = do
  inFr    <- readIORef (tcInFrustumRef tc)
  decoded <- readIORef (tcDecodedDiscardRef tc)
  distMap <- readIORef (tcDistMapRef tc)
  sizeMap <- readIORef (tcSizeMapRef tc)
  hpx     <- readIORef (tcViewportHRef tc)
  -- C1 review-fix (MAJOR 1): ONE bulk engine resolution snapshot (one shared_lock),
  -- not a per-in-frustum-uuid find()+lock fold. nd lookups below are pure Map reads.
  engMaxMap <- engResolutionMaxMap
  let go (sharper, atfloor) u =
        case (Map.lookup u decoded, Map.lookup u distMap) of
          (Just cd, Just dsq) ->
            let nd = case Map.lookup u engMaxMap of { Just m | m > 0 -> m * (2 ^ cd); _ -> 0 }
                sf = screenFloorDiscard nd (Map.findWithDefault 0 u sizeMap) hpx dsq
                st = max 0 (min 4 (sf - vramBufferSteps))
            in if cd < st then (sharper+1, atfloor) else (sharper, atfloor+1)
          _ -> (sharper, atfloor)
  pure $! Set.foldl' go (0, 0) inFr

-- | C1 review-fix (MAJOR 1): engine-authoritative native MAX-dim map for the WHOLE
-- resident set, built from ONE bulk resolution snapshot ('rendererSnapshotResolution'
-- = one engine shared_lock), NOT a per-uuid 'rendererGetTextureResolution' find()+lock
-- folded over thousands of UUIDs in a render-thread hot loop (the precise anti-pattern
-- the C1 constraint forbade). Each engine record is (rawUUID, width*height); we map
-- it to max(w,h) ≈ round(sqrt(w*h)). For the common SQUARE power-of-2 SL texture that
-- is EXACT; a non-square texture underestimates max(w,h) (sharper target → more VRAM,
-- the conservative wrong-direction-under-pressure, bounded ~0-1 discard levels, tracked
-- by the C1 oracle's nonSquarePct — a true (w,h) snapshot is the follow-up if it is
-- high). Built once per pass, then a pure Map lookup per uuid (zero per-uuid FFI/lock).
engResolutionMaxMap :: IO (Map.Map LLUUID Int)
engResolutionMaxMap = do
  recs <- rendererSnapshotResolution
  pure $! engResolutionMaxMapFrom recs

-- | REFITSCAN-MT (2026-09-05): the pure half of 'engResolutionMaxMap', split out so
-- 'runTextureRefitPass' can hand the SAME snapshot list to the C++ kernel (poked as
-- (uuid, 'resolutionMaxDim' r) rows in engine order) and build this Map from that same
-- list only on the legacy / oracle / [SharpenSkip] arms. Value-identical to the former
-- inline expression (Map.fromList: a later duplicate key wins — the kernel mirrors that).
engResolutionMaxMapFrom :: [(BS.ByteString, Int)] -> Map.Map LLUUID Int
engResolutionMaxMapFrom recs = Map.fromList [ (LLUUID u, resolutionMaxDim r) | (u, r) <- recs ]

-- | Native max dimension from the engine's resolution record: the exact former
-- @toMax@ (Double sqrt + banker's 'round'), unchanged. Computed HERE, never in C++ —
-- the kernel receives the Int, so no Double rounding is re-derived across the FFI.
resolutionMaxDim :: Int -> Int
resolutionMaxDim r = if r <= 0 then 0 else round (sqrt (fromIntegral r :: Double)) :: Int

-- ===========================================================================
-- TAM INC-2a — THE BANDED RESIDENCY CENSUS.  INSTRUMENT ONLY.
-- ===========================================================================
-- Prices ONE number, `f`, which the admission design
-- (_ADMISSION_DESIGN_2026-08-04.md sec 1.4) makes the gate on its whole ladder:
--
--     f = the fraction of resident texture BYTES carried at a discard level
--         SHARPER than the screen can actually resolve.
--
--     f >= 0.35  -> one demotion level on that pool yields the ~26% saving the
--                   22-24 block operating point needs. Admission is real.
--     f in [0.18,0.35) -> partial lever, pressure-responsive only.
--     f <  0.18  -> admission is dead ALONGSIDE eviction: at this crowd size on
--                   this card the texture footprint is a HARDWARE bound, not a
--                   policy bound. That is a rail-5 finding, not a thing to dig at.
--
-- WHY THIS IS PURE HASKELL AND TOUCHES NO ENGINE EXPORT. Every input already
-- exists on the render thread, and 'runTextureRefitPass' (:3522) already joins
-- exactly these maps every few frames to pick re-fit victims. This is that same
-- join, read-only, byte-weighted, banded, on a 300-frame cadence. Nothing is
-- written, no threshold/residency/eviction decision is read or touched, and the
-- engine export table is untouched (so no import-lib regeneration).
--
-- THE BYTE MODEL, and its validity gate. 'rendererSnapshotResolution' gives
-- (uuid, w*h) for every RESIDENT engine image — the texel count at the level it
-- is actually resident at. BC7 is 1 byte/texel at mip 0 and the chain adds 1/4
-- per level, capped at MAX_BC7_MIPS = 6 (resource_manager.h:1293). The engine's
-- own [BC7-AUDIT] block (texture_manager.cpp:1243) independently computes the
-- SAME footprint from vkGetImageMemoryRequirements and reported analytic-vs-true
-- agreement to 0.4%. Both lines print on the same mod-300 cadence, so
-- **liveMB here vs trueMB there is this census's validity gate, printed side by
-- side every time.** If they disagree by more than a few percent, this census is
-- void and nothing downstream may cite it.
--
-- THREE INDEPENDENT LIVENESS CHECKS, all on the measurement leg itself, so the
-- design's "force one texture and prove the census moves" NEGCTL costs no leg:
--   1. ARITHMETIC — `fNeg1=` recomputes f with every screen floor shifted +1.
--      It MUST rise well above `f` (a uniform +1 makes almost everything
--      demotable at delta>=1, i.e. 0.75 of its bytes). If fNeg1 ~= f the
--      delta/demotable arithmetic is dead and the census is void.
--   2. INPUT COVERAGE — `covDist/covRad/covRes` are the fraction of the resident
--      set with a known distance, a nonzero owner radius, and an engine
--      resolution. A census whose screen floors are all computed from missing
--      inputs would still pass check 1; it cannot pass this one. Near-zero
--      covRad means screenFloorDiscard is returning its degenerate 0 and every
--      delta is structurally 0 -- f would read low FOR THE WRONG REASON, which
--      is the one failure mode that could fake a rail-5 verdict.
--   3. BYTE MODEL — liveMB vs the engine's [BC7-AUDIT] trueMB, above.
--
-- BANDING. Distance bands use the RAW physical distance (the same 24/48/96 m
-- breaks as 'computeDiscardLevel'), because that is the axis the design's
-- fossil prediction (sec 1.5) is stated on. The SCREEN FLOOR is computed on the
-- foliage-repeat-boosted distance, exactly as the shipping refit pass does, so
-- the floors here are the floors the system would really target -- not a
-- prettier parallel model.
--
-- 2026-09-22 (opus55-diagoff): DEFAULT-OFF, opt-IN @OPENGIRL_TAM_CENSUS=1@. It is a
-- diagnostic census (read-only, INSTRUMENT ONLY above), it ran every 300 frames on the
-- render thread of every leg and of the owner's play, and the CPU-arc audit
-- (memory/_OPUS55_CPU_ARC_AUDIT_2026-09-22.md s6, L3 table) lists it among the default-ON
-- diagnostics whose cadence frames hold most of the >150 ms frames. Diagnostics may
-- default off; nothing this gate controls feeds a decision.
tamCensusEnabled :: Bool
tamCensusEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_TAM_CENSUS"
  pure (v == Just "1")
{-# NOINLINE tamCensusEnabled #-}

-- ---------------------------------------------------------------------------
-- TAM INC-2c: noConsumer CLASSIFICATION SETS. INSTRUMENT ONLY.
--
-- INC-2a established that ~80% of resident BYTES have no entry in 'tcDistMapRef'
-- and are therefore invisible to 'runTextureRefitPass' -- the only post-fetch
-- quality reviser. It could not say WHICH textures those are. These five sets are
-- the classification inputs for that breakdown.
--
-- THE POINT OF THE SET CHOICE: every one of them is a value the phase-59 collect
-- swap ALREADY has bound at the moment it calls 'setTextureCacheDistMap'. Nothing
-- here folds, filters or recomputes anything; the publisher is five whole-Set
-- 'writeIORef's of existing bindings. So the instrument cannot perturb the swap it
-- is measuring, which is the property INC-2a's frame-time control had to establish
-- the expensive way.
--
-- The load-bearing pair is 'reqTex' vs the dist map. 'csTex' (the request set) is
-- built from raw TE textures + GLTF baseColor + PER-FACE GLTF OVERRIDES; 'csDist'
-- is built from raw TE + mesh + matId + inner mat textures + sculptId and
-- OMITS the per-face overrides (app/OpenGirl.hs:1843-1844 vs the collect oracle's
-- own comment at app/OpenGirl.hs:1866, which names the omission). A resident uuid
-- in 'reqTex' but not in the dist map is therefore a texture the viewer asked for,
-- got, and then could not key -- the writer gap itself, isolated at zero cost.
--
-- THREAD MODEL: identical to 'selfBakedTexRef' -- whole-Set replacement from the
-- render thread (the collect swap), snapshot reads from the render thread (the
-- census, mod-300). A stale read mis-labels a texture for one census sample and
-- self-corrects at the next swap. Empty sets (pre-first-swap) => every resident
-- texture classes as 'orphan', which is the honest answer before the scene is
-- known and is visibly distinguishable from a real all-orphan result.
{-# NOINLINE tamClassAvTexRef #-}
tamClassAvTexRef :: IORef (Set.Set LLUUID)     -- csAvTex: avatar + attachment TE textures
tamClassAvTexRef = unsafePerformIO (newIORef Set.empty)

{-# NOINLINE tamClassBakedRef #-}
tamClassBakedRef :: IORef (Set.Set LLUUID)     -- bakedUUIDs: the baked-TE-index UUIDs
tamClassBakedRef = unsafePerformIO (newIORef Set.empty)

{-# NOINLINE tamClassReqTexRef #-}
tamClassReqTexRef :: IORef (Set.Set LLUUID)    -- csTex: request set (INCLUDES overrides)
tamClassReqTexRef = unsafePerformIO (newIORef Set.empty)

-- M46 R0 shares these already-materialised classification sets with the TAM
-- census. Keep publishing them when either observer is enabled, while the
-- joint opt-out restores the pre-instrument five-write no-op.
{-# NOINLINE vramFillClassSetsEnabled #-}
vramFillClassSetsEnabled :: Bool
vramFillClassSetsEnabled = unsafePerformIO $ do
  allFill <- lookupEnv "OPENGIRL_FILL"
  lag     <- lookupEnv "OPENGIRL_FILL_LAG"
  pure (allFill /= Just "0" && lag /= Just "0")

{-# NOINLINE tamClassSculptRef #-}
tamClassSculptRef :: IORef (Set.Set LLUUID)    -- csSculpt ids
tamClassSculptRef = unsafePerformIO (newIORef Set.empty)

{-# NOINLINE tamClassMatRef #-}
tamClassMatRef :: IORef (Set.Set LLUUID)       -- csMat: GLTF material ASSET ids
tamClassMatRef = unsafePerformIO (newIORef Set.empty)

-- | Publish the census classification sets. Called from the phase-59 collect swap
-- beside 'setTextureCacheDistMap', with the bindings that block already holds.
-- Whole-Set replacement, no allocation beyond the five pointer writes. No-op when
-- both the TAM census and M46 R0 are disabled, so the joint opt-out is free.
setTamClassSets
  :: Set.Set LLUUID   -- ^ csAvTex     (avatar / attachment textures)
  -> Set.Set LLUUID   -- ^ bakedUUIDs  (baked-TE-index UUIDs)
  -> Set.Set LLUUID   -- ^ csTex       (request set, includes per-face overrides)
  -> Set.Set LLUUID   -- ^ sculpt ids
  -> Set.Set LLUUID   -- ^ csMat       (material asset ids)
  -> IO ()
setTamClassSets avTex baked reqTex sculpt mats =
  when (tamCensusEnabled || vramFillClassSetsEnabled) $ do
    writeIORef tamClassAvTexRef  avTex
    writeIORef tamClassBakedRef  baked
    writeIORef tamClassReqTexRef reqTex
    writeIORef tamClassSculptRef sculpt
    writeIORef tamClassMatRef    mats

-- | Bulk engine resolution snapshot keeping BOTH the raw texel count and the
-- derived max-dim. ONE 'rendererSnapshotResolution' call = one engine
-- shared_lock, the same discipline 'engResolutionMaxMap' holds (it throws the
-- raw texel count away; the census needs it for the byte model).
engResolutionCensusMap :: IO (Map.Map LLUUID (Int, Int))
engResolutionCensusMap = do
  recs <- rendererSnapshotResolution
  let toRec r | r <= 0    = (0, 0)
              | otherwise = (r, round (sqrt (fromIntegral r :: Double)) :: Int)
  pure $! Map.fromList [ (LLUUID u, toRec r) | (u, r) <- recs ]

-- | Analytic BC7 device-byte footprint from texel count + max dimension.
-- 1 B/texel at mip 0, chain factor sum(4^-m) over the capped mip count.
{-# INLINE bc7BytesFor #-}
bc7BytesFor :: Int -> Int -> Double
bc7BytesFor texels maxDim
  | texels <= 0 = 0
  | otherwise   = fromIntegral texels * chain
  where
    natMips = if maxDim <= 1 then 1
              else (floor (logBase 2 (fromIntegral maxDim :: Double)) + 1) :: Int
    mips    = max 1 (min 6 natMips)
    chain   = sum [ 1 / (4 ^^ m) | m <- [0 .. mips - 1] ] :: Double

-- | One band's accumulators. Strict fields — this folds over the whole
-- resident set and must not build thunks on the render thread.
data TamBandAcc = TamBandAcc
  { tbN      :: !Int      -- ^ textures in band
  , tbBytes  :: !Double   -- ^ resident bytes (BC7 model)
  , tbMeasB  :: !Double   -- ^ of those, bytes whose screen floor is REAL (dist+radius known)
  , tbAtFl   :: !Int      -- ^ already at (or coarser than) the screen floor
  , tbAb1    :: !Int      -- ^ exactly one level sharper than the screen resolves
  , tbAb2    :: !Int      -- ^ two or more levels sharper
  , tbDemo   :: !Double   -- ^ bytes recoverable by demoting to the screen floor
  , tbDemoH  :: !Double   -- ^ same, holding one level of HEADROOM back (what 2b takes)
  , tbDemoN1 :: !Double   -- ^ NEGCTL: same, with every screen floor shifted +1
  , tbLvlSum :: !Double   -- ^ sum of resident discard levels (for the mean)
  }

tamBandZero :: TamBandAcc
tamBandZero = TamBandAcc 0 0 0 0 0 0 0 0 0 0

-- | MAT S3 [MAT-MAPS-CENSUS] (lane-MAT 2026-10-30): the "Sharp material maps" SAVE
-- mode's correctness COUNTER (Envy's ALPHA-ruling form: a counter, not an eye). Over the
-- RESIDENT map-only textures (Viewer.MapSharp's mirror of AssetCollect's set), each
-- texture's current discard against its RAW 1-texel-per-pixel screen floor -- the same
-- inputs as 'runTamCensus' and the re-fit pass (foliage-repeat boosted; self-baked and
-- HUD-pinned rows skipped):
--   sharper    = resident SHARPER than the raw floor (SAVE should hold this near 0 once
--                the scene has loaded);
--   atFloor / coarser;
--   unmeasured = no distance or radius key, so the floor is unknown (never counted as
--                either side, the census's own 'measurable' distinction);
--   MiB        = BC7-model bytes ('bc7BytesFor').
-- Printed in BOTH modes, so a SHARP run is its own control: there 'sharper' is the
-- one-step headroom, the W1 witness's hist bin +1. Read-only. mod-600 from the eviction
-- loop beside [TAM-CENSUS].
--
-- DEFAULT-OFF, opt-IN @OPENGIRL_MAT_MAPS_CENSUS=1@ on the gate legs (Envy's S3 ruling,
-- 2026-10-30): it takes the same bulk snapshots as 'runTamCensus' (resolution + max
-- repeats + Map builds on hs-render), and that census went default-off on 09-22 because
-- its cadence frames held most of the >150 ms frames ('tamCensusEnabled'). A diagnostic;
-- nothing in play reads it.
{-# NOINLINE mapSharpCensusEnabled #-}
mapSharpCensusEnabled :: Bool
mapSharpCensusEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MAT_MAPS_CENSUS"
  pure (v == Just "1")

runMapSharpCensus :: TextureCache -> Int -> IO ()
runMapSharpCensus tc frameCount = when mapSharpCensusEnabled $ do
  mapOnly <- getMapOnlyTextures
  sharp   <- mapSharpOn
  decoded <- readIORef (tcDecodedDiscardRef tc)
  let mapsDec = Map.restrictKeys decoded mapOnly
      modeS   = if sharp then "SHARP" else "SAVE"
      mibS b  = showFFloat (Just 1) (b / 1048576) ""
  if Map.null mapsDec
    then putStrLn $ "[MAT-MAPS-CENSUS] f=" ++ show frameCount ++ " mode=" ++ modeS
                 ++ " mapOnlySet=" ++ show (Set.size mapOnly) ++ " resident=0"
    else do
      distMap <- readIORef (tcDistMapRef tc)
      sizeMap <- readIORef (tcSizeMapRef tc)
      hpx     <- readIORef (tcViewportHRef tc)
      selfBk  <- readIORef selfBakedTexRef
      hudPin  <- readIORef hudPinnedTexRef
      resMap  <- engResolutionCensusMap
      repMap  <- engMaxRepeatMap
      let repBoostSq u = let b = max 1.0 (min 32.0 (Map.findWithDefault 0 u repMap)) in b * b
          -- class: 0 sharper than the raw floor, 1 at it, 2 coarser, 3 unmeasured
          rowOf (u, cd) =
            let (texels, maxDim) = Map.findWithDefault (0, 0) u resMap
                radius = Map.findWithDefault 0 u sizeMap
                bytes  = bc7BytesFor texels maxDim
                cls = case Map.lookup u distMap of
                  Just rawDsq | radius > 0 && hpx > 0 && maxDim > 0 ->
                    let sf = screenFloorDiscard (maxDim * (2 ^ cd)) radius hpx (rawDsq / repBoostSq u)
                    in if cd < sf then 0 else if cd == sf then 1 else 2
                  _ -> 3 :: Int
            in (texels > 0, cls, bytes)
          rows  = [ (c, b) | (u, cd) <- Map.toList mapsDec
                           , not (Set.member u selfBk || Set.member u hudPin)
                           , let (live, c, b) = rowOf (u, cd), live ]
          cnt k = length [ () | (c, _) <- rows, c == k ]
          byt k = sum [ b | (c, b) <- rows, c == k ]
      putStrLn $ "[MAT-MAPS-CENSUS] f=" ++ show frameCount ++ " mode=" ++ modeS
              ++ " mapOnlySet=" ++ show (Set.size mapOnly) ++ " resident=" ++ show (length rows)
              ++ " sharper=" ++ show (cnt 0) ++ " atFloor=" ++ show (cnt 1)
              ++ " coarser=" ++ show (cnt 2) ++ " unmeasured=" ++ show (cnt 3)
              ++ " sharperMiB=" ++ mibS (byt 0)
              ++ " residentMiB=" ++ mibS (sum (map snd rows))
  hFlush stdout

-- | Run the banded residency census and print it. Read-only. Called on a
-- mod-300 cadence from the eviction loop's telemetry block, matching the
-- engine's [BC7-AUDIT]/[TEX-AUDIT] cadence so the cross-check lands on the
-- same frame.
runTamCensus :: TextureCache -> Int -> IO ()
runTamCensus tc frameCount = when tamCensusEnabled $ do
  decoded  <- readIORef (tcDecodedDiscardRef tc)
  distMap  <- readIORef (tcDistMapRef tc)
  sizeMap  <- readIORef (tcSizeMapRef tc)
  hpx      <- readIORef (tcViewportHRef tc)
  inFr     <- readIORef (tcInFrustumRef tc)
  selfBk   <- readIORef selfBakedTexRef
  hudPin   <- readIORef hudPinnedTexRef
  resMap   <- engResolutionCensusMap
  repMap   <- engMaxRepeatMap
  let -- foliage-repeat boost, verbatim from runTextureRefitPass (:3617-ish) so
      -- the screen floors here are the ones the shipping policy would target.
      repBoostSq u = let b = max 1.0 (min 32.0 (Map.findWithDefault 0 u repMap))
                     in b * b
      bandOf dsq | dsq < 576   = 0 :: Int   -- < 24 m
                 | dsq < 2304  = 1          -- 24-48 m
                 | dsq < 9216  = 2          -- 48-96 m
                 | otherwise   = 3          -- >= 96 m
      recover b d = b * (1 - (1 / (4 ^^ d)))          -- bytes freed by demoting d levels
      clamp02 x = max 0 (min 2 x) :: Int
      step (!bands, !nStale, !nDist, !nRad, !pinB, !grewB, !ofN, !ofB, !ofD) (u, cd) =
        let (texels, maxDim) = Map.findWithDefault (0, 0) u resMap
        in if texels <= 0
             -- Haskell believes this uuid resident; the engine has no live image
             -- for it. Reported, never counted -- a large value means the two
             -- residency views have diverged and the census is suspect.
             then (bands, nStale + 1, nDist, nRad, pinB, grewB, ofN, ofB, ofD)
             else
               let bytes  = bc7BytesFor texels maxDim
                   pinned = Set.member u selfBk || Set.member u hudPin
                   mDsq   = Map.lookup u distMap
                   radius = Map.findWithDefault 0 u sizeMap
                   bandIx = maybe 4 bandOf mDsq        -- 4 = noConsumer (no distance)
                   -- screen floor on the boosted distance, as the refit pass does
                   sf = case mDsq of
                          Nothing      -> 0
                          Just rawDsq  ->
                            screenFloorDiscard (maxDim * (2 ^ cd)) radius hpx
                                               (rawDsq / repBoostSq u)
                   dRaw = if pinned then 0 else clamp02 (sf - cd)
                   dHed = if pinned then 0 else clamp02 ((sf - 1) - cd)
                   -- NEGCTL must live on the SAME population as f, or its ratio is
                   -- against a different denominator and means nothing. A
                   -- non-measurable texture has sf = 0 by default, so an unguarded
                   -- +1 shift would hand it a free level and push fNeg1 above 1.
                   dNg1 = if pinned || not measurable then 0
                          else clamp02 ((sf + 1) - cd)
                   -- MEASURABLE = the screen floor was computed from real inputs.
                   -- Without a distance, screenFloorDiscard returns its degenerate
                   -- 0 and dRaw is 0 BY CONSTRUCTION, not by measurement. Such a
                   -- texture must never be counted as "atFloor" -- that reads as
                   -- "correctly sized" and is the exact misreading this instrument
                   -- exists to prevent. It is counted, its bytes are counted, and
                   -- it is excluded from every quality statistic.
                   measurable = case mDsq of { Just _ -> radius > 0; Nothing -> False }
                   acc0 = Map.findWithDefault tamBandZero bandIx bands
                   acc1 = acc0 { tbN      = tbN acc0 + 1
                               , tbBytes  = tbBytes acc0 + bytes
                               , tbMeasB  = tbMeasB acc0 + (if measurable then bytes else 0)
                               , tbAtFl   = tbAtFl acc0 + (if measurable && dRaw == 0 then 1 else 0)
                               , tbAb1    = tbAb1  acc0 + (if dRaw == 1 then 1 else 0)
                               , tbAb2    = tbAb2  acc0 + (if dRaw >= 2 then 1 else 0)
                               , tbDemo   = tbDemo acc0 + recover bytes dRaw
                               , tbDemoH  = tbDemoH acc0 + recover bytes dHed
                               , tbDemoN1 = tbDemoN1 acc0 + recover bytes dNg1
                               , tbLvlSum = tbLvlSum acc0 + fromIntegral cd
                               }
                   -- FOSSIL PROXY (design sec 1.5): the resident level is COARSER
                   -- than the current distance band alone would ask for => the
                   -- nearest consumer has moved TOWARD us since fetch; the
                   -- converse (band coarser than resident level) means it moved
                   -- AWAY and the texture is now over-sharp for where it sits.
                   -- Proxy, not ground truth: fetch-time pressure boost is
                   -- confounded in. Labelled as a proxy on the output line.
                   grew = case mDsq of
                            Just rawDsq -> computeDiscardLevel rawDsq 0.0 > cd
                            Nothing     -> False
                   inFrustum = Set.member u inFr
               in ( Map.insert bandIx acc1 bands
                  , nStale
                  , nDist + (if Map.member u distMap then 1 else 0)
                  , nRad  + (if radius > 0 then 1 else 0)
                  , pinB  + (if pinned then bytes else 0)
                  , grewB + (if grew then bytes else 0)
                  , ofN   + (if inFrustum then 0 else 1 :: Int)
                  , ofB   + (if inFrustum then 0 else bytes)
                  , ofD   + (if inFrustum then 0 else recover bytes dRaw)
                  )
      (bandMap, nStale', nDist', nRad', pinnedB, grewBytes, outFrN, outFrB, outFrD) =
        foldl' step (Map.empty, 0 :: Int, 0 :: Int, 0 :: Int,
                     0 :: Double, 0 :: Double, 0 :: Int, 0 :: Double, 0 :: Double)
               (Map.toList decoded)
      mb x    = x / (1024 * 1024) :: Double
      f2 x    = showFFloat (Just 2) x ""
      f3 x    = showFFloat (Just 3) x ""
      bandName 0 = "0-24m"
      bandName 1 = "24-48m"
      bandName 2 = "48-96m"
      bandName 3 = "96m+"
      bandName _ = "noConsumer"
      accs    = Map.elems bandMap
      totN    = sum (map tbN accs)
      totB    = sum (map tbBytes accs)
      totD    = sum (map tbDemo accs)
      totDH   = sum (map tbDemoH accs)
      totDN1  = sum (map tbDemoN1 accs)
      totLvl  = sum (map tbLvlSum accs)
      totMeas = sum (map tbMeasB accs)
      ratio n d = if d > 0 then n / d else 0 :: Double
  forM_ (Map.toList bandMap) $ \(ix, a) ->
    putStrLn $ "[TAM-CENSUS] f=" ++ show frameCount
            ++ " band=" ++ bandName ix
            ++ " n=" ++ show (tbN a)
            ++ " bytesMB=" ++ f2 (mb (tbBytes a))
            ++ " atFloor=" ++ show (tbAtFl a)
            ++ " above1=" ++ show (tbAb1 a)
            ++ " above2plus=" ++ show (tbAb2 a)
            ++ " measurableMB=" ++ f2 (mb (tbMeasB a))
            ++ " demotableMB=" ++ f2 (mb (tbDemo a))
            ++ " bandF=" ++ f3 (ratio (tbDemo a) (tbMeasB a))
  putStrLn $ "[TAM-CENSUS] f=" ++ show frameCount
          ++ " TOTAL n=" ++ show totN
          ++ " liveMB=" ++ f2 (mb totB)
          ++ " demotableMB=" ++ f2 (mb totD)
          -- READ THESE THREE TOGETHER OR NOT AT ALL.
          --   f          = demotable / ALL resident bytes. A texture with no
          --                distance input contributes 0 to the numerator and its
          --                full weight to the denominator, so f is a STRICT LOWER
          --                BOUND, floored by whatever covBytes is missing.
          --   fMeasured  = demotable / the bytes whose screen floor is REAL. This
          --                is the design's f, over the population it could be
          --                computed on.
          --   covBytes   = what fraction of resident BYTES that population is.
          -- f is only the design's decision variable when covBytes is near 1.
          -- Below ~0.9 the gate is NOT satisfiable and no verdict may be taken
          -- from f -- least of all the "admission is dead, hardware bound" one,
          -- which a low covBytes manufactures for free.
          ++ " measurableMB=" ++ f2 (mb totMeas)
          ++ " covBytes=" ++ f3 (ratio totMeas totB)
          ++ " f=" ++ f3 (ratio totD totB)
          ++ " fMeasured=" ++ f3 (ratio totD totMeas)
          ++ " fHeadroom1=" ++ f3 (ratio totDH totMeas)
          ++ " fNeg1=" ++ f3 (ratio totDN1 totMeas)
          ++ " pinnedMB=" ++ f2 (mb pinnedB)
          ++ " distGrewMB=" ++ f2 (mb grewBytes)
          ++ " meanLevel=" ++ f2 (ratio totLvl (fromIntegral (max 1 totN)))
          ++ " stale=" ++ show nStale'
          ++ " covDist=" ++ f3 (ratio (fromIntegral nDist') (fromIntegral (max 1 totN)))
          ++ " covRad=" ++ f3 (ratio (fromIntegral nRad') (fromIntegral (max 1 totN)))
          ++ " covRes=" ++ f3 (ratio (fromIntegral totN) (fromIntegral (max 1 (Map.size decoded))))
          ++ " outFrN=" ++ show outFrN
          ++ " outFrMB=" ++ f2 (mb outFrB)
          ++ " outFrDemotableMB=" ++ f2 (mb outFrD)
          ++ " inFrSetN=" ++ show (Set.size inFr)
  -- TAM INC-2c: name the never-keyed class. Deliberately a SECOND fold over the
  -- same snapshots rather than more accumulators bolted onto the one above --
  -- the INC-2a fold is a validated instrument and stays byte-identical. Cost is
  -- one extra pass over ~2k entries on a mod-300 frame.
  runTamNoKeyBreakdown frameCount decoded distMap inFr selfBk hudPin resMap
  hFlush stdout

-- | One classification bucket of the never-keyed population.
data TamClassAcc = TamClassAcc
  { tcaN     :: !Int
  , tcaB     :: !Double
  , tcaInFrN :: !Int
  , tcaInFrB :: !Double
  }

tamClassZero :: TamClassAcc
tamClassZero = TamClassAcc 0 0 0 0

-- | TAM INC-2c -- THE NEVER-KEYED BREAKDOWN. Instrument only, read-only.
--
-- INC-2a's verdict: ~80% of resident BYTES have no entry in 'tcDistMapRef', so
-- 'screenFloorDiscard' returns its degenerate 0 for them and 'runTextureRefitPass'
-- -- the ONLY post-fetch quality reviser in the viewer -- can never consider them.
-- INC-2a could not say what they ARE. This does.
--
-- The classification is ORDERED and EXCLUSIVE so the buckets TILE: every
-- never-keyed texture lands in exactly one, and the bucket totals must reproduce
-- the census's own 'band=noConsumer' n and bytesMB. That equality is the
-- breakdown's validity gate and is printed on the CHECK line -- if it does not
-- hold, the two folds disagree about the resident set and nothing here may be
-- cited. The RAW (non-exclusive) membership counts are printed alongside so the
-- overlap the ordering hides stays visible.
--
-- Bucket order is chosen so the most specific claim wins:
--   selfBake < hudPin < otherBake < avTex < sculpt < matAsset < reqOnly < orphan
--
-- 'reqOnly' is the one that matters. It means: the viewer ASKED for this texture
-- (it is in 'csTex', the request set) and it is resident, but the collect sweep
-- never wrote a distance under its key. That is the writer gap, not aging --
-- 'orphan' is the aging class (resident, no live scene reference at all).
-- 'hudPin' should come back at or near ZERO: the swap injects dist 0 for pinned
-- HUD textures at app/OpenGirl.hs:11745-11749, so a nonzero hudPin bucket means
-- that injection is not reaching the published map and is a finding in itself.
runTamNoKeyBreakdown
  :: Int
  -> Map.Map LLUUID Int              -- ^ resident: uuid -> discard level
  -> Map.Map LLUUID Float            -- ^ the published distance map
  -> Set.Set LLUUID                  -- ^ in-frustum texture set
  -> Set.Set LLUUID                  -- ^ self-baked
  -> Set.Set LLUUID                  -- ^ HUD-pinned
  -> Map.Map LLUUID (Int, Int)       -- ^ engine resolution census
  -> IO ()
runTamNoKeyBreakdown frameCount decoded distMap inFr selfBk hudPin resMap = do
  avTexS  <- readIORef tamClassAvTexRef
  bakedS  <- readIORef tamClassBakedRef
  reqTexS <- readIORef tamClassReqTexRef
  sculptS <- readIORef tamClassSculptRef
  matS    <- readIORef tamClassMatRef
  let className :: Int -> String
      className 0 = "selfBake"
      className 1 = "hudPin"
      className 2 = "otherBake"
      className 3 = "avTex"
      className 4 = "sculpt"
      className 5 = "matAsset"
      className 6 = "reqOnly"
      className _ = "orphan"
      -- ORDERED + EXCLUSIVE. Most specific claim wins; see the ordering note above.
      classOf u
        | Set.member u selfBk  = 0 :: Int
        | Set.member u hudPin  = 1
        | Set.member u bakedS  = 2
        | Set.member u avTexS  = 3
        | Set.member u sculptS = 4
        | Set.member u matS    = 5
        | Set.member u reqTexS = 6
        | otherwise            = 7
      -- Size histogram on the never-keyed population. The INC-2a mean (0.64 MB)
      -- was the only shape evidence available and a mean cannot distinguish
      -- "all 0.64 MB" from "half 0.02 MB, half 1.3 MB" -- which are different
      -- defects. Buckets are powers of 4 because BC7 mip levels are.
      sizeBucket b | b <  65536      = 0 :: Int   -- < 64 KB
                   | b <  262144     = 1          -- 64 KB - 256 KB
                   | b < 1048576     = 2          -- 256 KB - 1 MB
                   | b < 4194304     = 3          -- 1 MB - 4 MB
                   | otherwise       = 4          -- >= 4 MB
      bucketName 0 = "lt64K"
      bucketName 1 = "64K-256K"
      bucketName 2 = "256K-1M"
      bucketName 3 = "1M-4M"
      bucketName _ = "ge4M"
      step (!cls, !hist, !raw) (u, _cd) =
        let (texels, maxDim) = Map.findWithDefault (0, 0) u resMap
        in if texels <= 0 || Map.member u distMap
             -- stale (engine has no image) or KEYED -- neither is our population.
             -- Skipping the stale entries here exactly as the INC-2a fold does is
             -- what makes the tiling check meaningful.
             then (cls, hist, raw)
             else
               let bytes  = bc7BytesFor texels maxDim
                   ix     = classOf u
                   inF    = Set.member u inFr
                   a0     = Map.findWithDefault tamClassZero ix cls
                   a1     = a0 { tcaN     = tcaN a0 + 1
                               , tcaB     = tcaB a0 + bytes
                               , tcaInFrN = tcaInFrN a0 + (if inF then 1 else 0)
                               , tcaInFrB = tcaInFrB a0 + (if inF then bytes else 0)
                               }
                   hb     = sizeBucket bytes
                   h0     = Map.findWithDefault (0 :: Int, 0 :: Double) hb hist
                   h1     = (fst h0 + 1, snd h0 + bytes)
                   -- RAW, NON-EXCLUSIVE membership. The ordered classOf above
                   -- hides overlap (a bake that is also in csAvTex reports only as
                   -- a bake); these five counters say how big the overlap is, so
                   -- the class table can never be read as five disjoint causes
                   -- when it is really one cause wearing five labels.
                   (rAv, rBk, rRq, rSc, rMt) = raw
                   raw' = ( rAv + (if Set.member u avTexS  then 1 else 0 :: Int)
                          , rBk + (if Set.member u bakedS  then 1 else 0 :: Int)
                          , rRq + (if Set.member u reqTexS then 1 else 0 :: Int)
                          , rSc + (if Set.member u sculptS then 1 else 0 :: Int)
                          , rMt + (if Set.member u matS    then 1 else 0 :: Int) )
               in (Map.insert ix a1 cls, Map.insert hb h1 hist, raw')
      (clsMap, histMap, (rawAv, rawBk, rawRq, rawSc, rawMt)) =
        foldl' step (Map.empty, Map.empty, (0, 0, 0, 0, 0)) (Map.toList decoded)
      mb x = x / (1024 * 1024) :: Double
      f2 x = showFFloat (Just 2) x ""
      f3 x = showFFloat (Just 3) x ""
      accs = Map.elems clsMap
      totN = sum (map tcaN accs)
      totB = sum (map tcaB accs)
      ratio n d = if d > 0 then n / d else 0 :: Double
  forM_ (Map.toList clsMap) $ \(ix, a) ->
    putStrLn $ "[TAM-NOKEY] f=" ++ show frameCount
            ++ " class=" ++ className ix
            ++ " n=" ++ show (tcaN a)
            ++ " bytesMB=" ++ f2 (mb (tcaB a))
            ++ " shareB=" ++ f3 (ratio (tcaB a) totB)
            ++ " inFrN=" ++ show (tcaInFrN a)
            ++ " inFrMB=" ++ f2 (mb (tcaInFrB a))
            ++ " meanKB=" ++ f2 (ratio (tcaB a) (fromIntegral (max 1 (tcaN a))) / 1024)
  forM_ (Map.toList histMap) $ \(ix, (n, b)) ->
    putStrLn $ "[TAM-NOKEY] f=" ++ show frameCount
            ++ " size=" ++ bucketName ix
            ++ " n=" ++ show n
            ++ " bytesMB=" ++ f2 (mb b)
            ++ " shareB=" ++ f3 (ratio b totB)
  -- CHECK LINE. 'noKeyN'/'noKeyMB' MUST equal the census's band=noConsumer n and
  -- bytesMB. They are computed by a different fold over the same snapshots, so
  -- agreement is a real cross-check and disagreement voids the breakdown.
  -- 'rawSum - totN' is the overlap the ordered classification absorbed.
  putStrLn $ "[TAM-NOKEY] f=" ++ show frameCount
          ++ " CHECK noKeyN=" ++ show totN
          ++ " noKeyMB=" ++ f2 (mb totB)
          ++ " residentN=" ++ show (Map.size decoded)
          ++ " distMapN=" ++ show (Map.size distMap)
          ++ " rawAv=" ++ show rawAv
          ++ " rawBake=" ++ show rawBk
          ++ " rawReq=" ++ show rawRq
          ++ " rawSculpt=" ++ show rawSc
          ++ " rawMat=" ++ show rawMt
          ++ " setAvN=" ++ show (Set.size avTexS)
          ++ " setBakeN=" ++ show (Set.size bakedS)
          ++ " setReqN=" ++ show (Set.size reqTexS)
          ++ " setSculptN=" ++ show (Set.size sculptS)
          ++ " setMatN=" ++ show (Set.size matS)

-- | FOLIAGE-REPEAT: bulk max-TE-repeat map for the refit/sharpen pass (one engine
-- lock per pass, same discipline as 'engResolutionMaxMap'). Empty until faces emit.
engMaxRepeatMap :: IO (Map.Map LLUUID Float)
engMaxRepeatMap = do
  recs <- rendererSnapshotMaxRepeats
  pure $! engMaxRepeatMapFrom recs

-- | REFITSCAN-MT (2026-09-05): the pure half of 'engMaxRepeatMap' (same split, same
-- reason as 'engResolutionMaxMapFrom'). Value-identical to the former inline expression.
engMaxRepeatMapFrom :: [(BS.ByteString, Float)] -> Map.Map LLUUID Float
engMaxRepeatMapFrom recs = Map.fromList [ (LLUUID u, r) | (u, r) <- recs ]

-- ===========================================================================
-- M46 R0 -- read-only texture state for Viewer.Frame.VramFill.
-- ===========================================================================

-- | One coherent render-thread snapshot for the R0 fill census.  The Haskell
-- maps are whole-map IORef reads.  The resolution and repeat maps are the same
-- two bulk engine snapshots, in the same order, already used by 'runTamCensus';
-- each takes and releases its existing engine shared lock before the next call.
-- No new lock is introduced and no two locks are held together.
data VramFillTextureSnapshot = VramFillTextureSnapshot
  { vftsDecodedDiscard :: !(Map.Map LLUUID Int)
  , vftsDistSq         :: !(Map.Map LLUUID Float)
  , vftsRadius         :: !(Map.Map LLUUID Float)
  , vftsViewportH      :: !Float
  , vftsResolution     :: !(Map.Map LLUUID (Int, Int))
    -- ^ Current resident @(texels, maxDimension)@ from the engine.
  , vftsMaxRepeat      :: !(Map.Map LLUUID Float)
  , vftsInFrustum      :: !(Set.Set LLUUID)
  , vftsRequestTex     :: !(Set.Set LLUUID)
  , vftsAvatarTex      :: !(Set.Set LLUUID)
  , vftsBakedTex       :: !(Set.Set LLUUID)
  }

-- | Cheap per-pass readiness snapshot.  PIN_RENDER: one IORef read, with no
-- engine call and no forcing beyond the already-strict map spine.
snapshotVramFillDecoded :: TextureCache -> IO (Map.Map LLUUID Int)
snapshotVramFillDecoded tc = readIORef (tcDecodedDiscardRef tc)
{-# INLINE snapshotVramFillDecoded #-}

-- | Full read-only census snapshot.  PIN_RENDER + the existing PIN_ENGINE
-- shared-read path; it performs no admission or residency mutation.
snapshotVramFillTextureState :: TextureCache -> IO VramFillTextureSnapshot
snapshotVramFillTextureState tc = do
  decoded <- readIORef (tcDecodedDiscardRef tc)
  distMap <- readIORef (tcDistMapRef tc)
  sizeMap <- readIORef (tcSizeMapRef tc)
  hpx     <- readIORef (tcViewportHRef tc)
  resMap  <- engResolutionCensusMap
  repMap  <- engMaxRepeatMap
  inFr     <- readIORef (tcInFrustumRef tc)
  reqTex   <- readIORef tamClassReqTexRef
  avTex    <- readIORef tamClassAvTexRef
  bakedTex <- readIORef tamClassBakedRef
  pure $! VramFillTextureSnapshot decoded distMap sizeMap hpx resMap repMap
           inFr reqTex avTex bakedTex
{-# INLINE snapshotVramFillTextureState #-}

-- | Resolve the shipping in-frustum target for the requested resident UUIDs.
-- The result is @(currentDiscard, targetDiscard)@.  A UUID absent from the
-- result is not honestly measurable yet (no resident image or no distance
-- key), so the latency instrument keeps it pending instead of manufacturing a
-- target from the tcDistMap hole.  The formulas mirror 'runTextureRefitPass'.
snapshotVramFillTargets
  :: TextureCache -> Set.Set LLUUID -> IO (Map.Map LLUUID (Int, Int))
snapshotVramFillTargets _ wanted | Set.null wanted = pure Map.empty
snapshotVramFillTargets tc wanted = do
  snap     <- snapshotVramFillTextureState tc
  vramP    <- getTextureVramPressure
  vramFast <- getTextureVramFast
  selfBk   <- readIORef selfBakedTexRef
  hudPin   <- readIORef hudPinnedTexRef
  let pressureFloor
        | not vramResidencyEnabled = 0
        | vramFast >= 0.90         = 3
        | vramFast >= 0.86         = 2
        | vramFast >= vramSetPoint = 1
        | otherwise                = 0
      repBoostSq u =
        let b = max 1.0 (min 32.0 (Map.findWithDefault 0 u (vftsMaxRepeat snap)))
        in b * b
      targetFor u cd rawDsq decodedMax =
        let dsq = rawDsq / repBoostSq u
            nativeDim = decodedMax * (2 ^ cd)
            screenFloor = screenFloorDiscard nativeDim
                            (Map.findWithDefault 0 u (vftsRadius snap))
                            (vftsViewportH snap) dsq
            screenTarget = max 0 (min 4 (screenFloor - vramBufferSteps))
            fillsScreen = screenTarget <= 0
            targetOn = max screenTarget
              (if fillsScreen && vramFast < refitSevereVramP then 0 else pressureFloor)
            distanceTarget = computeDiscardLevel dsq vramP
            targetOff = max pressureFloor
              (if vramP >= refitSevereVramP then min 4 (distanceTarget + 1)
                                            else distanceTarget)
        in if Set.member u selfBk || Set.member u hudPin
             then 0
             else if vramResidencyEnabled then targetOn else targetOff
      rows =
        [ (u, (cd, targetFor u cd rawDsq maxDim))
        | u <- Set.toList wanted
        , Just cd <- [Map.lookup u (vftsDecodedDiscard snap)]
        , Just rawDsq <- [Map.lookup u (vftsDistSq snap)]
        , Just (_, maxDim) <- [Map.lookup u (vftsResolution snap)]
        , maxDim > 0
        ]
  pure $! Map.fromList rows
{-# INLINE snapshotVramFillTargets #-}

-- | C1: single-uuid engine-authoritative native max-dim (one find()+shared_lock). For
-- the WORKER-thread decode-path sticky-clamp ONLY — one lookup per texture decode, NOT
-- a render-thread fold over the resident set (that path uses the bulk
-- 'engResolutionMaxMap'). max(w,h) ≈ round(sqrt(w*h)); 0 = engine has no resident handle.
engNativeMaxOne :: LLUUID -> IO Int
engNativeMaxOne uuid = do
  r <- fromIntegral <$> BS.useAsCString (uuidBytes uuid) (\p -> rendererGetTextureResolution (castPtr p))
  pure $! if r == 0 then 0 else round (sqrt (fromIntegral (r :: Int) :: Double))

-- | C1 review-fix (MAJOR 3/6): record the CURRENT render frame as the snapshot-cache
-- key. Called ONCE at the top of each asset-collect pass (requestAssetDownloads) so
-- the snapshot triple refreshes exactly once per render frame regardless of which
-- request paths fire (baked-only frames 5-29 advance the key too — tcFrameCounter
-- alone would freeze the snapshot across those passes). Cheap IORef write.
{-# INLINE setTexCacheFrame #-}
setTexCacheFrame :: TextureCache -> Int -> IO ()
setTexCacheFrame tc f = writeIORef (tcRenderFrameRef tc) $! f   -- forced on hs-render: refitWorker reads it ([REFIT-DEMOTE] latency)

-- | C1 review-fix (MAJOR 3 + MAJOR 6): the per-frame publish-filter snapshot triple
-- (engine resolved / in-flight / permanently-dropped sets), taken AT MOST ONCE per
-- render frame and cached. Both requestTextures (once/frame) and requestBakedTextures
-- (once PER AVATAR inside AssetCollect's forM_) call this; without the cache a
-- 50-avatar crowd took ~150 bulk engine snapshots per asset-collect pass on the render
-- thread (each snapshotInFlight serializes all 8 fetch workers while it copies the
-- claim+pending sets). The cache key is the render frame (tcRenderFrameRef, set once
-- per pass by setTexCacheFrame); the FIRST caller this frame pays the three FFI
-- snapshots and every other caller (the other 49 avatars + the same-frame
-- requestTextures) gets the cached sets for free. dropped is subtracted to kill the
-- permanent-drop churn (MAJOR 2) — a uuid the engine gave up on is excluded like resolved.
-- C4: returns the QUAD (resolved, inflight, dropped, FAILED). The failed set is the
-- engine terminal-FAILED set (rendererSnapshotFailedTextures) — the former tcEntries
-- CEFailed map, now engine-owned. Folded into the same once-per-frame cache.
getFrameSnapshots :: TextureCache -> IO (Set.Set LLUUID, Set.Set LLUUID, Set.Set LLUUID, Set.Set LLUUID)
getFrameSnapshots tc = do
  frame <- readIORef (tcRenderFrameRef tc)
  (cachedFrame, r, i, d, fl) <- readIORef (tcSnapCacheRef tc)
  if cachedFrame == frame
    then pure (r, i, d, fl)
    else do
      resolved <- Set.fromList . map LLUUID <$> rendererSnapshotResolvedTextures
      inflight <- Set.fromList . map LLUUID <$> rendererSnapshotInFlightTextures
      dropped  <- Set.fromList . map LLUUID <$> rendererSnapshotPermanentlyDropped
      failedS  <- Set.fromList . map LLUUID <$> rendererSnapshotFailedTextures
      writeIORef (tcSnapCacheRef tc) (frame, resolved, inflight, dropped, failedS)
      pure (resolved, inflight, dropped, failedS)

-- | [DL-1b] census (lane-HPC 2026-11-20): True when this render frame's snapshot quad is already
-- cached, i.e. a 'getFrameSnapshots' call now is free. Two ref reads, no FFI. Render thread.
{-# INLINE frameSnapshotsWarm #-}
frameSnapshotsWarm :: TextureCache -> IO Bool
frameSnapshotsWarm tc = do
  frame <- readIORef (tcRenderFrameRef tc)
  (cachedFrame, _, _, _, _) <- readIORef (tcSnapCacheRef tc)
  pure (cachedFrame == frame)

-- | Request textures that are not yet cached.
-- Takes the GetTexture capability URL and a list of texture UUIDs to fetch.
-- Starts up to maxConcurrent new downloads. Returns count of new requests started.
{-# INLINE requestTextures #-}
requestTextures :: TextureCache -> String -> [LLUUID] -> Int -> IO Int
requestTextures tc getTexCap uuids n = requestTexturesMode False tc getTexCap uuids n

-- | [TEXQ-MERGE] (lane B 2026-10-01; memo P/_LANEB_PROTECTED_WAITERS_2026-09-30.md cause 2, Envy [66aba8]).
-- A PRIORITY publish: the asset-collect arrival delta, the HUD prefetch, terrain detail. 'requestTextures'
-- REPLACES the one shared worker queue, and four producers called it: the arrival delta and the full republish in
-- the same asset-collect pass (AssetCollect), the HUD prefetch on every collect pass (OpenGirl), terrain every 24
-- frames while pending (Terrain). Whichever ran last won, so (a) a full republish from the cached list wiped
-- the arrivals the delta had just queued, (b) a delta- or HUD-only publish on a frame without a full republish
-- wiped the whole scene list (for a HUD wearer the HUD list filters to EMPTY once resident, so every collect pass
-- emptied the queue), and the pipeline sat idle with wanted textures unrequested until the next republish.
-- Measured on live legs (both arms): on-frustum avatars within DD with every missing texture 'notreq', nothing
-- in flight and an empty queue, until the next full republish.
-- Now a priority publish PREPENDS (its still-needed items first, the rest of the queue after), and its items are
-- kept at the head across the next full republish until each is resident / in flight / dropped / failed.
-- Opt-out OPENGIRL_TEXQ_MERGE=0 (every publish replaces, as before).
{-# INLINE requestTexturesPrio #-}
requestTexturesPrio :: TextureCache -> String -> [LLUUID] -> Int -> IO Int
requestTexturesPrio tc getTexCap uuids n = requestTexturesMode True tc getTexCap uuids n

{-# NOINLINE texQMergeOn #-}
texQMergeOn :: Bool
texQMergeOn = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_TEXQ_MERGE"

-- | [TEXQ] census, LEG-ONLY (default OFF, OPENGIRL_TEXQ_CENSUS=1; delete at arc close): O(queue) per publish.
{-# NOINLINE texQCensusOn #-}
texQCensusOn :: Bool
texQCensusOn = unsafePerformIO $ (== Just "1") <$> lookupEnv "OPENGIRL_TEXQ_CENSUS"

-- | [TEXQ] census counters (both arms): items that a publish took OUT of the queue while still wanted (in the latest
-- full list or this publish, and not resident / in flight / dropped / failed), and publishes that left the queue
-- EMPTY with nothing in flight while wanted items remained (the idle-pipeline signature).
data TexQStats = TexQStats { tqPub :: !Int, tqPrio :: !Int, tqWiped :: !Int, tqIdleWanted :: !Int, tqWantedMax :: !Int
                           , tqPrioFetchedNotInFull :: !Int, tqPrioFetched :: !Int }

{-# NOINLINE texQStatsRef #-}
texQStatsRef :: IORef TexQStats
texQStatsRef = unsafePerformIO (newIORef (TexQStats 0 0 0 0 0 0 0))

-- | The last full republish's input (for the census "wanted" set; replace and merge arms alike).
{-# NOINLINE texQLastFullRef #-}
texQLastFullRef :: IORef (Set.Set LLUUID)
texQLastFullRef = unsafePerformIO (newIORef Set.empty)

-- | Census only: the priority items published and still needed (cleared on TP with the queue).
{-# NOINLINE texQPrioWantedRef #-}
texQPrioWantedRef :: IORef (Set.Set LLUUID)
texQPrioWantedRef = unsafePerformIO (newIORef Set.empty)

-- | The cache's fetch gate: not resident, not in flight, not permanently dropped (the upload pipeline gave up), and
-- not a terminal failure still in its backoff or over the lifetime retry cap. A retry-ready failure FALLS THROUGH
-- (re-published for re-attempt). Shared by 'requestTexturesMode' (its needed / stillNeeded filter) and
-- 'prioRequestLapsed', so a re-request can never disagree with the queue about what is fetchable.
-- C4: the "is this a failure?" test is engine-set membership (failedS) instead of the retired tcEntries CEFailed
-- lookup; the attempts/backoff gate stays the worker-written primitive residual.
{-# INLINE fetchWanted #-}
fetchWanted :: Set.Set LLUUID -> Set.Set LLUUID -> Set.Set LLUUID -> Set.Set LLUUID
            -> Map.Map LLUUID Int -> Map.Map LLUUID Double -> Map.Map LLUUID UplHold -> Double -> LLUUID -> Bool
fetchWanted resolved inflight dropped failedS attemptCounts retryReady uplHold now u =
  not (Set.member u resolved) && not (Set.member u inflight) && not (Set.member u dropped)
  && not (Set.member u failedS
          && ( Map.findWithDefault 0 u attemptCounts >= maxRetries
            || now < Map.findWithDefault 0 u retryReady ))
  && not (uplHeld uplHold now u)   -- [UPLREJECT-HOLD] a backpressure reject waits out its short hold
  where maxRetries = 8 :: Int  -- C4-fix: lifetime cap (was 3). Safe at 8 now that markFailed
                               -- stamps exponential backoff (~8min total span) so retries
                               -- spread out instead of re-fetching every frame; covers a
                               -- longer transient-403 burst before giving up.

-- | [PARTICLE-SPRITE] (lane-PARTICLES 2026-11-15, Envy READ 94fb3b89). Of @uuids@, the ones a priority requester
-- should (re)issue NOW: the cache would fetch them ('fetchWanted') AND no live priority request holds them
-- ('QM.stickyHolds'). A 'requestTexturesPrio' item is NOT persistent: it sits in the sticky set for at most
-- 'QM.stickyMaxAgeS' (30 s) unless republished, and it leaves earlier once it is no longer needed (in flight,
-- resident, failed). After that, a full republish that does not list it drops it from the queue, and a failed
-- fetch is retried only if someone publishes it again after the backoff ('handleTexFetchFailure'). So the cache's
-- own events decide a re-request: a fetch failure whose backoff ended, a stuck claim the reaper released, a 30 s
-- sticky expiry without a fetch, a TP clear. A caller that asks only for these re-asks on those events and never
-- on a frame count. Permanently dropped / over-cap items are never returned, nor items the workers would refuse to
-- claim ('claimGate': 3 failed attempts, below the publish filter's 8), which would otherwise come back every 30 s.
-- Opt-out OPENGIRL_TEXQ_MERGE=0 returns [] (there a priority publish REPLACES the whole queue, and no sticky set is
-- kept, so a requester would re-issue every frame and wipe the scene queue).
-- Cost: three ref reads + the quad-free tests; the per-pass snapshot quad ('getFrameSnapshots', cached; no new FFI)
-- only when an item passes them. Render thread (PIN_RENDER; the gate filter is FREE, inline).
-- [RQ-a] (lane-HPSCENE 2026-11-23; paper C8E11903, Envy READ 628E2502): the quad is taken LAZILY ('QM.lapsedPick').
-- The claim gate and the sticky hold need no quad, and only 'fetchWanted' reads it, so the quad runs only when some
-- item passes the quad-free tests. Same list, same order (QuickChecked; the leg oracle compares it per call). Before
-- RQ-a a sprite behind a closed claim gate (3 failed fetches) cost the quad every frame until a TP: ~0.92 ms/f on the
-- 1700 on the TestVenue replay (a sprite the recording lacks). Reads now come before the quad instead of after it; none of
-- the five was atomic with another before either. Opt-out OPENGIRL_PRIOLAPSE_LAZY=0 = the quad first, as before.
prioRequestLapsed :: TextureCache -> [LLUUID] -> IO [LLUUID]
prioRequestLapsed tc uuids
  | not texQMergeOn = pure []
  | not prioLapseLazyOn = do
      (resolved, inflight, dropped, failedS) <- getFrameSnapshots tc
      attemptCounts <- atomically $ readTVar (tcAttempts tc)
      retryReady <- readIORef (tcRetryReady tc)
      uplHold <- readIORef uplRejectHoldRef
      sticky <- readIORef (tcStickyRef tc)
      now <- getMonotonicTime
      let wanted = fetchWanted resolved inflight dropped failedS attemptCounts retryReady uplHold now
      pure [ u | u <- uuids, not (isNull u), wanted u, claimGate attemptCounts retryReady now u
               , not (QM.stickyHolds now sticky u) ]
  | otherwise = do
      attemptCounts <- atomically $ readTVar (tcAttempts tc)
      retryReady <- readIORef (tcRetryReady tc)
      uplHold <- readIORef uplRejectHoldRef
      sticky <- readIORef (tcStickyRef tc)
      now <- getMonotonicTime
      let gate u = not (isNull u) && claimGate attemptCounts retryReady now u && not (QM.stickyHolds now sticky u)
          wantedFrom (resolved, inflight, dropped, failedS) =
            fetchWanted resolved inflight dropped failedS attemptCounts retryReady uplHold now
      QM.lapsedPick gate (wantedFrom <$> getFrameSnapshots tc) uuids

-- | [RQ-a] opt-out OPENGIRL_PRIOLAPSE_LAZY=0: 'prioRequestLapsed' takes the snapshot quad first, as before RQ-a.
{-# NOINLINE prioLapseLazyOn #-}
prioLapseLazyOn :: Bool
prioLapseLazyOn = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_PRIOLAPSE_LAZY"

requestTexturesMode :: Bool -> TextureCache -> String -> [LLUUID] -> Int -> IO Int
requestTexturesMode prio tc getTexCap uuids _maxConcurrent = do
  -- Texture PUMP (2026-06-03): publish the distance-sorted needed list to the worker
  -- queue (the 8-worker pool naturally rate-limits to ~8 in-flight), instead of the
  -- old start-8-minus-active model that stranded ~2900 textures.
  -- Workers decode INLINE (backpressure) + a wall-clock reaper recovers any stuck
  -- in-flight claim. maxConcurrent is superseded by the pool size.
  --
  -- C1 (cache-lineage migration): the render-side `needed` filter is now
  -- ENGINE-AUTHORITATIVE — the render thread no longer reads tcEntries for the
  -- RESOLVED or IN-FLIGHT classes (those are the cold-load [MIP-BLIT] AV surface).
  --   needed = validUUIDs
  --          MINUS engineResolved   (C0 bulk m_textureMap snapshot, completion-time)
  --          MINUS engineInFlight   (C1 bulk: claim set ∪ pending uploads/downgrades —
  --                                  covers the WHOLE fetch→decode→queued window that
  --                                  the deleted CEUploaded/CEDownloading used to mark)
  --          MINUS enginePermDropped (C1 review-fix MAJOR 2: the upload pipeline gave
  --                                  up after MAX_UPLOAD_ATTEMPTS — a quiet permanent
  --                                  strand, NOT a forever re-fetch/re-decode churn)
  --          MINUS terminalFailedNotRetryable (the CEFailed fold the render thread
  --                                  ALREADY does — the C0-accepted exception).
  -- Subtracting engineInFlight is what prevents the re-decode storm: a decoded-but-
  -- not-yet-uploaded texture (the ceil(N/32)-frame drain window) stays in the claim
  -- set / pending-uploads until processQueue flips m_textureMap, so it is NOT
  -- re-published → not re-fetched → not re-decoded.
  -- INC-2b: apply the async pool's terminal outcomes BEFORE `needed` is derived
  -- below. Ordering is load-bearing: a completion that lands after the filter has
  -- already run leaves its texture looking un-uploaded for one more frame, which
  -- re-publishes it and re-fetches it — the re-decode storm the C1 filter exists
  -- to prevent. Empty (and free) until Inc-2c gives the pool a caller.
  drainJ2cCompletions tc
  let validUUIDs = filter (not . isNull) uuids
  now <- getMonotonicTime
  frame <- readIORef (tcFrameCounter tc)
  modifyIORef' (tcFrameCounter tc) (+ 1)
  -- C1/C4 review-fix: one cached snapshot QUAD per frame (shared with the per-avatar
  -- requestBakedTextures calls in the same asset-collect pass). C4: + the engine
  -- terminal-FAILED set (the former tcEntries CEFailed map).
  (resolved, inflight, dropped, failedS) <- getFrameSnapshots tc
  attemptCounts <- atomically $ readTVar (tcAttempts tc)
  retryReady <- readIORef (tcRetryReady tc)
  uplHold <- readIORef uplRejectHoldRef   -- [UPLREJECT-HOLD]
  -- The fetch gate ('fetchWanted', shared with 'prioRequestLapsed').
  let wanted = fetchWanted resolved inflight dropped failedS attemptCounts retryReady uplHold now
      needed = filter wanted validUUIDs
  writeIORef (tcGetTexCapRef tc) getTexCap   -- workers read the cap; set before publish
  -- [TEXQ-MERGE] publish (see 'requestTexturesPrio'). stillNeeded = the same filter as 'needed', for items carried
  -- over from the sticky set / the previous queue.
  let stillNeeded = wanted
      neededSet = Set.fromList needed
  -- The rules live in 'Viewer.QueueMerge' (pure; QuickChecked by texqmerge-selftest). Render thread only.
  sticky0 <- readIORef (tcStickyRef tc)
  oldQ <- if texQMergeOn
    then do
      old <- atomically $ readTVar (tcNeededQueue tc)
      let (q', s') = if prio then QM.publishPrio stillNeeded now sticky0 old needed
                             else QM.publishFull stillNeeded now sticky0 needed
      writeIORef (tcStickyRef tc) s'
      -- A worker may pop between the read and this write and see the item again; its engine claim (the C1 atomic)
      -- fails and it skips, exactly as the replace path's re-offer of an in-flight item always did.
      atomically $ writeTVar (tcNeededQueue tc) q'
      pure old
    else atomically $ do
      old <- readTVar (tcNeededQueue tc)
      writeTVar (tcNeededQueue tc) (QM.publishReplace needed)
      pure old
  -- [TEXQ] census (leg-only, OPENGIRL_TEXQ_CENSUS=1, both arms): what this publish took out of the queue while
  -- still wanted (in the last full list or this publish, and not resident / in flight / dropped / failed), and
  -- publishes that left the queue EMPTY with nothing in flight while wanted items remained.
  when texQCensusOn $ do
    unless prio $ writeIORef texQLastFullRef (Set.fromList validUUIDs)
    lastFull <- readIORef texQLastFullRef
    -- every priority item ever published and still needed: a delta arrival absent from a stale full list is
    -- WANTED (the cause-2 loss), so the replace arm's wipe of it must count
    pw0 <- readIORef texQPrioWantedRef
    let pwAll = if prio then Set.union pw0 neededSet else pw0
        pw = Set.filter stillNeeded pwAll
        -- priority items that left because they were FETCHED (in flight / resident), and of those the ones absent
        -- from the latest full list (Envy: the "wasted fetch" term; HUD and terrain items are never in the scene
        -- list, so this counts them too - read it against prioFetched)
        fetched = Set.filter (\u -> Set.member u inflight || Set.member u resolved) (pwAll `Set.difference` pw)
        fetchedNotInFull = Set.size (fetched `Set.difference` lastFull)
    writeIORef texQPrioWantedRef pw
    newQ <- atomically $ readTVar (tcNeededQueue tc)
    let newSet = Set.fromList newQ
        wantedNow u = (Set.member u lastFull || Set.member u pw || Set.member u neededSet) && stillNeeded u
        wiped = length [ u | u <- oldQ, not (Set.member u newSet), wantedNow u ]
        wantedN = Set.size (Set.filter stillNeeded lastFull) + Set.size (pw `Set.difference` lastFull)
        idle = null newQ && Set.null inflight && wantedN > 0
    modifyIORef' texQStatsRef $ \s -> s { tqPub = tqPub s + 1, tqPrio = tqPrio s + (if prio then 1 else 0)
                                        , tqWiped = tqWiped s + wiped
                                        , tqIdleWanted = tqIdleWanted s + (if idle then 1 else 0)
                                        , tqWantedMax = max (tqWantedMax s) wantedN
                                        , tqPrioFetched = tqPrioFetched s + Set.size fetched
                                        , tqPrioFetchedNotInFull = tqPrioFetchedNotInFull s + fetchedNotInFull }
    when (frame `mod` 120 == 0 && frame > 0) $ do
      s <- readIORef texQStatsRef
      stickyN <- length <$> readIORef (tcStickyRef tc)
      putStrLn $ "[TEXQ] mode=" ++ (if texQMergeOn then "merge" else "replace")
              ++ " publishes=" ++ show (tqPub s) ++ " prio=" ++ show (tqPrio s)
              ++ " wiped=" ++ show (tqWiped s) ++ " idleWanted=" ++ show (tqIdleWanted s)
              ++ " wantedMax=" ++ show (tqWantedMax s) ++ " sticky=" ++ show stickyN
              ++ " prioFetched=" ++ show (tqPrioFetched s) ++ " prioFetchedNotInFull=" ++ show (tqPrioFetchedNotInFull s)
              ++ " queue=" ++ show (length newQ)
      hFlush stdout
  when (frame `mod` 20 == 0 && frame > 0) (reapStuckTextures tc now)
  -- INC-2c §8: the SPARSE backstop sample. This clock counts asset-collect passes,
  -- NOT rendered frames — measured on the first leg, it had not reached 60 after
  -- 300 s while 250 engine decodes had already run, so the dense trend rides the
  -- decode counter in 'noteAsyncEntry' instead. This gate stays because it fires in
  -- the SYNC arm too, where the entry sampler never runs: without it, a control leg
  -- and a broken instrument both produce no line at all.
  when (frame > 0 && (frame == 5 || frame `mod` 20 == 0)) (noteAsyncTrend tc "frame" frame)
  when (frame `mod` 60 == 0 && frame > 0) $ do
    (dn, up, fl) <- textureStateHistogram tc
    ql <- atomically $ length <$> readTVar (tcNeededQueue tc)
    putStrLn $ "[TexPump] state[dl/up/fail]=" ++ show dn ++ "/" ++ show up ++ "/"
             ++ show fl ++ " queue=" ++ show ql
    hFlush stdout
  -- Ranged-fetch steady-state gauge (every 300 frames, unconditional while the
  -- feature is on — not activity-gated): cumulative prefix fetches, full
  -- fetches, undecodable-prefix fallbacks, sharpen-driven full refetches.
  when (rangedFetchEnabled && TPH.telDue 300 119 frame && frame > 0) $ do
    p  <- readIORef rangedPrefixesRef
    f  <- readIORef rangedFullsRef
    pf <- readIORef rangedPrefixFailsRef
    r  <- readIORef rangedRefinesRef
    putStrLn $ "[RangedTex] prefixes=" ++ show p ++ " fulls=" ++ show f
             ++ " prefixFails=" ++ show pf ++ " refines=" ++ show r
    hFlush stdout
  pure (length needed)

-- | Publish EEP texture assets through the same persistent fetch/decode/upload
-- workers used by scene textures.  This separate priority lane is event-driven:
-- unlike 'tcNeededQueue', it cannot be replaced by the next frame's visibility
-- list before a worker observes it.
-- 'waves' (some of 'assetIds') are the regions' own wave pictures: numbers, not
-- colours. The engine keeps a picture the way it was wanted when it arrived, and
-- no face in the world would ask for one of these again, so that is said first.
{-# INLINE requestEnvironmentTextures #-}
requestEnvironmentTextures :: TextureCache -> String -> [LLUUID] -> [LLUUID] -> IO Int
requestEnvironmentTextures tc getTexCap waves assetIds = do
  forM_ waves (rendererDemandNumericTexture . uuidBytes)
  writeIORef (tcGetTexCapRef tc) getTexCap
  atomically $ QF.wantNow (tcEnvironmentQueue tc) (tcEnvironmentWanted tc) (tcAttempts tc) (filter (not . isNull) assetIds)

-- | No face in the world asks for an environment picture again: @wait@ seconds after a failed answer or a refused upload it
-- goes back into its queue, if it still belongs to the newest environment.
environmentAgain :: TextureCache -> LLUUID -> Double -> IO ()
environmentAgain tc uuid wait = do
  let still = Set.member uuid <$> readTVar (tcEnvironmentWanted tc)
  ofEnvironment <- atomically still
  when ofEnvironment $ QF.requeueAfter (tcEnvironmentQueue tc) still wait uuid

-- | The same after an upload the engine refused ('noteBackpressure' has counted it): after the longest hold, and at most five times in a row,
-- because the refusal can also mean that waiting helps nothing.
refusedAgain :: TextureCache -> LLUUID -> IO ()
refusedAgain tc uuid = do
  held <- Map.lookup uuid <$> readIORef uplRejectHoldRef
  case held of
    Just (UplHold n _) | n <= 5 -> environmentAgain tc uuid 8.2
    _                           -> pure ()

-- ---------------------------------------------------------------------------
-- [ALLOCBRACKET] — GHC-heap allocation attribution for 'tcInflightSince'
-- (2026-07-30, heap-wall investigation)
-- ---------------------------------------------------------------------------
--
-- ⚠⚠ EXCLUSION-ONLY INSTRUMENT. READ THIS BEFORE READING ANY NUMBER IT PRINTS.
--
-- 'getAllocationCounter' counts GHC-HEAP allocation and nothing else. The
-- 2026-07-29 soak put the wall's MASS OFF-HEAP (process working set reached
-- ~9 GB while ghcLive stayed under 1 GB), so this instrument CANNOT find the
-- main mass BY CONSTRUCTION. Its epistemic role is therefore:
--
--   * a SMALL reading does NOT locate the off-heap mass and does NOT exonerate
--     anything about it — it only BOUNDS the GHC-side contribution of these
--     sites, which is all it can ever do;
--   * a LARGE reading STILL CONVICTS the sites as a GHC-heap-side allocator
--     worth fixing, independently of where the off-heap mass lives.
--
-- NAME THE CLASS: a GHC-heap probe pointed at an off-heap defect is A PROBE
-- WITH NO POWER FOR THE PRIMARY QUESTION. It retains power only for the
-- exclusion. Do not let a two-digit byte count here be written up as "the
-- inflight map is fine" — the map's GHC-heap churn is the only claim in
-- evidence range of this line.
--
-- THE HYPOTHESIS UNDER TEST (not fixed here — instrumented only):
-- 'tcInflightSince' is a PERSISTENT @Data.Map LLUUID Double@ mutated once per
-- fetch-start and once per fetch-completion. @Data.Map@ is a balanced tree with
-- STRICT subtree fields, so every insert and every delete REBUILDS the whole
-- root-to-leaf path: ~log2(n) fresh @Bin@ nodes per operation, ~11 nodes at
-- n≈1500. Measured on this exact GHC (9.12.2, -O2, Int keys, n=1500):
-- insert = 624 B/op, delete = 464 B/op. With LLUUID keys the node COUNT is the
-- same. Two ops per texture admitted, so the hypothesis is that texture
-- admission carries ~1 KB of pure tree-rebuild garbage per texture — an
-- ADMISSION-LINKED allocator, which is the shape that feeds non-moving-GC
-- live-set inflation (fresh nodes are promoted while the old path is still
-- reachable from the sweep's mark set).
--
-- ⚠ THIS IS A DIFFERENT AXIS FROM 'textureCacheCensus'. That census calls
-- @texInflight@ a NEGATIVE CONTROL and it is right to: the map's SIZE is
-- bounded by the in-flight count and reaped at 60 s. SIZE and CHURN are
-- independent. A map that never exceeds 1500 entries can still allocate
-- gigabytes by rebuilding its spine a million times. Neither line refutes the
-- other; they measure different things.
--
-- WHY UNCONDITIONAL (no env gate). Same reasoning as [RETAINER-CENSUS] in
-- "Viewer.Frame.PerfTrace": three gated witnesses failed this month by being
-- off in the arm that mattered, and CLAUDE.md's default-on rule is explicit.
-- Cost per instrumented event: two non-allocating primop reads and two
-- non-allocating atomic fetch-adds, plus ONE deliberate 96-byte control bump.
--
-- ★ POSITIVE CONTROL — @ctl@ AND @ctl2@. A zero from a probe that cannot
-- demonstrate motion is NOT an absence, and every bracket here can read zero
-- for the honest reason "this branch never executed". So each of the two
-- execution paths carries its own control:
--
--   @ctl@  — a DEDICATED @atomicModifyIORef'@ Int bump on the FETCH-START path,
--            immediately after siteA's bracket. It executes exactly once per
--            siteA, so @ops A == ops ctl@ is a STRUCTURAL INVARIANT of the
--            line. Expected reading: ~96 B/op (measured on this GHC). If
--            @ctl == 0@ while @opsA > 0@, the BRACKETS ARE BROKEN and no other
--            field on the line may be read as evidence, including the zeros.
--            @ctlRef@ is the same events counted by ordinary Haskell means
--            (a plain IORef); @ctlRef == ops ctl@ cross-checks the unboxed
--            slab itself against the boxed counter.
--   @ctl2@ — the pre-existing @j2cFinallyReleaseRef@ bump on the SYNC-COMPLETION
--            path, which is where siteB lives. Same role for siteB: siteB and
--            ctl2 execute one-for-one, so @ops B == ops ctl2@, and @ctl2 == 0@
--            with @opsB == 0@ means "the sync completion path did not run"
--            (the async pool owned every release — see @drainDel@), NOT "the
--            delete is free".
--
-- WHY THE ACCUMULATORS ARE UNBOXED. An instrument that allocates is measuring
-- itself. The totals live in ONE pinned 'MutableByteArray#' updated by
-- 'fetchAddIntArray#', which is a lock-free atomic add returning an unboxed
-- 'Int#' — VERIFIED at 0 bytes of allocation per call by bracketing 'abNote'
-- with the same counter it feeds. An 'IORef Int' accumulator would have cost
-- ~96 B per event (see @ctl@ — that is literally what @ctl@ measures), on a
-- path walked by 8 concurrent workers. Atomic, because the pump workers, the
-- baked-texture spawns and the render thread all write these sites.
-- One 64-byte cache line per SITE (stride 8 words) so 8 workers hammering
-- different sites cannot false-share.
--
-- TRIGGER CONDITIONS — WHICH FIELDS CAN BE ZERO AND WHY:
--   siteA, ctl     any venue that FETCHES textures. Zero here means no texture
--                  was admitted in the whole run: instrument healthy, run useless.
--   siteB, ctl2    the SYNC completion path only. Zero when the engine async
--                  J2C pool accepted every decode — then @drainDel@ carries the
--                  deletes instead. Read siteB + drainDel TOGETHER, never alone.
--   reaper         needs a claim STUCK > 60 s. POSSIBLY UNREACHED IN A HEALTHY
--                  RUN — a zero is the EXPECTED reading, not a broken bracket,
--                  and @[TexReaper]@ lines in the log are the independent
--                  confirmation of whether it ever fired.
--   bakeIns/bakeDel  the baked-avatar-texture path ('requestBakedTextures'),
--                  which needs an appearance-service URL. Zero on any run that
--                  never fetched a bake.
--   drainDel       the engine async-J2C completion drain. Zero in the sync arm.

-- | Byte totals + op counts for the [ALLOCBRACKET] sites, in ONE pinned,
-- 64-byte-aligned 'MutableByteArray#'. Boxed in 'ABSlab' only because a
-- top-level binding may not have an unlifted type.
data ABSlab = ABSlab (MutableByteArray# RealWorld)

{-# NOINLINE abSlab #-}
abSlab :: ABSlab
abSlab = unsafePerformIO $ IO $ \s0 ->
  case newAlignedPinnedByteArray# 512# 64# s0 of
    (# s1, mba #) -> case setByteArray# mba 0# 512# 0# s1 of
      -- Fresh byte arrays are NOT zeroed; a garbage start would be read as
      -- a huge bogus total on the first census line.
      s2 -> (# s2, ABSlab mba #)

-- | Site slots. Each occupies its own 64-byte line (8 machine words), so the
-- word index of site @i@ is @i*8@: @+0@ = bytes, @+1@ = ops, @+2@ = keys
-- (reaper only).
abSiteFetchIns, abSiteFinDel, abSiteReap, abSiteCtl, abSiteCtl2, abSiteBakeIns, abSiteBakeDel, abSiteDrainDel :: Int
abSiteFetchIns = 0   -- siteA   : Map.insert at CLAIM   (texFetchWorker/runOne)
abSiteFinDel   = 1   -- siteB   : Map.delete at COMPLETION (fetchAndDecodeTex finally)
abSiteReap     = 2   -- reaper  : bulk foldl-delete      (reapStuckTextures)
abSiteCtl      = 3   -- ctl     : positive control, fetch-start path
abSiteCtl2     = 4   -- ctl2    : positive control, sync-completion path
abSiteBakeIns  = 5   -- sibling : Map.insert at CLAIM   (requestBakedTextures)
abSiteBakeDel  = 6   -- sibling : Map.delete at COMPLETION (startDownloadUrl finally)
abSiteDrainDel = 7   -- sibling : Map.delete at COMPLETION (withAsyncClaim drain)

-- | Record @bytes@ against a site and bump its op count. TWO lock-free atomic
-- fetch-adds, ZERO allocation (verified by bracketing this function with
-- 'getAllocationCounter': 0 bytes). Always called AFTER the closing counter
-- read, so it can never pollute the measurement it is recording.
{-# INLINE abNote #-}
abNote :: Int -> Int64 -> IO ()
abNote site bytes =
  case (site, fromIntegral bytes :: Int) of
    (I# s#, I# b#) -> case abSlab of
      ABSlab mba -> IO $ \st0 ->
        case fetchAddIntArray# mba (s# *# 8#) b# st0 of
          (# st1, _ #) -> case fetchAddIntArray# mba ((s# *# 8#) +# 1#) 1# st1 of
            (# st2, _ #) -> (# st2, () #)

-- | 'abNote' plus a KEY count — the reaper deletes many keys in one bulk
-- operation, so its bytes-per-KEY and bytes-per-CALL are different questions
-- and both are wanted.
{-# INLINE abNoteKeys #-}
abNoteKeys :: Int -> Int64 -> Int -> IO ()
abNoteKeys site bytes nKeys =
  case (site, fromIntegral bytes :: Int, nKeys) of
    (I# s#, I# b#, I# k#) -> case abSlab of
      ABSlab mba -> IO $ \st0 ->
        case fetchAddIntArray# mba (s# *# 8#) b# st0 of
          (# st1, _ #) -> case fetchAddIntArray# mba ((s# *# 8#) +# 1#) 1# st1 of
            (# st2, _ #) -> case fetchAddIntArray# mba ((s# *# 8#) +# 2#) k# st2 of
              (# st3, _ #) -> (# st3, () #)

-- | Read one word of the slab by absolute word index.
{-# INLINE abReadW #-}
abReadW :: Int -> IO Int
abReadW w = case w of
  I# w# -> case abSlab of
    ABSlab mba -> IO $ \st0 ->
      case readIntArray# mba w# st0 of
        (# st1, v #) -> (# st1, I# v #)

-- | The @ctl@ positive control's own counter, maintained by ordinary boxed
-- Haskell means so it can cross-check the unboxed slab (@ctlRef == ops ctl@).
-- Bumping THIS IORef is the operation @ctl@ brackets — see the [ALLOCBRACKET]
-- block. Deliberately allocating: a control with no allocation has no power.
{-# NOINLINE abCtlRef #-}
abCtlRef :: IORef Int
abCtlRef = unsafePerformIO (newIORef 0)

-- | The formatted body of the @[ALLOCBRACKET]@ line, plus the total bracketed
-- byte count so the caller can express it as a share of process allocation.
--
-- CUMULATIVE SINCE PROCESS START — every byte total and op count here is
-- monotone, so a window is obtained by DIFFERENCING two consecutive lines.
-- That is deliberate: a monotone series cannot be misread as a rate, and the
-- slope across samples is the admission-linkage test (churn that tracks
-- texture admissions vs churn that tracks wall time).
--
-- ⚠ EXCLUSION-ONLY — see the [ALLOCBRACKET] block above before reading any
-- number out of this line.
textureAllocBracketReadout :: TextureCache -> IO (String, Int)
textureAllocBracketReadout tc = do
  let rd s off = abReadW (s * 8 + off)
  aB <- rd abSiteFetchIns 0; aN <- rd abSiteFetchIns 1
  bB <- rd abSiteFinDel   0; bN <- rd abSiteFinDel   1
  rB <- rd abSiteReap     0; rN <- rd abSiteReap     1; rK <- rd abSiteReap 2
  cB <- rd abSiteCtl      0; cN <- rd abSiteCtl      1
  c2B <- rd abSiteCtl2    0; c2N <- rd abSiteCtl2    1
  iB <- rd abSiteBakeIns  0; iN <- rd abSiteBakeIns  1
  dB <- rd abSiteBakeDel  0; dN <- rd abSiteBakeDel  1
  gB <- rd abSiteDrainDel 0; gN <- rd abSiteDrainDel 1
  ctlRef <- readIORef abCtlRef
  infl   <- Map.size <$> readIORef (tcInflightSince tc)
  let per t n = if n > 0 then t `div` n else (-1)   -- -1 = "no ops", never "0 bytes"
      total = aB + bB + rB + iB + dB + gB           -- the SITES; controls excluded
      body = "siteA=" ++ show aB
          ++ " siteB=" ++ show bB
          ++ " reaper=" ++ show rB
          ++ " ctl=" ++ show cB
          ++ " ctl2=" ++ show c2B
          ++ " bakeIns=" ++ show iB
          ++ " bakeDel=" ++ show dB
          ++ " drainDel=" ++ show gB
          ++ " ops=A:" ++ show aN
          ++ ",B:" ++ show bN
          ++ ",reap:" ++ show rN ++ "/k" ++ show rK
          ++ ",ctl:" ++ show cN
          ++ ",ctl2:" ++ show c2N
          ++ ",bI:" ++ show iN
          ++ ",bD:" ++ show dN
          ++ ",dD:" ++ show gN
          ++ " bpo=A:" ++ show (per aB aN)
          ++ ",B:" ++ show (per bB bN)
          ++ ",reap:" ++ show (per rB rK)
          ++ ",ctl:" ++ show (per cB cN)
          ++ ",bI:" ++ show (per iB iN)
          ++ ",bD:" ++ show (per dB dN)
          ++ ",dD:" ++ show (per gB gN)
          ++ " totB=" ++ show total
          ++ " ctlRef=" ++ show ctlRef
          ++ " inflight=" ++ show infl
  pure (body, total)
{-# INLINE textureAllocBracketReadout #-}

-- | Texture pump worker count (= LL per-host download ceiling; the pool size IS the
-- concurrency limit, mirroring the mesh pump's 8 workers).
texFetchWorkers :: Int
texFetchWorkers = 8

-- | One persistent texture-pump worker: pop the nearest needed UUID off the shared
-- queue, CLAIM it via the engine atomic (C1: rendererTextureTryClaim — no two
-- workers fetch the same one), fetch + decode+upload INLINE, loop. The inline decode
-- is the backpressure — a worker won't pull the next UUID until this one is decoded,
-- so decode can never outrun fetch into an unbounded pile. 'try' per iteration so an
-- exception never kills the worker.
--
-- C1 (cache-lineage migration): the de-dup CLAIM moved OFF the render-readable
-- tcEntries CEDownloading onto the engine claim set (rendererTextureTryClaim). The
-- render thread no longer reads tcEntries for the in-flight class. The claim is
-- RELEASED on EVERY worker exit by 'fetchAndDecodeTex's `finally` (guaranteed
-- regardless of decode success / markFailed / TP-discard).
texFetchWorker :: TextureCache -> IO ()
texFetchWorker tc = forever $ do
  _ <- (try runOne :: IO (Either SomeException ()))
  pure ()
 where
  runOne = do
    -- #3 backpressure (task #20, 2026-06-13): the engine pending-upload backlog
    -- (m_pendingUploads, each entry a full RGBA host copy) drains only 32/frame; 8
    -- workers decoding flat-out pile it to ~13GB host RAM = the OOM machine-killer.
    -- Pause before claiming when the backlog is high so decode can't outrun upload.
    -- The UUID stays queued (re-attempted on resume); queueUpload's 512MB hard cap is
    -- the absolute safety net under this soft throttle. Load speed is unchanged — it
    -- is bounded by the 32/frame upload drain regardless; this only stops wasting host
    -- RAM on decoded buffers that can't be uploaded yet.
    pend <- rendererGetPendingTextureUploadCount
    -- J2C-BP: the same pause while the async decode pool is deeper than K (see j2cBpOn).
    poolQ <- if j2cBpOn && j2cAsyncEnabled then j2cPoolQueued else pure 0
    -- [UPLGATE] the same pause while the backlog BYTES leave no room for one more decode (see 'uplGateCap').
    gateClosed <- uplGateWorkerClosed tc
    if pend > 128 || poolQ > j2cBpK || gateClosed
      then do
        when (poolQ > j2cBpK) $ atomicModifyIORef' j2cBpPauseRef (\x -> (x + 1, ()))
        threadDelay 8000   -- ~8ms; the upload drain runs once per render frame
      else do
        mu <- atomically pullNext
        case mu of
          Nothing   -> pure ()
          Just uuid -> do
            -- Worker-side retry gate (CEFailed/attempts/retryReady — render NEVER
            -- reads these). Belt-and-suspenders for the publish/pop race window only:
            -- the render filter already drops failedNotRetryable BEFORE publishing,
            -- so a not-ready retry rarely reaches here.
            okRetry <- claimRetryOk tc uuid
            if not okRetry
              then pure ()                                   -- drop (no claim taken)
              else do
                ok <- rendererTextureTryClaim (uuidBytes uuid)  -- engine atomic de-dup
                if not ok
                  then pure ()                               -- another worker has it
                  -- C1 review-fix (MAJOR 5): everything from a WON claim through the
                  -- fetch is guarded by `onException releaseClaim` so an exception in
                  -- the claim→fetch gap (the oracle probe, the stamp, the accounting)
                  -- can NEVER leak the engine claim. Previously the releasing `finally`
                  -- only armed on ENTRY to fetchAndDecodeTex, so a throw before that
                  -- left the uuid claimed with no reaper stamp → forever in-flight →
                  -- the render filter forever dropped it. fetchAndDecodeTex's own
                  -- finally still releases on its normal/exception exit (idempotent
                  -- double-release — erase of an absent key is a no-op).
                  else (`onException` rendererTextureReleaseClaim (uuidBytes uuid)) $ do
                    -- C4: the C1 reclaim-resolved oracle probe is deleted (throwaway).
                    -- Stamp the claim clock (reaper backstop) + the active-download
                    -- count at CLAIM time; both are bracketed by the finally release.
                    now <- getMonotonicTime
                    -- INC-2c: ATOMIC. tcInflightSince is written by every decode
                    -- worker AND by the render thread (drain + reaper), so a plain
                    -- modifyIORef' is a read-then-write that can LOSE this insert.
                    -- Before async that was survivable — the same worker's finally
                    -- decremented tcDownloads whether or not its stamp had survived,
                    -- so a lost insert cost only a reaper stamp. Now the drain's
                    -- decrement is GATED on the stamp, so a lost insert leaks a
                    -- download slot permanently. Measured: 41 leaked slots in a 300 s
                    -- leg, drainSkip == dlDrift == 41 exactly.
                    --
                    -- [ALLOCBRACKET] siteA — the fetch-start insert. 'now' is
                    -- already WHNF (an IO-returned Double) and Data.Map.Strict
                    -- forces the value, so this bracket charges the tree-path
                    -- REBUILD and nothing else. Trigger: any venue that fetches
                    -- a texture.
                    abA0 <- getAllocationCounter
                    atomicModifyIORef' (tcInflightSince tc) (\m -> (Map.insert uuid now m, ()))
                    abA1 <- getAllocationCounter
                    abNote abSiteFetchIns (abA0 - abA1)
                    -- [ALLOCBRACKET] ctl — THE POSITIVE CONTROL, on the path
                    -- guaranteed to run whenever siteA runs (one-for-one, so
                    -- 'ops A == ops ctl' is a structural invariant of the line).
                    -- Expected ~96 B/op on GHC 9.12.2. ctl==0 with opsA>0 means
                    -- the brackets are broken and NOTHING on the line is
                    -- evidence, not even the zeros. This bump exists ONLY to be
                    -- measured; 'abCtlRef' is read back as a boxed cross-check.
                    abC0 <- getAllocationCounter
                    atomicModifyIORef' abCtlRef (\x -> (x + 1, ()))
                    abC1 <- getAllocationCounter
                    abNote abSiteCtl (abC0 - abC1)
                    atomically $ modifyTVar' (tcDownloads tc) (+ 1)
                    fetchAndDecodeTex tc uuid
  pullNext = do
    environment <- readTVar (tcEnvironmentQueue tc)
    case environment of
      (u:rest) -> do
        writeTVar (tcEnvironmentQueue tc) rest
        pure (Just u)
      [] -> do
        q <- readTVar (tcNeededQueue tc)
        case q of
          []       -> retry                    -- block at zero CPU until the next publish
          (u:rest) -> do
            writeTVar (tcNeededQueue tc) rest  -- C1: pure STM pop; claim is the engine atomic
            pure (Just u)

-- | Worker-side retry gate (C1): is this uuid OK to (re)fetch? True unless it is a
-- terminal-FAIL that is exhausted OR still in backoff. Reads tcEntries (CEFailed-
-- only) + tcAttempts + tcRetryReady — ALL worker-thread-only now (the render thread
-- no longer reads tcEntries for this; it has its own engine-authoritative filter).
claimRetryOk :: TextureCache -> LLUUID -> IO Bool
claimRetryOk tc uuid = do
  now      <- getMonotonicTime
  attempts <- atomically $ readTVar (tcAttempts tc)
  retryReady <- readIORef (tcRetryReady tc)
  -- C4 cache-migration: the "is this a CEFailed?" tcEntries lookup is gone (tcEntries
  -- retired). The retry gate now reads ONLY the worker-written primitives: a uuid with
  -- NO prior attempt (att==0) is a fresh fetch = OK; a prior-failed uuid is OK only with
  -- attempts remaining AND past its backoff. The render publish-filter already excludes
  -- failedNotRetryable before publishing, so this is belt-and-suspenders for the
  -- publish/pop race window. (tcAttempts/tcRetryReady = the downgraded primitive residual.)
  uplHold <- readIORef uplRejectHoldRef   -- [UPLREJECT-HOLD] an item queued before the reject waits too
  pure (claimGate attempts retryReady now uuid && not (uplHeld uplHold now uuid))

-- | The worker's claim test as a pure function ('claimRetryOk'; also read by 'prioRequestLapsed', so a requester
-- never re-issues an item the workers would refuse: this cap (3) is lower than the publish filter's (8)).
{-# INLINE claimGate #-}
claimGate :: Map.Map LLUUID Int -> Map.Map LLUUID Double -> Double -> LLUUID -> Bool
claimGate attempts retryReady now uuid =
  att == 0 || (att < maxRetries && now >= Map.findWithDefault 0 uuid retryReady)
  where maxRetries = 3 :: Int
        att = Map.findWithDefault 0 uuid attempts

-- | Fetch one texture's J2C then decode+upload it INLINE on the worker thread. The
-- inline decode (NOT forkIO) is the backpressure. 'try' closes the strand-on-
-- exception gap (a thrown GPU/FFI exception -> markFailed -> re-queueable).
--
-- C1 (cache-lineage migration): the engine CLAIM (taken in runOne) is RELEASED here
-- via `finally` so it is freed on EVERY exit — decode success, markFailed, TP-discard
-- (curGen/=spawnGen), or any exception. The same finally also stops the claim clock
-- (tcInflightSince) and decrements the active-download count, so all three are
-- bracketed to the exact claim lifetime (the reaper backstop covers the window).
--
-- INC-2c: if the decode was handed to the engine's async pool, this finally releases
-- NOTHING — see the arbiter note below and the INC-2c contract block at
-- 'decodeAndUploadJ2K'.
fetchAndDecodeTex :: TextureCache -> LLUUID -> IO ()
fetchAndDecodeTex tc uuid = do
  -- INC-2c THE ARBITER. Allocated per invocation, on THIS worker's stack, so there
  -- is no shared mutable state for the render thread's completion drain to race
  -- against: which side owns the release is decided by this one worker, before its
  -- `finally` runs. A shared "async in flight" set that the drain removed from and
  -- the finally tested would let BOTH sides conclude they own it — releaseClaim is
  -- idempotent, but the tcDownloads decrement is not, and its clamp at 0 makes the
  -- resulting under-report permanent AND silent.
  asyncOwned <- newIORef False
  body asyncOwned `finally` releaseClaimAndAccounting asyncOwned
 where
  releaseClaimAndAccounting asyncOwned = do
    owned <- readIORef asyncOwned
    if owned
      then pure ()   -- the pool has it: claim+stamp+count now belong to the drain
      else do
        rendererTextureReleaseClaim (uuidBytes uuid)             -- C1: free the engine claim
        -- [ALLOCBRACKET] siteB — the completion delete on the SYNC path.
        -- Trigger: a decode the engine async J2C pool did NOT accept. Zero here
        -- with drainDel nonzero means the pool owned every release, which is
        -- correct behaviour and NOT a broken bracket — read siteB and drainDel
        -- together, never siteB alone.
        abB0 <- getAllocationCounter
        atomicModifyIORef' (tcInflightSince tc) (\m -> (Map.delete uuid m, ()))  -- ATOMIC: see runOne
        abB1 <- getAllocationCounter
        abNote abSiteFinDel (abB0 - abB1)
        atomically $ modifyTVar' (tcDownloads tc) (\d -> max 0 (d - 1))
        -- [ALLOCBRACKET] ctl2 — POSITIVE CONTROL for siteB. Brackets the
        -- pre-existing release counter bump (unchanged, unmoved), which executes
        -- one-for-one with siteB, so 'ops B == ops ctl2' is a structural
        -- invariant. ~96 B/op expected whenever this branch runs.
        abD0 <- getAllocationCounter
        atomicModifyIORef' j2cFinallyReleaseRef (\x -> (x + 1, ()))
        abD1 <- getAllocationCounter
        abNote abSiteCtl2 (abD0 - abD1)
  body asyncOwned = do
    cap      <- readIORef (tcGetTexCapRef tc)
    spawnGen <- readIORef (tcGeneration tc)
    result   <- (try (fetchJ2CData tc cap uuid) :: IO (Either SomeException BS.ByteString))
    curGen   <- readIORef (tcGeneration tc)
    if curGen /= spawnGen
      then pure ()   -- TP discard (claim released by the finally)
      else case result of
        Left e -> handleTexFetchFailure tc uuid (take 200 (show e))
        Right j2cData -> do
          dr <- (try (decodeAndUploadJ2KClaimed tc uuid j2cData asyncOwned)
                   :: IO (Either SomeException ()))
          curGen2 <- readIORef (tcGeneration tc)
          when (curGen2 == spawnGen) $ case dr of
            Left e -> do
              markFailed tc uuid (take 200 (show e))
              n <- atomicModifyIORef' (tcFailed tc) (\x -> (x+1, x+1))
              when (n <= 5) $ do
                putStrLn $ "[TEX FAIL #" ++ show n ++ "] " ++ uuidToString uuid
                         ++ " decode: " ++ take 120 (show e)
                hFlush stdout
            Right () -> pure ()

-- | Non-blocking retry backoff (no threadDelay — a worker is never held hostage).
-- Stamps tcRetryReady; requestTextures' isRetryable gate honors it on the next publish.
handleTexFetchFailure :: TextureCache -> LLUUID -> String -> IO ()
handleTexFetchFailure tc uuid reason = do
  attempts <- atomically $ Map.findWithDefault 0 uuid <$> readTVar (tcAttempts tc)
  let nextAttempt = attempts + 1
      maxRetries  = 3 :: Int
  markFailed tc uuid reason
  n <- atomicModifyIORef' (tcFailed tc) (\x -> (x+1, x+1))
  when (n <= 5) $ do
    putStrLn $ "[TEX FAIL #" ++ show n ++ "] " ++ uuidToString uuid ++ " fetch: " ++ take 120 reason
    hFlush stdout
  unless (nextAttempt >= maxRetries) $ do
    rnow <- getMonotonicTime
    let backoff = if nextAttempt == 1 then 5.0 else 15.0 :: Double
    modifyIORef' (tcRetryReady tc) (Map.insert uuid (rnow + backoff))
    environmentAgain tc uuid (backoff + 0.2)

-- | Wall-clock reaper: a claim stuck > 60s (hung HTTP, or a worker that died after
-- claiming but before its `finally` could run — the latter shouldn't happen, this is
-- the backstop) is released so the next publish re-offers it.
-- C1 (cache-lineage migration): reaps from tcInflightSince ALONE (no tcEntries read —
-- the render thread is off tcEntries). tcInflightSince now brackets the WHOLE claim
-- lifetime (stamped at claim in runOne, deleted in fetchAndDecodeTex's finally), so a
-- stale stamp == a stranded engine claim. Release the engine claim + drop the clock +
-- decrement the active-download count. The fetch-clock-vs-decode-clock distinction is
-- dropped — one claim clock covers fetch+decode+queued (the 60s threshold is generous).
reapStuckTextures :: TextureCache -> Double -> IO ()
reapStuckTextures tc now = do
  inflight <- readIORef (tcInflightSince tc)
  let stale = Map.filterWithKey (\_ t -> now - t > 60.0) inflight
  unless (Map.null stale) $ do
    let us = Map.keys stale
    mapM_ (\u -> rendererTextureReleaseClaim (uuidBytes u)) us  -- C1: free stranded engine claims
    atomically $ modifyTVar' (tcDownloads tc) (\d -> max 0 (d - length us))
    -- [ALLOCBRACKET] reaper — the BULK delete. 'us' is fully forced by now (the
    -- mapM_ and the 'length us' above both walked it), so this bracket charges
    -- the lazy foldl's thunk chain plus every rebuilt tree path, which is
    -- exactly this site's churn. Both bytes-per-CALL and bytes-per-KEY are
    -- recorded because one bulk call deletes many keys.
    --
    -- ⚠ TRIGGER: a claim STUCK > 60 s. POSSIBLY UNREACHED IN A HEALTHY RUN — a
    -- zero here is the EXPECTED reading, not a broken bracket. The independent
    -- confirmation of whether this site ever executed is the "[TexReaper]
    -- released N stale claims" line printed two statements below: reaper=0 with
    -- no [TexReaper] line in the log means "never ran"; reaper=0 WITH a
    -- [TexReaper] line would mean the bracket is broken.
    abR0 <- getAllocationCounter
    atomicModifyIORef' (tcInflightSince tc) (\m -> (foldl (flip Map.delete) m us, ()))  -- ATOMIC: see runOne
    abR1 <- getAllocationCounter
    abNoteKeys abSiteReap (abR0 - abR1) (length us)
    -- INC-2c: the reaper is UNCHANGED and stays the free backstop — with async, a
    -- stale stamp now also covers "submitted to the pool, completion never arrived".
    -- Counted so the §8 release accounting closes: every claim taken is released by
    -- exactly one of finally / drain / reap.
    atomicModifyIORef' j2cReapReleaseRef (\x -> (x + length us, ()))
    putStrLn $ "[TexReaper] released " ++ show (length us) ++ " stale claims (>60s)"
    hFlush stdout

-- | Texture entry-state histogram (in-flight, uploaded, failed) — pump telemetry.
-- C1 (cache-lineage migration): uploaded + in-flight now come from the engine
-- (the single source of truth), NOT the deleted CEUploaded/CEDownloading shadows.
--   dl = engine in-flight count (claim set ∪ pending uploads/downgrades) — a
--        MEANINGFUL pre-completion count, not the over-published queue length.
--   up = engine resolved count (m_textureMap residency).
--   fl = the surviving CEFailed-only fold (terminal-fail count).
textureStateHistogram :: TextureCache -> IO (Int, Int, Int)
textureStateHistogram tc = do
  dl <- length <$> rendererSnapshotInFlightTextures
  up <- length <$> rendererSnapshotResolvedTextures
  -- C4 cache-migration: the fail count is the engine terminal-FAILED set size (the
  -- former tcEntries CEFailed fold). tc unused now (kept for signature compat).
  fl <- length <$> rendererSnapshotFailedTextures
  _ <- pure tc
  pure $! (dl, up, fl)

-- | Mark a texture as failed and bump its attempt counter.
-- C4 cache-migration: the terminal-FAIL binary flag moved to the engine set
-- (rendererTextureMarkFailed) — NO CEFailed String written into the retired tcEntries
-- TVar (the String is the -xn heavy-lazy AV class). The worker still bumps tcAttempts
-- for the retry-gating (the downgraded primitive residual). The reason string is now
-- log-only (caller logs it); the engine set carries only the binary failed flag.
markFailed :: TextureCache -> LLUUID -> String -> IO ()
markFailed tc uuid _reason = do
  rendererTextureMarkFailed (uuidBytes uuid)
  now <- getMonotonicTime
  attempts <- atomically $ do
    modifyTVar' (tcAttempts tc) (Map.insertWith (+) uuid 1)
    Map.findWithDefault 0 uuid <$> readTVar (tcAttempts tc)
  -- C4-regression fix (2026-06-20): stamp an exponential retry-backoff so a failed
  -- texture is RE-PUBLISHED for another attempt after the window elapses (the request
  -- gate honors `now < retryReady`), bounded by maxRetries (the lifetime cap). The
  -- pre-C1 self-heal was CEUploaded overwriting CEFailed in one map; C4 moved failure
  -- truth to the engine set and left the retry gate with NO backoff, so a transient
  -- 403 burst either stranded textures permanently (cap hit, never retried) or — if the
  -- cap were naively raised — re-fetched every frame (the morning storm). Backoff fixes
  -- both: 15s,30s,60s,120s (capped). noteUploadSuccess + the engine failed-set erase on
  -- upload-success clear this retry state once recovery actually lands.
  let backoffSec = fromIntegral (min 120 (15 * (2 ^ min 5 (max 0 (attempts - 1))))) :: Double
  modifyIORef' (tcRetryReady tc) (Map.insert uuid (now + backoffSec))

-- | C4-regression fix (2026-06-20): a decode+upload that LANDS clears the worker-side
-- retry state (attempts + backoff stamp) for this UUID, so a texture that recovered
-- after transient 403s is no longer gated by the lifetime cap and a future eviction
-- starts a fresh retry budget. This is the worker-side complement to the engine's
-- m_failedTextures erase on upload-success (texture_manager.cpp) — together they restore
-- the pre-C1 "a success self-heals a prior failure" semantic that C4 dropped.
noteUploadSuccess :: TextureCache -> LLUUID -> IO ()
noteUploadSuccess tc uuid = do
  atomically $ modifyTVar' (tcAttempts tc) (Map.delete uuid)
  modifyIORef' (tcRetryReady tc) (Map.delete uuid)
  when uplRejectHoldOn $ modifyIORef' uplRejectHoldRef (Map.delete uuid)

-- | Start an async download for one texture.
-- Download slot (tcDownloads) is freed immediately after J2C data is acquired (HTTP or disk).
-- J2K decode runs in a separate QSem-throttled pool so it doesn't block download slots.
startDownload :: TextureCache -> String -> LLUUID -> IO ()
startDownload tc getTexCap uuid = do
  spawnGen <- readIORef (tcGeneration tc)
  _ <- forkIO $ do
    -- Backoff delay for retries (attempt 2 = 5s, attempt 3 = 15s)
    attempts <- atomically $ Map.findWithDefault 0 uuid <$> readTVar (tcAttempts tc)
    when (attempts > 0) $ do
      let delaySec = if attempts == 1 then 5 else 15 :: Int
      putStrLn $ "[TEX RETRY] " ++ uuidToString uuid ++ " attempt " ++ show (attempts + 1) ++ " (delay " ++ show delaySec ++ "s)"
      hFlush stdout
      threadDelay (delaySec * 1000000)
    -- Check generation before downloading — skip if TP happened
    curGen <- readIORef (tcGeneration tc)
    if curGen /= spawnGen
      then atomically $ modifyTVar' (tcDownloads tc) (\x -> max 0 (x - 1))
      else do
        -- Phase 1: Fetch J2C data (disk cache or HTTP) — download slot held during HTTP only
        result <- try (fetchJ2CData tc getTexCap uuid) :: IO (Either SomeException BS.ByteString)
        -- FREE THE DOWNLOAD SLOT — HTTP is done (or disk hit), slot recycled immediately
        atomically $ modifyTVar' (tcDownloads tc) (\x -> max 0 (x - 1))
        curGen2 <- readIORef (tcGeneration tc)
        when (curGen2 == spawnGen) $ do
          case result of
            Left e -> do
              markFailed tc uuid (show e)
              n <- atomicModifyIORef' (tcFailed tc) (\x -> (x+1, x+1))
              when (n <= 5) $ do
                putStrLn $ "[TEX FAIL #" ++ show n ++ "] " ++ uuidToString uuid
                         ++ " exception: " ++ take 200 (show e)
                hFlush stdout
            Right j2cData -> do
              -- Phase 2: Decode in QSem pool — does NOT block download slots
              _ <- forkIO $ bracket_ (waitQSem (tcDecodeSem tc)) (signalQSem (tcDecodeSem tc)) $ do
                curGen3 <- readIORef (tcGeneration tc)
                when (curGen3 == spawnGen) $
                  decodeAndUploadJ2K tc uuid j2cData
              pure ()
  pure ()

-- | Disk cache path for a texture UUID. Pattern: cache/textures/[hex]/[UUID].j2c
texDiskCachePath :: TextureCache -> LLUUID -> FilePath
texDiskCachePath tc uuid =
  let uuidStr = uuidToString uuid
      hexChar = head uuidStr  -- first hex char for subdir
  in tcDiskCache tc </> [hexChar] </> (uuidStr ++ ".j2c")

-- | Save J2C data to disk cache (best-effort, non-fatal on failure).
saveJ2CToDisk :: TextureCache -> LLUUID -> BS.ByteString -> IO ()
saveJ2CToDisk tc uuid j2cData = do
  let path = texDiskCachePath tc uuid
  -- [DISKCAP] free-disk guard: while free space is under the reserve the cache is paused and the
  -- write is skipped (the texture is simply fetched again next time). Re-checks the volume when due,
  -- so a paused cache un-pauses when space returns. Fetch thread, never hs-render.
  admit <- cacheWriteAdmit
  when admit $ do
    -- [SAFEFILE] safe foreign calls: a held cache volume holds this fetch thread only, never a GC sync (Viewer.SafeFile).
    result <- try (SF.writeStrict "TextureCache.saveJ2CToDisk" path j2cData) :: IO (Either SomeException ())
    case result of
      -- Non-fatal: re-download next time. The guard deletes a short file that is ours (disk full or a
      -- write that failed after our own create), drops it from the index and logs once per kind.
      Left e -> noteCacheWriteFailed path e
      -- Account for the write and evict if it crossed the cap (task #35). Only on the
      -- SUCCESS branch: charging the budget for a write that never landed would drive
      -- eviction from a total that does not describe the disk. Runs on the fetch thread,
      -- never the render thread.
      Right () -> noteCacheWrite path (fromIntegral (BS.length j2cData))

-- | F1 (lane-ALPHA 2026-10-29, Envy ruling): a replay keeps the capture-served J2C on disk
-- through the live path's own 'saveJ2CToDisk', so the re-fit worker ('readRefitJ2C', strictly
-- local) can read it as it does live. Before F1 no replay leg could complete a re-fit, sharpen
-- OR demote: every job missed the disk (N0' 2026-10-29: [SharpenSkip] j2c=False 147 of 147,
-- [TEX-PATHATTR] refit=0, refitDone 0). Default ON; OPENGIRL_REPLAY_DISK_SAVE=0 restores the
-- pre-F1 replay exactly (the NEGCTL arm). Replay only: the live paths are untouched.
-- Read order is unchanged ('fetchJ2CReplay': capture, bundle, then disk), so a capture uuid is
-- still served from the capture; the files only add a disk tier the next run of the same kit
-- would also see, which is why the leg harness deletes <kit>\cache per leg.
{-# NOINLINE replayDiskSaveEnabled #-}
replayDiskSaveEnabled :: Bool
replayDiskSaveEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_REPLAY_DISK_SAVE"

-- | F1 witness: (capture hits seen by 'fetchJ2CReplay', of them handed to 'saveJ2CToDisk').
-- The save is best-effort, so a write can still fail inside it; [SharpenSkip] j2c= is the
-- on-disk truth. Printed on the first hit and every 500th, on both arms.
{-# NOINLINE replayDiskSaveRef #-}
replayDiskSaveRef :: IORef (Int, Int)
replayDiskSaveRef = unsafePerformIO (newIORef (0, 0))

noteReplayDiskSave :: Bool -> IO ()
noteReplayDiskSave saveOn = do
  (hits, saved) <- atomicModifyIORef' replayDiskSaveRef $ \(h, s) ->
    let h' = h + 1
        s' = if saveOn then s + 1 else s
    in h' `seq` s' `seq` ((h', s'), (h', s'))
  when (hits == 1 || hits `mod` 500 == 0) $ do
    putStrLn $ "[REPLAY-DISKSAVE] captureHits=" ++ show hits ++ " saved=" ++ show saved
            ++ " on=" ++ (if saveOn then "1"
                          else if replayDiskSaveEnabled then "0 (sealed capture: a decrypted body never touches disk)"
                          else "0 (OPENGIRL_REPLAY_DISK_SAVE=0, pre-F1)")
    hFlush stdout

-- ---------------------------------------------------------------------------
-- Ranged texture fetch (Phase A progressive cold-load, 2026-06-11).
-- SL J2C assets are progressively encoded: a byte PREFIX decodes into a valid
-- lower-resolution image (official-viewer behavior — it runs entirely on HTTP
-- Range requests against the asset CDN). Phase A fetches a fixed prefix first
-- so EVERY texture lands decodable in seconds; the existing sharpen pass
-- refines later via a full refetch (Phase B v1 — no delta ranges yet).
-- ---------------------------------------------------------------------------

-- | Prefix ladder constant: byte length of the first ranged fetch
-- (Range: bytes=0-(N-1)). Default ON at 32KB — for a 1024² texture the
-- rate-1/8 model puts that at discard 2 (256², plenty for cold-load) — and the
-- whole file for anything smaller than 32KB (a short 206 IS the full asset).
-- OPENGIRL_TEX_PREFIX_KB overrides; =0 disables ranged mode entirely (exact
-- pre-ranged behavior). Read once (NOINLINE CAF).
-- DEFAULT OFF (2026-06-12 regression park, task #19): at the spaceship 38%
-- of objects sat behind the untextured gate with an IDLE fetch queue
-- (gated=346/914, skydome missing) — texture-residency starvation in the
-- ranged/Phase-B flow after TP. The cold-load win is real (floor 3:00 vs
-- 20min) — re-enable with OPENGIRL_TEX_PREFIX_KB=32 for the #19 repro.
{-# NOINLINE texPrefixBytes #-}
texPrefixBytes :: Int
texPrefixBytes = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_TEX_PREFIX_KB"
  pure $! case mv >>= readMaybe of
    Just n | n <= 0    -> 0
           | otherwise -> n * 1024
    _                  -> 0

-- | Ranged-fetch master gate (OPENGIRL_TEX_PREFIX_KB=0 → False).
rangedFetchEnabled :: Bool
rangedFetchEnabled = texPrefixBytes > 0

-- | [RangedTex] telemetry counters (CAFs; gauge printed every 300 frames by
-- 'requestTextures'): prefix fetches landed, full-file fetches landed,
-- undecodable-prefix fallbacks, sharpen-driven full refetches.
{-# NOINLINE rangedPrefixesRef #-}
rangedPrefixesRef :: IORef Int
rangedPrefixesRef = unsafePerformIO (newIORef 0)

{-# NOINLINE rangedFullsRef #-}
rangedFullsRef :: IORef Int
rangedFullsRef = unsafePerformIO (newIORef 0)

{-# NOINLINE rangedPrefixFailsRef #-}
rangedPrefixFailsRef :: IORef Int
rangedPrefixFailsRef = unsafePerformIO (newIORef 0)

{-# NOINLINE rangedRefinesRef #-}
rangedRefinesRef :: IORef Int
rangedRefinesRef = unsafePerformIO (newIORef 0)

-- C4 cache-migration: the C1 shadow oracle (c1OracleEnabled + c1ReclaimResolvedRef +
-- c1ReclaimInflightRef + the `when c1OracleEnabled` requestTextures block + the
-- worker-side reclaim bumps in runOne) is DELETED — throwaway diagnostics are deleted
-- when done (CLAUDE.md), and C0/C1 are live-verified. Nothing references them now.

-- | Sidecar marker recording that the disk-cached J2C for a uuid is a ranged
-- PREFIX, not the full asset. Zero-byte file next to the .j2c; deleted when a
-- full fetch replaces the entry. Survives restarts — the in-memory
-- 'tcPartialRef' map is rebuilt from it lazily on disk hits.
texPartialMarkerPath :: TextureCache -> LLUUID -> FilePath
texPartialMarkerPath tc uuid = texDiskCachePath tc uuid ++ ".partial"

-- | Finest (lowest) discard level a J2C byte PREFIX can deliver, mirroring the
-- official viewer's rate-1/8 size model (LLImageJ2C: bytes needed at discard d
-- ≈ (w>>d)·(h>>d)·channels·rate, channels=4, rate=1/8). Returns the smallest
-- d in [0..4] with bytes >= (w>>d)·(h>>d)·4/8; a prefix too small even for
-- d=4 still returns 4 (coarsest) — that decode either succeeds coarse or falls
-- back to a full refetch via 'prefixFailFallback'.
{-# INLINE calcDiscardForBytes #-}
calcDiscardForBytes :: Int -> Int -> Int -> Int
calcDiscardForBytes w h bytes = go 0
  where
    go d | d >= 4            = 4
         | bytes >= needAt d = d
         | otherwise         = go (d + 1)
    needAt d = ((w `shiftR` d) * (h `shiftR` d) * 4) `div` 8

-- | Parse native image dimensions from a raw J2C codestream header. SOC (FF4F)
-- is followed immediately by SIZ (FF51): Lsiz(2) Rsiz(2) Xsiz(4) Ysiz(4)
-- XOsiz(4) YOsiz(4) → w = Xsiz−XOsiz, h = Ysiz−YOsiz. Any prefix long enough
-- to decode contains this (first 24 bytes). Nothing on malformed/foreign data.
parseJ2CDims :: BS.ByteString -> Maybe (Int, Int)
parseJ2CDims bs
  | BS.length bs >= 24
  , BS.index bs 0 == 0xFF, BS.index bs 1 == 0x4F
  , BS.index bs 2 == 0xFF, BS.index bs 3 == 0x51
  , let w = be32 8 - be32 16
  , let h = be32 12 - be32 20
  , w > 0, h > 0, w <= 16384, h <= 16384
  = Just (w, h)
  | otherwise = Nothing
  where
    be32 o = (fromIntegral (BS.index bs o)       `shiftL` 24)
         .|. (fromIntegral (BS.index bs (o + 1)) `shiftL` 16)
         .|. (fromIntegral (BS.index bs (o + 2)) `shiftL` 8)
         .|.  fromIntegral (BS.index bs (o + 3)) :: Int

-- | Bookkeeping after a ranged fetch landed a PARTIAL prefix: record the byte
-- length in 'tcPartialRef' and drop the @.partial@ sidecar marker (best-effort
-- — if the marker write fails, this session still knows via the map; a restart
-- would then treat the prefix as full and rely on the sharpen pass skipping it,
-- see module risks).
recordPartialFetch :: TextureCache -> LLUUID -> Int -> IO ()
recordPartialFetch tc uuid n = do
  atomicModifyIORef' (tcPartialRef tc) (\m -> (Map.insert uuid n m, ()))
  -- [DISKCAP] NOT admit-gated on purpose: the marker is zero bytes, and skipping it after a prefix
  -- that DID land (admitted a moment earlier) would make a restart read that prefix as a full image.
  -- A failure still goes to the guard (log once per kind; a disk-full forces a volume re-read).
  let marker = texPartialMarkerPath tc uuid
  mk <- (try (SF.writeStrict "TextureCache.recordPartialFetch" marker BS.empty)
          :: IO (Either SomeException ()))
  either (noteCacheWriteFailed marker) pure mk
  atomicModifyIORef' rangedPrefixesRef (\x -> (x + 1, ()))

-- | Bookkeeping after a FULL fetch landed (ranged mode): clear the partial
-- record + sidecar marker + any force-full intent for this uuid.
recordFullFetch :: TextureCache -> LLUUID -> IO ()
recordFullFetch tc uuid = do
  atomicModifyIORef' (tcPartialRef tc) (\m -> (Map.delete uuid m, ()))
  atomicModifyIORef' (tcForceFullRef tc) (\s -> (Set.delete uuid s, ()))
  _ <- (try (SF.remove (texPartialMarkerPath tc uuid))
          :: IO (Either SomeException ()))
  atomicModifyIORef' rangedFullsRef (\x -> (x + 1, ()))

-- | Ranged-fetch degrade path (per-texture graceful fallback): a PARTIAL
-- prefix failed to decode (decoder intolerant of the truncated codestream, or
-- a garbage prefix). Drop the bad prefix (disk file + marker + books) and
-- force the next fetch of this uuid to be FULL — the pump re-offers it on the
-- next 'requestTextures' publish (entry deleted), degrading this one texture
-- to exactly the pre-ranged behavior. Counted as [RangedTex] prefixFail.
prefixFailFallback :: TextureCache -> LLUUID -> Int -> IO ()
prefixFailFallback tc uuid nBytes = do
  let path = texDiskCachePath tc uuid
  _ <- (try (SF.remove path) :: IO (Either SomeException ()))
  _ <- (try (SF.remove (texPartialMarkerPath tc uuid)) :: IO (Either SomeException ()))
  atomicModifyIORef' (tcPartialRef tc) (\m -> (Map.delete uuid m, ()))
  atomicModifyIORef' (tcForceFullRef tc) (\s -> (Set.insert uuid s, ()))
  -- C1 review-fix (MAJOR 4): do NOT release the engine claim HERE. This runs INSIDE
  -- the claiming worker's still-in-flight decode (fetchAndDecodeTex); its `finally`
  -- releases the claim on exit (microseconds later). An early release would let the
  -- render filter re-publish this uuid mid-decode → a SECOND worker claims+decodes it
  -- (a duplicate decode/upload — the exact re-decode storm C1 kills) AND the first
  -- worker's finally would then erase the SECOND worker's fresh claim + reaper stamp.
  -- The finally's release is the correct re-offer point (the worker is done with it).
  atomicModifyIORef' (tcDecodedDiscardRef tc) (\m -> (Map.delete uuid m, ()))
  n <- atomicModifyIORef' rangedPrefixFailsRef (\x -> (x + 1, x + 1))
  when (n <= 5) $ do
    putStrLn $ "[RangedTex] prefixFail=" ++ show n ++ " " ++ uuidToString uuid
             ++ " (" ++ show nBytes ++ "B prefix undecodable -> full refetch)"
    hFlush stdout

-- | Refinement hook (Phase B v1): the sharpen pass wants a discard the PARTIAL
-- prefix can't deliver — schedule a FULL refetch that replaces the cache entry
-- and re-decodes through the normal pump path (delete the books entry → the
-- next 'requestTextures' publish re-offers the uuid; 'tcForceFullRef' makes
-- the fetch bypass both the partial disk entry and the Range header). The
-- engine keeps the coarse resident texture until the sharper decode lands and
-- the untextured gate keys on engine residency, so nothing re-hides. v1
-- fetches the whole file (no delta range); the disk prefix is kept until
-- overwritten so a failed refetch degrades to the current coarse state, not to
-- nothing. Counted as [RangedTex] refine.
scheduleRefineRefetch :: TextureCache -> LLUUID -> IO ()
scheduleRefineRefetch tc uuid = do
  atomicModifyIORef' (tcForceFullRef tc) (\s -> (Set.insert uuid s, ()))
  -- C1 review-fix (MAJOR 4): do NOT release the engine claim here. This is the
  -- render-thread refit pass over RESIDENT (already-resolved) textures — those are
  -- NOT claimed, so the release was a no-op for the actual trigger AND, were the uuid
  -- somehow in-flight on a worker, the early release would race that worker's `finally`
  -- (the re-claim/duplicate-decode interleave). The claim's owning worker releases it
  -- on exit; the render filter re-offers via the resolved/in-flight sets, not here.
  atomicModifyIORef' (tcDecodedDiscardRef tc) (\m -> (Map.delete uuid m, ()))
  n <- atomicModifyIORef' rangedRefinesRef (\x -> (x + 1, x + 1))
  when (n <= 5) $ do
    putStrLn $ "[RangedTex] refine=" ++ show n ++ " " ++ uuidToString uuid
             ++ " (prefix insufficient for sharpen target -> full refetch)"
    hFlush stdout

-- | Fetch J2C texture data from disk cache or HTTP. Returns raw J2C bytes.
-- Disk cache hit: reads off-heap, no HTTP. Disk miss: HTTP download + save to cache.
-- This function does NOT decode — caller handles J2K decode separately.
-- Ranged mode (Phase A): when 'rangedFetchEnabled' and the uuid is not
-- force-full, the HTTP fetch asks for only the first 'texPrefixBytes'
-- (Range: bytes=0-(N-1)); 206 with the full prefix = PARTIAL (recorded), a
-- short 206/200 = FULL, 416 = refetch without Range. Baked avatar textures
-- never come through here ('requestBakedTextures' → 'fetchFromUrl', always
-- full — official-viewer parity, avoids avatar blur).
fetchJ2CData :: TextureCache -> String -> LLUUID -> IO BS.ByteString
fetchJ2CData tc getTexCap uuid = do
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then fetchJ2CReplay tc (getTexCap ++ "/?texture_id=" ++ uuidToString uuid)
                           RA.ACTex uuid
    else fetchJ2CDataLive tc getTexCap uuid

-- | Replay-mode J2C bytes, in the hermetic-bundle consult order:
-- @canned capture HTTP → \<capture\>.assets bundle → disk cache → LOUD MISS@.
--
-- Disk is LAST, inverting the live order directly above, for the reason spelled
-- out at 'Viewer.MeshCache.fetchMeshReplay': disk is the mortal tier under the
-- 35 GB LRU, so serving from it silently turns a bundle gap into a scene that
-- quietly changes between runs of the same capture.
--
-- Ranged fetch, the 403→ViewerAsset fallback and the partial-marker bookkeeping
-- are all bypassed here. They are behaviours of a LIVE CDN conversation; a replay
-- has whole bodies or it has nothing, and re-deriving partial state from bytes
-- that were never fetched in ranges would invent state the capture never had.
fetchJ2CReplay :: TextureCache -> String -> RA.AssetClass -> LLUUID -> IO BS.ByteString
fetchJ2CReplay tc url cls uuid = do
  let uuidStr = uuidToString uuid
  mBytes <- RA.resolveCapturedAsset cls uuidStr url
  case mBytes of
    Just d | BS.length d >= 16 -> do
      -- F1: keep the capture's bytes on disk exactly as the live fetch keeps an HTTP body
      -- (see 'replayDiskSaveEnabled'). Fetch-worker thread, like the live call sites.
      -- [SEAL] Envy 12-18: in a sealed capture's replay a decrypted body never touches disk, so the
      -- F1 save is off for the whole replay (every asset body of a sealed capture is sealed).
      sealed <- NetReplay.replayIsSealed
      let saveOn = replayDiskSaveEnabled && not sealed
      when saveOn $ saveJ2CToDisk tc uuid d
      noteReplayDiskSave saveOn
      pure d
    _ -> do
      let cachePath = texDiskCachePath tc uuid
      onDisk <- SF.doesFileExist cachePath  -- [FRZFIX L0]
      d <- if onDisk then readFileOffHeap cachePath else pure BS.empty
      if BS.length d >= 16
        then do
          _ <- atomicModifyIORef' (tcDiskHits tc) (\x -> (x+1, x+1))
          noteCacheHit cachePath
          pure d
        else do
          _ <- atomicModifyIORef' (tcDiskMiss tc) (\x -> (x+1, x+1))
          RA.noteReplayMiss cls uuidStr url
          fail ("REPLAY-MISS " ++ RA.assetClassTag cls ++ " " ++ uuidStr)

fetchJ2CDataLive :: TextureCache -> String -> LLUUID -> IO BS.ByteString
fetchJ2CDataLive tc getTexCap uuid = do
  forceFull <- Set.member uuid <$> readIORef (tcForceFullRef tc)
  -- Check disk cache first — skip HTTP if we have the J2C data. A force-full
  -- uuid bypasses the disk (its cached bytes are a prefix being replaced); a
  -- partial-marked entry with ranged mode DISABLED is treated as a miss (stale
  -- prefix from a previous ranged-enabled run → refetch full).
  let cachePath = texDiskCachePath tc uuid
  onDisk <- SF.doesFileExist cachePath  -- [FRZFIX L0] safe exists: a held cache volume never holds a GC sync
  partialOnDisk <- if onDisk then SF.doesFileExist (texPartialMarkerPath tc uuid)
                             else pure False
  if onDisk && not forceFull && (rangedFetchEnabled || not partialOnDisk)
    then do
      -- [SAFEFILE] a read that throws (a fresh file still held by its writer, an evicted file) = empty = the
      -- re-download branch below, never a fetch failure (Envy [130957] 2026-11-06).
      j2cData <- SF.intactOrEmpty "TextureCache.fetchJ2CDataLive" cachePath
                   =<< SF.missOnIOError "TextureCache.fetchJ2CDataLive" cachePath BS.empty (readFileOffHeap cachePath)
      if BS.length j2cData >= 16
        then do
          _ <- atomicModifyIORef' (tcDiskHits tc) (\x -> (x+1, x+1))
          -- Refresh recency for the LRU cap (task #35). Without this the index's
          -- access times freeze at startup and the policy degrades to
          -- "least recently accessed AS OF PROCESS START", which over a long soak
          -- is close to arbitrary -- it would evict the entries being served most.
          noteCacheHit cachePath
          -- Restart path: rebuild the in-memory partial record from the
          -- sidecar marker (markers persist, the map doesn't).
          when partialOnDisk $
            atomicModifyIORef' (tcPartialRef tc)
              (\m -> (Map.insert uuid (BS.length j2cData) m, ()))
          pure j2cData
        else fetchFromHTTP forceFull  -- Corrupted cache entry, re-download
    else fetchFromHTTP forceFull
  where
    fetchFromHTTP ff = do
      -- Disk MISS funnel. Every path that gives up on the disk copy lands here --
      -- absent file, partial-marked entry under a non-ranged run, and the >=16-byte
      -- corruption check -- so the count needs no maintenance when a branch is added.
      _ <- atomicModifyIORef' (tcDiskMiss tc) (\x -> (x+1, x+1))
      let url = getTexCap ++ "/?texture_id=" ++ uuidToString uuid
      -- Log first URL for diagnostics
      totalAttempts <- readIORef (tcDecoded tc)
      totalFails <- readIORef (tcFailed tc)
      when (totalAttempts + totalFails == 0) $ do
        putStrLn $ "[TEX] First URL: " ++ redactCapUrl url
        hFlush stdout
      doFetch url (rangedFetchEnabled && not ff)
    doFetch url ranged = do
      req <- HC.parseRequest url
      let hdrs = ("Accept", "image/x-j2c")
               : [ ("Range", BS8.pack ("bytes=0-" ++ show (texPrefixBytes - 1)))
                 | ranged ]
          req' = req { HC.requestHeaders = hdrs }
      (status, j2cData) <- withHttpSlot (tcThrottle tc)
        httpResponseToOffHeapBS req' (tcManager tc)
      if status == 403
        then do
          -- CDN 403: try ViewerAsset fallback (authenticated endpoint; always
          -- a FULL fetch — keep the fallback maximally conservative)
          fallbackUrl <- readIORef (tcFallbackCap tc)
          if null fallbackUrl
            then fail "HTTP 403 (no fallback)"
            else do
              let retryUrl = fallbackUrl ++ "/?texture_id=" ++ uuidToString uuid
              putStrLn $ "[TEX 403-RETRY] " ++ uuidToString uuid ++ " via ViewerAsset"
              hFlush stdout
              fetchFromUrl tc uuid retryUrl
        else if status == 416 && ranged
        -- 416 = "you have everything" class reply to a Range ask — refetch FULL
        then doFetch url False
        else if status < 200 || status >= 300
        then fail $ "HTTP " ++ show status
        else do
          -- 206 with the whole prefix = PARTIAL; a 206 SHORTER than asked means
          -- the whole asset was smaller than the prefix (= FULL); 200 = server
          -- ignored the Range header (= FULL).
          let isPartial = ranged && status == 206
                       && BS.length j2cData >= texPrefixBytes
          -- Save to disk cache (best-effort)
          saveJ2CToDisk tc uuid j2cData
          if isPartial
            then recordPartialFetch tc uuid (BS.length j2cData)
            else recordFullFetch tc uuid
          pure j2cData

-- | Fetch J2C data from a specific URL, with disk cache. Returns raw J2C bytes.
-- ALWAYS a full-file fetch (no Range header) — this is the baked-avatar-texture
-- path ('requestBakedTextures' → 'startDownloadUrl') plus the 403 ViewerAsset
-- fallback, both of which must skip ranged mode (official-viewer parity; a
-- blurry baked composite blurs the whole avatar). A partial-marked disk entry
-- is treated as a miss so a prefix cached by the ranged path can never be
-- served where a full asset is required.
fetchFromUrl :: TextureCache -> LLUUID -> String -> IO BS.ByteString
fetchFromUrl tc uuid url = do
  replayActive <- NetReplay.isReplayActive
  if replayActive
    -- Baked-composite URLs are the @/texture/<agent>/<slot>/<uuid>@ path form, so
    -- the bundle keys them ACBake; classify the actual URL rather than assuming,
    -- because this same entry point also serves the 403→ViewerAsset retry whose
    -- URL is the ordinary query form.
    then fetchJ2CReplay tc url (maybe RA.ACBake fst (RA.classifyAssetUrl url)) uuid
    else fetchFromUrlLive tc uuid url

fetchFromUrlLive :: TextureCache -> LLUUID -> String -> IO BS.ByteString
fetchFromUrlLive tc uuid url = do
  -- Check disk cache first
  let cachePath = texDiskCachePath tc uuid
  onDisk <- SF.doesFileExist cachePath  -- [FRZFIX L0] safe exists: a held cache volume never holds a GC sync
  partialOnDisk <- if onDisk then SF.doesFileExist (texPartialMarkerPath tc uuid)
                             else pure False
  if onDisk && not partialOnDisk
    then do
      -- [SAFEFILE] a read that throws = empty = the re-download branch below (see fetchJ2CDataLive).
      j2cData <- SF.intactOrEmpty "TextureCache.fetchFromUrlLive" cachePath
                   =<< SF.missOnIOError "TextureCache.fetchFromUrlLive" cachePath BS.empty (readFileOffHeap cachePath)
      if BS.length j2cData >= 16
        then do
          _ <- atomicModifyIORef' (tcDiskHits tc) (\x -> (x+1, x+1))
          -- Refresh recency for the LRU cap (task #35). Without this the index's
          -- access times freeze at startup and the policy degrades to
          -- "least recently accessed AS OF PROCESS START", which over a long soak
          -- is close to arbitrary -- it would evict the entries being served most.
          noteCacheHit cachePath
          pure j2cData
        else doFetch  -- Corrupted, re-download
    else doFetch
  where
    doFetch = do
      -- Disk MISS funnel for the baked/URL fetch path (same rationale as fetchFromHTTP).
      _ <- atomicModifyIORef' (tcDiskMiss tc) (\x -> (x+1, x+1))
      req <- HC.parseRequest url
      let req' = req { HC.requestHeaders = [("Accept", "image/x-j2c")] }
      (status, j2cData) <- withHttpSlot (tcThrottle tc)
        httpResponseToOffHeapBS req' (tcManager tc)
      if status < 200 || status >= 300
        then fail $ "HTTP " ++ show status
        else do
          saveJ2CToDisk tc uuid j2cData
          recordFullFetch tc uuid  -- replaces any partial record + marker
          pure j2cData

-- | Request baked textures via the appearance service URL.
-- URL pattern: <appearanceUrl>/texture/<avatarUuid>/<regionName>/<textureUuid>
-- Takes a list of (regionName, textureUUID) pairs.
--
-- The memo metadata is derived from the SAME snapshots and retry maps as
-- `needed`; in particular, `brrNeededWasEmpty` is not inferred from `started`
-- (the active-download cap can make `started == 0` while work remains).  The
-- earliest wake is the wall-clock transition at which a failed bake below the
-- lifetime attempt cap becomes retryable without any state mutation.
data BakedRequestResult = BakedRequestResult
  { brrStarted          :: !Int
  , brrNeededWasEmpty   :: !Bool
  , brrNextRetryWake    :: !(Maybe Double)
  , brrNeededCount      :: !Int
  }

-- | Render-thread read of the texture-cache teleport generation.  The memo
-- caller uses this scalar to invalidate an empty derivation after
-- `clearTextureCache`; no cache state or ownership moves threads.
{-# INLINE getTextureCacheGeneration #-}
getTextureCacheGeneration :: TextureCache -> IO Int
getTextureCacheGeneration = readIORef . tcGeneration

-- | C6 positive control.  Default OFF; when armed, exactly one baked URL fetch
-- fails inside the existing baked fork, after the normal claim/accounting is in
-- place.  The next attempt uses the real URL.  This is replay evidence only:
-- no live leg may arm it, and the shipped/default path does not touch the refs.
{-# NOINLINE bakedFailOnceEnabled #-}
bakedFailOnceEnabled :: Bool
bakedFailOnceEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REQBAKED_FAIL_ONCE"
  pure (v == Just "1")

{-# NOINLINE bakedFailOnceArmedRef #-}
bakedFailOnceArmedRef :: IORef Bool
bakedFailOnceArmedRef = unsafePerformIO (newIORef bakedFailOnceEnabled)

-- target UUID, observed failure time, retryReady, retry-fired witness
{-# NOINLINE bakedFailOnceWitnessRef #-}
bakedFailOnceWitnessRef :: IORef (Maybe (LLUUID, Double, Double, Bool))
bakedFailOnceWitnessRef = unsafePerformIO (newIORef Nothing)

-- | BAKE-ADMIT: how many baked-texture fetches may be in flight at once.  This is
-- the bakes' OWN cap -- it is deliberately not shared with 'tcDownloads', which the
-- texture pump saturates.  Default 8 (ON, no flag needed); opt OUT / retune with
-- OPENGIRL_BAKE_CONCURRENCY=<n>, clamped to 1..64 so a typo cannot starve bakes to
-- zero again.  Read once (NOINLINE CAF).
{-# NOINLINE bakeConcurrency #-}
bakeConcurrency :: Int
bakeConcurrency = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_BAKE_CONCURRENCY"
  pure $! case mv >>= readMaybe of { Just n -> max 1 (min 64 n); _ -> 8 }

-- | BAKE-ADMIT: a bake stamp older than this is assumed orphaned (its fork died
-- without running its @finally@ -- which should not happen, this is the backstop)
-- and is pruned at admission.  Same 60 s threshold as 'reapStuckTextures'.  This is
-- what makes the cap unwedgeable: even a missed decrement frees itself in a minute.
bakeStuckSecs :: Double
bakeStuckSecs = 60.0

-- | BAKE-ADMIT diagnostic window: (window-start frame, starts summed over the
-- window, deepest pending backlog seen in the window).  One line per
-- 'bakeAdmitEveryFrames' render frames across ALL avatars, not per avatar.
-- Diagnostics stay ON -- this line is how the starvation fix is witnessed in a log.
{-# NOINLINE bakeAdmitWindowRef #-}
bakeAdmitWindowRef :: IORef (Int, Int, Int)
bakeAdmitWindowRef = unsafePerformIO (newIORef (0, 0, 0))

bakeAdmitEveryFrames :: Int
bakeAdmitEveryFrames = 600

{-# INLINE requestBakedTextures #-}
requestBakedTextures :: TextureCache -> String -> String -> [(String, LLUUID)] -> Int -> IO BakedRequestResult
requestBakedTextures tc appearanceUrl avatarUuid entries _maxConcurrent = do
  let validEntries = filter (\(_, u) -> not (isNull u)) entries
  -- C1 (cache-lineage migration): same engine-authoritative `needed` filter as
  -- requestTextures — subtract engineResolved + engineInFlight + permDropped +
  -- failedNotRetryable. KEEP the `take canStart` cap so the per-call forkIO bound
  -- survives (do NOT fetch all validEntries — a 50-avatar crowd is ~450 forkIOs/frame
  -- otherwise). The CEDownloading pre-write is DELETED; the de-dup is the engine claim.
  --
  -- C1 review-fix (MAJOR 3): this runs inside AssetCollect's per-avatar forM_, so the
  -- three engine snapshots come from the per-FRAME cache ('getFrameSnapshots') — taken
  -- ONCE per asset-collect pass and shared across all avatars + the same-frame
  -- requestTextures — NOT re-snapshotted per avatar (~150 snapshots/pass otherwise,
  -- each serializing the 8 fetch workers). Read (do NOT increment) the frame counter.
  now <- getMonotonicTime
  -- C4: the per-frame QUAD (resolved, inflight, dropped, FAILED) — failedNotRetryable
  -- reads the engine FAILED set (not the retired tcEntries) + the worker tcAttempts/backoff.
  (resolved, inflight, dropped, failedS) <- getFrameSnapshots tc
  -- BAKE-ADMIT: read the bakes' OWN in-flight map (NOT tcDownloads -- see the
  -- tcBakeInflight field note), pruning any stamp that outlived its fork in the same
  -- transaction so a lost decrement can never pin the cap shut.  The map holds at
  -- most 'bakeConcurrency' entries, so the filter is a handful of comparisons.
  (bakeHeld, attemptCounts) <- atomically $ do
    held0 <- readTVar (tcBakeInflight tc)
    let held = Map.filter (\t -> now - t <= bakeStuckSecs) held0
    when (Map.size held /= Map.size held0) $ writeTVar (tcBakeInflight tc) held
    a <- readTVar (tcAttempts tc)
    pure (held, a)
  retryReady <- readIORef (tcRetryReady tc)
  let maxRetries = 8 :: Int  -- C4-fix: lifetime cap (was 3) — see requestTextures note;
                             -- backoff (markFailed) keeps the higher cap storm-free.
      failedNotRetryable u =
        Set.member u failedS
        && ( Map.findWithDefault 0 u attemptCounts >= maxRetries
          || now < Map.findWithDefault 0 u retryReady )
      needed = [ p | p@(_, u) <- validEntries
                   , not (Set.member u resolved)
                   , not (Set.member u inflight)
                   , not (Set.member u dropped)
                   , not (failedNotRetryable u) ]
      -- C6 retry-wake witness for the generation-gated caller memo.  Include
      -- every failed valid bake below the lifetime cap, even while its wake is
      -- in the past: a past wake deliberately keeps the memo disarmed until
      -- the retry is claimed or a fresh failure stamps a future wake.
      nextRetryWake = foldl'
        (\acc (_, u) ->
          if Set.member u failedS
             && Map.findWithDefault 0 u attemptCounts < maxRetries
            then let t = Map.findWithDefault 0 u retryReady
                 in Just $! maybe t (min t) acc
            else acc)
        Nothing validEntries
      -- BAKE-ADMIT: bakes are budgeted against bakes.  The second filter is the
      -- local no-double-fork guard: the engine claim in 'needed' already covers it,
      -- but a uuid we forked ourselves must never eat a slot twice.  Filter BEFORE
      -- the take so an in-flight bake does not consume this frame's budget.
      canStart = max 0 (bakeConcurrency - Map.size bakeHeld)
      toFetch0 = take canStart [ p | p@(_, u) <- needed, not (Map.member u bakeHeld) ]
      -- Ensure trailing slash on appearance URL
      baseUrl = if null appearanceUrl then ""
                else if last appearanceUrl == '/' then appearanceUrl
                else appearanceUrl ++ "/"
  -- [UPLGATE] start only the bakes the backlog has room for; a deferred bake waits at most
  -- 'uplGateBakeBoundSecs'. A deferred bake stays in `needed`, so the caller memo cannot arm and the
  -- next frame offers it again.
  toFetch <- uplGateBakes tc now (Map.size bakeHeld) toFetch0
  -- [UPLREJECT-TOTAL] remember every started bake id, so a later reject can be counted as a bake reject.
  unless (null toFetch) $
    atomicModifyIORef' uplBakeIdsRef (\s -> (foldl' (flip Set.insert) s (map snd toFetch), ()))
  -- [BAKE-OVERCAP] row 69 v4: the same ids go to the engine, which lets a marked bake take the backlog past the
  -- cap by its allowance (64 MiB; 'uplGateBakeOverCap'). Marked in both gate arms: the allowance is an engine
  -- rule with its own opt-out (OPENGIRL_BAKE_OVERCAP=0), not part of the Haskell gate. Lock-free FFI, a few
  -- per frame at most (only started bakes).
  forM_ toFetch $ \(_, u) -> BS.useAsCString (uuidBytes u) (rendererTextureMarkBake . castPtr)
  -- The C6 proof is emitted at the actual retry offer, not inferred from a
  -- later success.  This check is absent from the default path by the CAF guard.
  when bakedFailOnceEnabled $ do
    mw <- readIORef bakedFailOnceWitnessRef
    case mw of
      Just (target, failedAt, readyAt, False)
        | target `elem` map snd toFetch && now >= readyAt -> do
            writeIORef bakedFailOnceWitnessRef
              (Just (target, failedAt, readyAt, True))
            putStrLn $ "[BAKEMEMO-SABOTAGE] retry-fire uuid="
                    ++ take 8 (uuidToString target)
                    ++ " now=" ++ show now
                    ++ " retryReady=" ++ show readyAt
                    ++ " lateBy=" ++ show (now - readyAt)
            hFlush stdout
      _ -> pure ()
  -- Claim each before spawning (engine atomic de-dup, same as the pump worker). A
  -- claim that loses (another path already has it) is skipped. Only winners spawn.
  started <- fmap (length . filter id) $
    mapM (\(region, uuid) -> do
      ok <- rendererTextureTryClaim (uuidBytes uuid)
      if not ok
        then pure False
        -- C1 review-fix (MAJOR 5): guard the claim→spawn gap so an exception before
        -- startDownloadUrl's forkbody `finally` arms can't leak the engine claim.
        -- The spawned finally still releases on its own exit (idempotent double-release).
        else (`onException` rendererTextureReleaseClaim (uuidBytes uuid)) $ do
          atomically $ modifyTVar' (tcDownloads tc) (+ 1)
          -- [ALLOCBRACKET] bakeIns — SIBLING insert site. Carried so that a zero
          -- on siteA/siteB is interpretable: this file has SIX tcInflightSince
          -- mutation sites, not three, and instrumenting only the pump path
          -- would let baked-texture churn read as absent churn. Trigger: a baked
          -- avatar texture fetch (needs an appearance-service URL) — zero on any
          -- run that never fetched a bake.
          abI0 <- getAllocationCounter
          atomicModifyIORef' (tcInflightSince tc) (\m -> (Map.insert uuid now m, ()))  -- ATOMIC: see runOne
          abI1 <- getAllocationCounter
          abNote abSiteBakeIns (abI0 - abI1)
          let url = baseUrl ++ "texture/" ++ avatarUuid ++ "/" ++ region ++ "/" ++ uuidToString uuid
          startDownloadUrl tc uuid url
          pure True
      ) toFetch
  -- BAKE-ADMIT diagnostic (ON by default, ~1 line per 600 render frames total).
  -- Cost per call is one IORef read + one atomicModifyIORef'.
  let pendingN = length needed
  frameNow <- readIORef (tcRenderFrameRef tc)
  mline <- atomicModifyIORef' bakeAdmitWindowRef $ \(w0, sAcc, pMax) ->
    let sAcc' = sAcc + started
        pMax' = max pMax pendingN
    in if frameNow - w0 >= bakeAdmitEveryFrames
         then ((frameNow, 0, 0), Just (sAcc', pMax'))
         else ((w0, sAcc', pMax'), Nothing)
  case mline of
    Nothing -> pure ()
    Just (winStarted, winPending) -> do
      heldNow <- Map.size <$> readTVarIO (tcBakeInflight tc)
      putStrLn $ "[BAKE-ADMIT] inflight=" ++ show heldNow
              ++ " started=" ++ show winStarted
              ++ " pending=" ++ show winPending
      hFlush stdout
  pure $! BakedRequestResult started (null needed) nextRetryWake pendingN

-- | Start an async download from a specific URL (for baked textures).
-- Fetch J2C, then decode+upload (QSem-throttled).
-- C1 (cache-lineage migration): the engine CLAIM (taken in requestBakedTextures
-- before this spawn) is RELEASED here via a single `finally` that wraps the whole
-- outer forkIO body, so it is freed on EVERY exit — fetch fail, TP-discard
-- (curGen/=spawnGen), decode success, or any exception. The same finally drops the
-- claim clock (tcInflightSince) and the active-download count, bracketing them to the
-- claim lifetime. Decode now runs INLINE in the outer forkIO (still QSem-throttled),
-- so one finally covers fetch+decode (the pump-worker backpressure model); the baked
-- set is tiny so holding the slot across decode is fine.
--
-- INC-2c: the same worker-local arbiter as 'fetchAndDecodeTex' — an accepted pool
-- submit transfers claim+stamp+count to 'drainJ2cCompletions' and this finally
-- releases nothing. The ref is created INSIDE the forkIO so each spawned body owns
-- its own; hoisting it above the fork would share one ref across spawns.
startDownloadUrl :: TextureCache -> LLUUID -> String -> IO ()
startDownloadUrl tc uuid url = do
  spawnGen <- readIORef (tcGeneration tc)
  -- BAKE-ADMIT: claim the bake slot HERE, synchronously on the calling (render)
  -- thread, not inside the fork.  'requestBakedTextures' runs once PER AVATAR inside
  -- one asset-collect pass, so a slot taken only when the fork happens to get
  -- scheduled would let every avatar in the pass see the same empty map and
  -- over-admit.  Released by the fork's `finally` below -- exactly one insert per
  -- fork, exactly one delete per fork exit.
  slotAt <- getMonotonicTime
  atomically $ modifyTVar' (tcBakeInflight tc) (Map.insert uuid slotAt)
  _ <- forkIO $ do
   asyncOwned <- newIORef False
   (`finally` releaseClaimAndAccounting asyncOwned) $ do
    -- Check generation before downloading — skip if TP happened
    curGen <- readIORef (tcGeneration tc)
    when (curGen == spawnGen) $ do
      -- Phase 1: Fetch J2C data (disk or HTTP)
      forceFailure <- if bakedFailOnceEnabled
        then atomicModifyIORef' bakedFailOnceArmedRef (\armed -> (False, armed))
        else pure False
      when forceFailure $ do
        putStrLn $ "[BAKEMEMO-SABOTAGE] force-fail uuid="
                ++ take 8 (uuidToString uuid)
        hFlush stdout
      result <- try
        (if forceFailure
           then fail "OPENGIRL_REQBAKED_FAIL_ONCE injected failure"
           else fetchFromUrl tc uuid url)
        :: IO (Either SomeException BS.ByteString)
      curGen2 <- readIORef (tcGeneration tc)
      when (curGen2 == spawnGen) $ do
        case result of
          Left e -> do
            markFailed tc uuid (show e)
            when forceFailure $ do
              failedAt <- getMonotonicTime
              retryMap <- readIORef (tcRetryReady tc)
              let readyAt = Map.findWithDefault failedAt uuid retryMap
              writeIORef bakedFailOnceWitnessRef
                (Just (uuid, failedAt, readyAt, False))
              putStrLn $ "[BAKEMEMO-SABOTAGE] failed uuid="
                      ++ take 8 (uuidToString uuid)
                      ++ " now=" ++ show failedAt
                      ++ " retryReady=" ++ show readyAt
                      ++ " backoff=" ++ show (readyAt - failedAt)
              hFlush stdout
            n <- atomicModifyIORef' (tcFailed tc) (\x -> (x+1, x+1))
            when (n <= 5) $ do
              putStrLn $ "[TEX FAIL #" ++ show n ++ "] " ++ uuidToString uuid
                       ++ " exception: " ++ take 200 (show e)
              hFlush stdout
          Right j2cData -> do
            -- Phase 2: Decode + upload (QSem-throttled, INLINE so the finally covers it)
            bracket_ (waitQSem (tcDecodeSem tc)) (signalQSem (tcDecodeSem tc)) $ do
              curGen3 <- readIORef (tcGeneration tc)
              when (curGen3 == spawnGen) $
                decodeAndUploadJ2KClaimed tc uuid j2cData asyncOwned
  pure ()
 where
  releaseClaimAndAccounting asyncOwned = do
    -- BAKE-ADMIT: free the bake slot UNCONDITIONALLY, before the ownership branch.
    -- The slot bounds concurrent bake FETCH WORKERS, and this worker is done either
    -- way: on the async-transfer path the J2C bytes now belong to the engine pool and
    -- the engine CLAIM (which 'needed' already subtracts) is what keeps the uuid from
    -- being re-offered, so holding a fetch slot for it would only throttle bakes for
    -- work this thread is no longer doing.  Map.delete of an absent key is a no-op,
    -- so a double release is harmless.
    atomically $ modifyTVar' (tcBakeInflight tc) (Map.delete uuid)
    owned <- readIORef asyncOwned
    if owned
      then uplGateBakePoolAdd uuid   -- the pool has it: claim+stamp+count now belong to the drain.
                                     -- [UPLGATE] the bake gate still counts it until the drain sees it.
      else do
        rendererTextureReleaseClaim (uuidBytes uuid)             -- C1: free the engine claim
        -- [ALLOCBRACKET] bakeDel — SIBLING delete site (baked-texture sync
        -- completion). Same trigger as bakeIns.
        abJ0 <- getAllocationCounter
        atomicModifyIORef' (tcInflightSince tc) (\m -> (Map.delete uuid m, ()))  -- ATOMIC: see runOne
        abJ1 <- getAllocationCounter
        abNote abSiteBakeDel (abJ0 - abJ1)
        atomically $ modifyTVar' (tcDownloads tc) (\x -> max 0 (x - 1))
        atomicModifyIORef' j2cFinallyReleaseRef (\x -> (x + 1, ()))

-- | Choose a JPEG-2000 resolution-reduction (discard) level from a texture's
-- squared camera distance (meters^2). Reduced-resolution decode skips the finest
-- wavelet levels → far less EBCOT entropy work (the decode bottleneck) for distant
-- textures, while keeping near textures crisp. Unknown distance (0.0, e.g. a UUID
-- not yet in the dist map) maps to 0 = full res — the safe default. Capped at 3
-- (1/8) for F1. Thresholds gate distant visual quality and are intended to be tuned.
-- | Reduced-resolution decode is ON by default. Set env OPENGIRL_DECODE_FULLRES=1
-- to force full-resolution decode for every texture (the A/B baseline + a live
-- kill-switch if distant quality regresses). Read once (NOINLINE CAF).
{-# NOINLINE reducedResEnabled #-}
reducedResEnabled :: Bool
reducedResEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_DECODE_FULLRES"
  pure (v /= Just "1")

-- | Task #9 (2026-06-03) — VRAM-pressure adaptive texture resolution.
-- The texture pump now loads the full set, pushing VRAM to ~96% where the engine
-- SKIPS GPU uploads (texture_manager evict@80%/skip@90%) → textures
-- decoded-but-NOT-applied. Under VRAM pressure we boost the decode discard level
-- so each texture decodes SMALLER (reduced-res decode — the OpenJPEG CPU path
-- honors discardLevel via cp_reduce), shrinking each upload so more fit under the engine ceiling → get
-- applied. Default ON (yeuph 2026-06-03: "I want adaptive texture always on") — it is
-- the primary mitigation for the VK_ERROR_OUT_OF_DEVICE_MEMORY crash at dense regions
-- (TestVenue maxed the RTX 2060's 6 GB VRAM). Under no pressure vramBoost=0 so it's a no-op
-- (byte-identical to the distance-only baseline); it only shrinks textures when VRAM is
-- actually tight. Opt OUT with OPENGIRL_VRAM_TEX_ADAPT=0.
{-# NOINLINE vramTexAdaptEnabled #-}
vramTexAdaptEnabled :: Bool
vramTexAdaptEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_VRAM_TEX_ADAPT"
  pure (v /= Just "0")

-- | Latest VRAM-usage ratio (0..1), published once per frame by the eviction
-- loop (MeshEviction) which already computes it from FrameStats. Read by the
-- texture decode path to bias the discard level. Mirrors MeshCache.lodBiasRef.
{-# NOINLINE vramPressureRef #-}
vramPressureRef :: IORef Float
vramPressureRef = unsafePerformIO (newIORef 0.0)

-- | Publish the current VRAM-usage ratio for the texture decode path. Called
-- once per frame by the eviction loop next to setLodBias (it already computes
-- vramRatio from FrameStats). Cheap IORef write; the value is only *applied*
-- when OPENGIRL_VRAM_TEX_ADAPT=1.
setTextureVramPressure :: Float -> IO ()
setTextureVramPressure = writeIORef vramPressureRef

getTextureVramPressure :: IO Float
getTextureVramPressure = readIORef vramPressureRef

-- | VRAM residency (Step 2b): latest FAST VRAM ratio from the synchronous engine
-- byte counter (m_liveTextureSizeBytes), published once per frame by the eviction
-- loop. Unlike 'vramPressureRef' (the ~1s-lagged driver-heap read, which stays
-- pinned at saturation), this reflects a demote's freed bytes the SAME frame, so the
-- residency re-fit loop steers its pressure floor on it — no overshoot from acting
-- on a stale signal. (Live-validated in Step 1: tracked 91→61% while the lagged
-- vramP held pinned at 90%.)
{-# NOINLINE vramFastRef #-}
vramFastRef :: IORef Float
vramFastRef = unsafePerformIO (newIORef 0.0)

setTextureVramFast :: Float -> IO ()
setTextureVramFast = writeIORef vramFastRef

getTextureVramFast :: IO Float
getTextureVramFast = readIORef vramFastRef

-- | [SENSOR-TRUTH] F2 (lane-BUG 2026-10-19): the engine VRAM governor's drift-corrected
-- device use and its release (low-water) line, as fractions of the budget, published once
-- per frame by the eviction loop next to 'setTextureVramFast'. 'Nothing' = the engine has
-- no budget yet, or the opt-out OPENGIRL_TEX_SENSOR_TRUTH=0 (then sharpen keeps master's
-- fast-sensor gate). Read ONLY by the sharpen gate: the demote gate and the pressure floor
-- stay on the texture fraction, because a demote frees pool occupancy, not driver commit,
-- so a device-keyed demote could never satisfy itself (MeshEviction.hs, 07-04 note).
{-# NOINLINE vramDeviceRef #-}
vramDeviceRef :: IORef (Maybe (Float, Float))
vramDeviceRef = unsafePerformIO (newIORef Nothing)

setTextureVramDevice :: Maybe (Float, Float) -> IO ()
setTextureVramDevice = writeIORef vramDeviceRef

-- | [SENSOR-TRUTH] the one switch, Haskell side (the engine reads the same variable). Default
-- ON; OPENGIRL_TEX_SENSOR_TRUTH=0 = master: the engine publishes no device fraction, so sharpen
-- keeps the fast texture gate, and the refit vendor guard ('runTextureRefitPass') is off.
{-# NOINLINE sensorTruthEnabled #-}
sensorTruthEnabled :: Bool
sensorTruthEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_TEX_SENSOR_TRUTH"

-- | The sharpen pressure gate, ONE definition for both of its sites: the eviction loop's
-- call-site gate ('sharpenPassEligible') and the in-pass 'sharpenOk' of 'runTextureRefitPass'
-- (which feeds the candidate scan). Device fraction when the engine publishes one, else master's
-- fast texture fraction.
sharpenGateOpen :: Float -> Maybe (Float, Float) -> Bool
sharpenGateOpen _ (Just (usedFrac, releaseFrac)) = usedFrac < min sharpenHardCeil releaseFrac
sharpenGateOpen vramFast Nothing                 = vramFast < sharpenHardCeil

-- | Witness text for the device fraction: "used%/release%", or "off" (no budget / opt-out).
showVramDevice :: Maybe (Float, Float) -> String
showVramDevice Nothing = "off"
showVramDevice (Just (u, r)) =
  show (round (u * 100) :: Int) ++ "%/" ++ show (round (r * 100) :: Int) ++ "%"

-- | SELF-BAKED texture exemption (2026-06-17, self-avatar-head TP-regression fix).
-- The self avatar's baked textures (head/upper/lower/eyes/hair/skirt + the extended
-- arm/leg/aux bakes) are a TINY, FIXED, always-near set (~11 UUIDs). They must
-- ALWAYS decode and refine to full MIP (discard 0): they are the user's own face/
-- beard, in frame every frame, and the sole reason for the post-TP "low-res head
-- that never sharpens" bug — on TP 'clearTextureCache' wipes the decoded-discard
-- state, the head re-decodes COARSE under the VRAM-pressure discard boost
-- ('computeDiscardLevel' vramBoost), and the only re-sharpen mechanism (the refit
-- SHARPEN pass) both excludes self textures AND has a hard ceiling (sharpenHardCeil
-- 0.88) that dense regions sit above (fast 0.85-0.89), so the head stays coarse
-- forever. The fix: hold the self's baked UUIDs here, exempt them from the discard
-- boost on decode (always discard 0) and force-sharpen them to 0 if a coarse decode
-- ever slips through (e.g. decoded before this set was populated, or from a partial
-- prefix). It is a tiny fixed set, so always-full-MIP costs negligible VRAM.
--
-- THREAD MODEL: WRITTEN by 'setSelfBakedTextures' — called from the AvatarAppearance
-- handler (UDP thread, login + appearance updates) and the post-TP baked-reapply path
-- (render/main thread). READ by the decode worker threads (decodeAndUploadJ2K via
-- 'isSelfBakedTexture') and the render thread (the refit/sharpen pass). A plain IORef
-- with atomic full-Set replacement is sufficient: writes are whole-Set swaps (never
-- in-place mutation), reads take a consistent snapshot, and a stale read at worst
-- delays the exemption by a frame (the next decode/sharpen self-corrects). The set is
-- never cleared on TP — the self's baked UUIDs persist across regions.
{-# NOINLINE selfBakedTexRef #-}
selfBakedTexRef :: IORef (Set.Set LLUUID)
selfBakedTexRef = unsafePerformIO (newIORef Set.empty)

-- | Publish the SELF avatar's baked texture UUIDs (the ~11 baked-TE-index UUIDs).
-- Idempotent whole-Set replacement; null UUIDs are filtered by the caller's
-- 'selfBakedFromTextureIDs'. Safe to call repeatedly (login, appearance update, TP).
setSelfBakedTextures :: [LLUUID] -> IO ()
setSelfBakedTextures uuids = do
  let new = Set.fromList uuids
  prev <- readIORef selfBakedTexRef
  writeIORef selfBakedTexRef new
  -- [TPFIX A1] the self bakes join the ENGINE pin group (see 'publishEnginePins'); post only on a change.
  when (selfBakePinOn && prev /= new) $ do
    putStrLn $ "[TEXPIN] self bake pin set -> " ++ show (Set.size new) ++ " textures"
    hFlush stdout
    publishEnginePins

-- | [TPFIX A1] (lane B 2026-09-30, owner bug P/_LANEB_WED_TP_TEXLOSS_2026-09-30.md). The ENGINE pin group now
-- mirrors the HUD set AND the SELF avatar's baked textures. Until now only the HUD set was mirrored, so the TP
-- clear, LRU eviction and the VRAM governor could all take the self bakes; a self bake that then failed to come
-- back left his Bakes-on-Mesh faces (head, arms, hands) ABSENT by owner rule 06-27 until a relaunch. Engine pins
-- survive the TP clear, are never LRU-evicted, and the governor skips them in every stage (skipPinned). The self
-- set is ~11 textures, so pinning them full-res costs little. Opt-out OPENGIRL_SELFBAKE_PIN=0 (HUD set only).
{-# NOINLINE selfBakePinOn #-}
selfBakePinOn :: Bool
selfBakePinOn = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_SELFBAKE_PIN"

-- | The two pinned sets are written from different threads (AvatarAppearance on the UDP thread, the HudCache
-- tick on the render thread), so read-both-then-post is serialized: the last post always carries both latest
-- sets. The post itself only moves a vector under the engine's leaf lock (applied on the render thread).
{-# NOINLINE enginePinLock #-}
enginePinLock :: MVar ()
enginePinLock = unsafePerformIO (newMVar ())

publishEnginePins :: IO ()
publishEnginePins = withMVar enginePinLock $ \_ -> do
  hud  <- readIORef hudPinnedTexRef
  self <- readIORef selfBakedTexRef
  let uuids = if selfBakePinOn then Set.union hud self else hud
      raw   = BS.concat (map uuidBytes (Set.toList uuids))
  BS.useAsCStringLen raw $ \(p, n) ->
    rendererSetHudPinnedTextures (castPtr p) (fromIntegral (n `div` 16))

-- | Is this UUID one of the SELF avatar's baked textures? Consulted by the decode
-- path (force discard 0, skip the VRAM boost) and the refit sharpen pass (always
-- eligible to refine to 0, ignoring the hard ceiling). Empty set (appearance not yet
-- known) → always False → byte-identical to the pre-fix behaviour.
isSelfBakedTexture :: LLUUID -> IO Bool
isSelfBakedTexture uuid = Set.member uuid <$> readIORef selfBakedTexRef

-- | HUD LOCAL-CACHE pin (2026-07-10, HudCache arc). The HUD's referenced texture
-- UUIDs (live hudResolved ∪ cached-record textures for attached HUD roots) must
-- behave exactly like the self-baked set: decode at full MIP (discard 0), be exempt
-- from the VRAM-pressure discard boost, never be a re-fit DEMOTE candidate, and be
-- an ALWAYS-eligible SHARPEN-to-0 candidate — even when the same UUID is also in the
-- 'selfTexUUIDs' exempt set (that self-exclusion is the root cause of HUD faces being
-- stuck low-res forever: their distMap composed to ~region-origin, they decoded
-- coarse, and the only re-sharpen mechanism excluded them). A HUD is a tiny fixed
-- always-in-face set, so always-full-MIP costs negligible VRAM.
--
-- THREAD MODEL: identical to 'selfBakedTexRef' — written by 'setHudPinnedTextures'
-- (render thread, HudCache tick, whole-Set swap only) and read by the decode workers
-- ('isHudPinnedTexture') and the render-thread refit pass. Stale read at worst delays
-- the pin by a frame; the next decode/sharpen self-corrects. Empty set (no HUD seen
-- yet) → always False → byte-identical to the pre-pin behaviour.
{-# NOINLINE hudPinnedTexRef #-}
hudPinnedTexRef :: IORef (Set.Set LLUUID)
hudPinnedTexRef = unsafePerformIO (newIORef Set.empty)

-- | Publish the HUD-pinned texture UUID set (whole-Set replacement). Prints [TEXPIN]
-- only when the set actually changes (never per-frame — the caller already
-- change-gates, this double-guards).
--
-- PIN-RACE REPAIR: a HUD texture that decoded COARSE before the pin published
-- (login burst decodes land at +5-10s; the pin publishes when hudCacheTick first
-- sees the root, ~+10-30s) would stay coarse forever — the sharpen executor that
-- should promote it never completes on this box ([Sharpen] doneTotal=0, task #9).
-- So on every NEWLY-pinned uuid whose resident discard is > 0, re-decode the
-- on-disk J2C directly (readRefitJ2C → decodeAndUploadJ2K now sees hudPinned ⇒
-- discard 0). Runs on the caller's (render) thread: bounded by the HUD set size
-- (≤ ~10 small UI textures, once per membership change); the GPU decode itself is
-- queued async engine-side, so the cost here is the disk read.
{-# INLINE setHudPinnedTextures #-}
setHudPinnedTextures :: TextureCache -> Set.Set LLUUID -> IO ()
setHudPinnedTextures tc uuids = do
  prev <- readIORef hudPinnedTexRef
  writeIORef hudPinnedTexRef uuids
  when (prev /= uuids) $ do
    putStrLn $ "[TEXPIN] HUD pin set -> " ++ show (Set.size uuids) ++ " textures"
    hFlush stdout
    -- [HUDPIN] Mirror the set into the ENGINE pin group. Until now it only steered decode priority
    -- here, and the TP clear spared nothing but the engine's own system pins (cloud sprite, sun, moon),
    -- so every TP dropped the HUD's textures: white HUDs (owner 27b). Engine pins survive the TP
    -- clear and LRU eviction; a texture that leaves the set (detach) is unpinned again, no leak.
    -- [TPFIX A1] posted together with the self bakes (one engine pin group, serialized).
    publishEnginePins
    decoded <- readIORef (tcDecodedDiscardRef tc)
    let coarseNew = [ u | u <- Set.toList (Set.difference uuids prev)
                        , Just d <- [Map.lookup u decoded], d > 0 ]
    forM_ coarseNew $ \u -> do
      mJ2C <- readRefitJ2C tc u
      case mJ2C of
        Nothing  -> pure ()   -- not on disk (never fetched): normal pipeline handles it
        Just j2c -> do
          decodeAndUploadJ2K tc u j2c
          putStrLn $ "[TEXPIN] re-decode coarse pinned " ++ take 8 (uuidToString u)
          hFlush stdout

-- | Is this UUID a HUD-pinned texture? Consulted by the decode path (force discard 0,
-- skip the VRAM boost) and the refit pass (never-demote, always-sharpen-eligible).
isHudPinnedTexture :: LLUUID -> IO Bool
isHudPinnedTexture uuid = Set.member uuid <$> readIORef hudPinnedTexRef

-- | Decode-discard histogram (levels 0..4), bumped per texture decode when the
-- VRAM-adapt flag is on. Surfaced in the eviction loop's [QualBias] log so the
-- live visual gate is data-backed: shows the texture set actually decoding
-- smaller as VRAM pressure rises. Cheap atomic; OFF path never touches it.
{-# NOINLINE texDiscardHistRef #-}
texDiscardHistRef :: IORef (Int,Int,Int,Int,Int)
texDiscardHistRef = unsafePerformIO (newIORef (0,0,0,0,0))

bumpTexDiscardHist :: Int -> IO ()
bumpTexDiscardHist lvl = atomicModifyIORef' texDiscardHistRef $ \(a,b,c,d,e) ->
  case lvl of
    0 -> ((a+1,b,c,d,e), ())
    1 -> ((a,b+1,c,d,e), ())
    2 -> ((a,b,c+1,d,e), ())
    3 -> ((a,b,c,d+1,e), ())
    _ -> ((a,b,c,d,e+1), ())

-- | Snapshot the discard histogram (cumulative counts at levels 0..4).
getTexDiscardHist :: IO (Int,Int,Int,Int,Int)
getTexDiscardHist = readIORef texDiscardHistRef

-- ---------------------------------------------------------------------------
-- RE-FIT (Increment 3): adaptive-texture re-fit policy.
-- ---------------------------------------------------------------------------

-- | Master switch for the re-fit pass. Default ON — it is a core VRAM-fit
-- mechanism (yeuph 2026-06-06: core features must NOT ship default-OFF). Shrinks
-- already-resident, too-sharp textures under sustained VRAM pressure so a dense
-- crowd fits a 6GB GPU. Set OPENGIRL_TEX_REFIT=0 to opt out (A/B kill-switch).
-- Read once (NOINLINE CAF).
{-# NOINLINE texRefitEnabled #-}
texRefitEnabled :: Bool
texRefitEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_TEX_REFIT"
  pure (v /= Just "0")

-- ---------------------------------------------------------------------------
-- REFITSCAN-MT (2026-09-05, JobSys arc) — the candidate scan as a C++ kernel
-- ---------------------------------------------------------------------------
-- Design: _JOBSYS_RUNG_NEXT_DESIGN.md. The three candidate comprehensions in
-- 'runTextureRefitPass' are ~7 LLUUID-keyed Map/Set probes per resident texture,
-- twice, on hs-render — the evRfPassMs mass (6-9.5 ms per firing pass at 3-5k
-- resident textures, 1.9 ms/frame mean under CAM_STRESS). 'refitScanRun' evaluates
-- the same per-texture function over the same values as job_parallel_for chunks.

-- | Master switch. __DEFAULT-ON, opt-OUT @OPENGIRL_REFITSCAN=0@__ (the legacy Haskell
-- comprehensions, verbatim). Also forced OFF — loudly — when the FFI layout check
-- fails ('refitScanAbiOk'), so a drifted struct can never feed the kernel mis-laid bytes.
{-# NOINLINE refitScanEnabled #-}
refitScanEnabled :: Bool
refitScanEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REFITSCAN"
  let envOn = v /= Just "0"
      on    = envOn && refitScanAbiOk
  putStrLn $
    if not envOn
      then "[REFITSCAN] OFF (OPENGIRL_REFITSCAN=0; legacy Haskell candidate comprehensions)"
      else if not refitScanAbiOk
        then "[REFITSCAN] OFF — FFI layout check FAILED (see the [REFITSCAN] ABI line); legacy comprehensions in force"
        else "[REFITSCAN] ON (C++ lock-free candidate scan, engine/refit_scan.cpp; oracle every "
             ++ show refitScanOracleEvery ++ " kernel passes; OPENGIRL_REFITSCAN=0 restores the Haskell comprehensions)"
  hFlush stdout
  pure on

-- | [REFITSCAN-ORACLE] cadence in KERNEL PASSES (not frames — the pass fires on
-- ~15-25 % of eviction passes, so a frame residue would alias with its cadence).
-- Default 8; 0 disables the oracle. Every oracle pass ALSO pays the legacy
-- comprehensions (that is the reference), so the default keeps ~1/8 of the old cost.
-- | REFITTABLES rung 8 (2026-09-09), __DEFAULT-ON__: the kernel snapshots the engine's
-- resolution / max-repeat maps itself; Haskell no longer lists them and pokes them back on
-- every pass. @OPENGIRL_REFITTABLES=0@ restores the Haskell round-trip byte-identically.
-- Only meaningful with the kernel arm ('refitScanEnabled'); the legacy arm is unchanged.
{-# NOINLINE refitTablesRelocOn #-}
refitTablesRelocOn :: Bool
refitTablesRelocOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REFITTABLES"
  pure $! v /= Just "0"

{-# NOINLINE refitTablesCopyRef #-}
refitTablesCopyRef :: IORef Int
refitTablesCopyRef = unsafePerformIO (newIORef 0)

{-# NOINLINE refitScanOracleEvery #-}
refitScanOracleEvery :: Int
refitScanOracleEvery = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFITSCAN_ORACLE_EVERY"
  pure $! case mv >>= readMaybe of { Just n | n >= 0 -> n; _ -> 8 }

-- | NEGCTL (diagnostic, the ONE class allowed to default-off): perturb the oracle's
-- REFERENCE so every oracle pass MUST report mism >= 1 and print DRIFT. Production
-- output is never touched. A silent NEGCTL leg = the oracle is dead; do not ship.
{-# NOINLINE refitScanNegctl #-}
refitScanNegctl :: Bool
refitScanNegctl = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REFITSCAN_NEGCTL"
  let on = v == Just "1"
  when on $ do
    putStrLn "[REFITSCAN] NEGCTL ARMED (OPENGIRL_REFITSCAN_NEGCTL=1) — the oracle REFERENCE is perturbed; every oracle pass MUST print [REFITSCAN-ORACLE] DRIFT"
    hFlush stdout
  pure on

-- Kernel-pass counter (oracle + witness cadence), oracle cumulative compare / mismatch
-- counts, and the count of passes the kernel refused (fell back to legacy).
{-# NOINLINE refitScanPassRef #-}
refitScanPassRef :: IORef Int
refitScanPassRef = unsafePerformIO (newIORef 0)
{-# NOINLINE refitScanOracleCmpRef #-}
refitScanOracleCmpRef :: IORef Int
refitScanOracleCmpRef = unsafePerformIO (newIORef 0)
{-# NOINLINE refitScanOracleMismRef #-}
refitScanOracleMismRef :: IORef Int
refitScanOracleMismRef = unsafePerformIO (newIORef 0)
{-# NOINLINE refitScanRefusedRef #-}
refitScanRefusedRef :: IORef Int
refitScanRefusedRef = unsafePerformIO (newIORef 0)
-- | MAT S3: cumulative SAVE map sharpen candidates dropped by the 'sharpenBatchSent'
-- filter (not cooldown-stamped, so the same rows re-drop each pass: a cost witness).
-- Printed as mapSaveDrop= on the [REFITSCAN] line.
{-# NOINLINE mapSaveDroppedRef #-}
mapSaveDroppedRef :: IORef Int
mapSaveDroppedRef = unsafePerformIO (newIORef 0)

-- | Re-fit textures per pass. Tiny by design — must match the engine's
-- OPENGIRL_REFIT_BATCH drain budget so the bucket stays balanced. Default 4.
{-# NOINLINE refitBatch #-}
refitBatch :: Int
refitBatch = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFIT_BATCH"
  pure $! case mv >>= readMaybe of { Just n | n > 0 -> n; _ -> 4 }

-- | t3 async-refit master switch (2026-07-04). Default ON — the sharpen + selfbake sides
-- of 'runTextureRefitPass' become SELECT + STAMP-COOLDOWN + ENQUEUE only (render thread);
-- the disk-read + GPU decode + queueUpload move onto the dedicated 'refitWorker' pool
-- (kills the cold-load/TP burst hitch t3 caused on the render thread). Demote stayed
-- synchronous in this stage (VRAM pressure-relief lever); since 2026-11-06 it has its own
-- guarded lane, see 'refitDemoteAsyncEnabled'. OPENGIRL_REFIT_ASYNC=0 restores
-- the fully-synchronous legacy foldMs (byte-equivalent decisions) for A/B. NOINLINE CAF.
{-# NOINLINE refitAsyncEnabled #-}
refitAsyncEnabled :: Bool
refitAsyncEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REFIT_ASYNC"
  pure (v /= Just "0")

-- | Dedicated refit-decode worker count. Kept SMALL (default 2, clamp 1-4) so refit yields
-- GPU decode slots to the 8 fetch workers during cold-load (the engine decode pool is 4
-- slots). OPENGIRL_REFIT_WORKERS overrides. NOINLINE CAF (read once at init).
{-# NOINLINE refitWorkerCount #-}
refitWorkerCount :: Int
refitWorkerCount = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFIT_WORKERS"
  pure $! case mv >>= readMaybe of { Just n -> max 1 (min 4 n); _ -> 2 }

-- | Per-uuid re-fit cooldown in frames (thrash damper; analog of LOD_SWAP_COOLDOWN).
{-# NOINLINE refitCooldownFrames #-}
refitCooldownFrames :: Int
refitCooldownFrames = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFIT_COOLDOWN"
  pure $! case mv >>= readMaybe of { Just n | n > 0 -> n; _ -> 30 }

-- | t3 async-refit FAIL cooldown in frames (2026-07-04 settling fix). When a 'refitWorker'
-- CONSUMES a job WITHOUT success — decode/upload rejected by the engine admission latch,
-- disk-cache miss, or a ranged-prefix full-refetch — the uuid is re-stamped into the SHARED
-- refit cooldown map so 'cooledOut' holds for this many frames from its enqueue (MUCH longer
-- than the normal 30). This is the failure feedback the enqueued-count cadence (inv#5) needs:
-- without it, admission-rejected sharpen uuids re-select every refitCooldownFrames (their
-- resident discard never moves) so enq >> done and refitMs never decays to steady state (the
-- sync path self-limited because its cadence keyed on COMPLETED count). Default 240; 0 = OFF
-- (fall back to the plain refitCooldownFrames — no extension). NOINLINE CAF.
{-# NOINLINE refitFailCooldownFrames #-}
refitFailCooldownFrames :: Int
refitFailCooldownFrames = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFIT_FAIL_COOLDOWN"
  pure $! case mv >>= readMaybe of { Just n | n >= 0 -> n; _ -> 240 }

-- | Sticky-floor RELEASE threshold. While vramP >= this, the normal decode path
-- may not re-sharpen a uuid below the discard re-fit shrank it to (clamp
-- max(computed, tracked)); below it, the floor releases and refinement resumes.
-- Default 0.72 — sits below the 0.80 fire threshold so the 0.72-0.80 band is a
-- dead zone (no new shrink, no re-sharpen) → re-fit-down / refine-up don't fight.
{-# NOINLINE refitStickyRelease #-}
refitStickyRelease :: Float
refitStickyRelease = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFIT_STICKY_RELEASE"
  pure $! case mv >>= readMaybe of { Just v | v >= 0.0 -> v; _ -> 0.72 }

-- | SHARPEN pass master switch (the missing up-ratchet, 2026-06-09). Default ON
-- (core residency behaviour; features ship default-on). When VRAM sits below the
-- sticky RELEASE threshold, the re-fit pass also re-decodes resident textures
-- SHARPER toward the same screen-space target the demote side uses — without it
-- a texture demoted while far (or decoded coarse under cold-load pressure) stays
-- blurry forever, even with the camera against it at vramFast ~0.70.
-- OPENGIRL_TEX_SHARPEN=0 opts out (A/B kill-switch). Read once (NOINLINE CAF).
{-# NOINLINE texSharpenEnabled #-}
texSharpenEnabled :: Bool
texSharpenEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_TEX_SHARPEN"
  pure (v /= Just "0")

-- | Cumulative count of textures sharpened (for the [Sharpen] telemetry line).
{-# NOINLINE sharpenCountRef #-}
sharpenCountRef :: IORef Int
sharpenCountRef = unsafePerformIO (newIORef 0)

-- | Call-site eligibility for the SHARPEN side of the re-fit pass: while the FAST
-- VRAM sensor sits below the SET-POINT (0.82). Below the set-point we have budget
-- headroom BY DEFINITION — sharpening toward the screen-space need is the other
-- half of the set-point loop. (v1 used the sticky release 0.72 and measured DEAD
-- at a loaded TestVenue: the fast sensor settles at 0.74-0.77 there, so sharpen fired
-- only during the first ~70 cold-load frames and never again — cycle-4 live data
-- 2026-06-09.) Demote/sharpen fighting is structurally excluded: at fast >= 0.82
-- the demote pressure-floor is >= 1 but screen-FILLING textures (the ones sharpen
-- takes to discard 0) are floor-exempt below severe pressure, non-filling textures
-- only sharpen to their screen target (which the floor never demotes below), both
-- sides share the per-uuid cooldown, and a uuid cannot satisfy target<cur and
-- target>cur simultaneously against the same refitTargetOn. Requires the
-- residency arc (the screen-space target) — without it there is no per-texture
-- "correct" level to sharpen toward.
--
-- [SENSOR-TRUTH] F2 (lane-BUG 2026-10-19): with the engine's device fraction published,
-- sharpen gates on DEVICE use under min(sharpenHardCeil, the governor's release line).
-- The texture-only fast sensor said nothing about the device: in RGBA units it read
-- 109-138 % on BoxName with the device under target (gate shut all session), and in true
-- units it reads 7-8 % on BoxName TestVenue while the governor sheds (gate open into the shed).
-- Holding sharpen under the release line keeps a raise out of the band where the governor
-- arms, so the two cannot trade the same bytes ([TEX-FLAP] counts it).
sharpenPassEligible :: IO Bool
sharpenPassEligible
  | not (texSharpenEnabled && vramResidencyEnabled) = pure False
  | otherwise = sharpenGateOpen <$> getTextureVramFast <*> readIORef vramDeviceRef

-- | SHARPEN hard ceiling (2026-06-10, v3 of the gate): a loaded TestVenue EQUILIBRATES
-- at fast 0.85-0.89 — above the 0.82 set-point — so the v2 set-point gate starved
-- sharpen exactly where yeuph sees the coarse ground/doorway (floor-violating
-- textures parked coarse forever; live data 2026-06-10: [Sharpen] last fired f=105,
-- fast pinned 88%, atFloor=2749). Fighting is excluded at ANY pressure because both
-- sides share refitTargetOn (demote takes target>cur, sharpen takes target<cur —
-- disjoint by construction; the pressureFloor inside the target rises with fast, so
-- above the set-point sharpen only restores textures to the PRESSURE-ADJUSTED floor,
-- not to full res). The ceiling parks sharpen just below the engine's 0.88 fast
-- admission ceiling (R1) — adding bytes the engine would drop is pure waste.
-- OPENGIRL_TEX_SHARPEN_CEIL overrides.
{-# NOINLINE sharpenHardCeil #-}
sharpenHardCeil :: Float
sharpenHardCeil = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_TEX_SHARPEN_CEIL"
  pure $! case mv >>= readMaybe of { Just v | v > 0.0 -> v; _ -> 0.88 }

-- | RE-FIT severe-pressure escalation threshold. When live vramP >= this, re-fit
-- escalates each candidate's target discard by +1 beyond the computeDiscardLevel
-- ladder (pushes near textures from 1/4 → 1/8 to free more device VRAM at a dense
-- crowd). Default 1.1 = DISABLED (escalation is opt-in). LIVE-LEARNED (2026-06-06):
-- escalation at BATCH 16 caused visible "white objects" — the BC7 async-encode
-- window (1-2 frames of uninitialized BC7 = white) × many re-fits/frame. Gentle
-- batch-4 re-fit (no escalation) ran CLEAN. Re-enable for testing via
-- OPENGIRL_REFIT_SEVERE_VRAMP=0.88, but ONLY with a small batch — needs batch-4
-- validation before becoming a default.
{-# NOINLINE refitSevereVramP #-}
refitSevereVramP :: Float
refitSevereVramP = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_REFIT_SEVERE_VRAMP"
  pure $! case mv >>= readMaybe of { Just v | v >= 0.0 -> v; _ -> 1.1 }

-- | R2b (101%-breach fix, 2026-06-09): bound the decode-path sticky clamp by the
-- texture's CURRENT screen-space floor so approach re-sharpening works under
-- persistent pressure (breach forensics: a <1m avatar could never re-sharpen
-- because vramP never fell below the sticky release all session). Default ON
-- (core residency behaviour); OPENGIRL_TEX_STICKY_SCREEN_BOUND=0 opts out (A/B).
{-# NOINLINE stickyScreenBoundEnabled #-}
stickyScreenBoundEnabled :: Bool
stickyScreenBoundEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_TEX_STICKY_SCREEN_BOUND"
  pure (v /= Just "0")

-- | VRAM residency arc (Step 2) master switch. Default ON (core VRAM-fit feature;
-- features ship default-on). When ON, the re-fit pass drives a SET-POINT loop with
-- a pressure FLOOR across the resident set, so the near/mid full-res textures the
-- distance ladder leaves sharp become demote candidates under saturation (the
-- measured TestVenue gap: a near texture's distance target is 0, so it never demotes
-- even while VRAM is pinned at the 90% upload-skip latch). Demotes far-first toward
-- the set-point. OPENGIRL_VRAM_RESIDENCY=0 reverts to the gentle distance-ladder
-- re-fit (today's behaviour) for a clean A/B.
{-# NOINLINE vramResidencyEnabled #-}
vramResidencyEnabled :: Bool
vramResidencyEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_VRAM_RESIDENCY"
  pure (v /= Just "0")

-- | VRAM set-point: the device-VRAM utilization the residency loop demotes toward.
-- Default 0.82 — below the engine's 0.90 upload-skip latch so uploads never lock
-- out. The pressure floor steps up as vramP rises above this. OPENGIRL_VRAM_SETPOINT
-- overrides. (Step 2a closes the loop on the lagged vramP; Step 2b switches the
-- proportional term to the fast m_liveTextureSizeBytes sensor + a tick-rate bound.)
{-# NOINLINE vramSetPoint #-}
vramSetPoint :: Float
vramSetPoint = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_VRAM_SETPOINT"
  pure $! case mv >>= readMaybe of { Just v | v > 0.0 -> v; _ -> 0.82 }

-- | VRAM residency (Step 2b): resolution buffer. Hold each resident texture this
-- many discard steps SHARPER than the bare screen-space floor, as anti-thrash margin
-- on small approaches (yeuph's ideal-arch refinement: ~150px held for a ~100px
-- need). Default 1. OPENGIRL_VRAM_BUFFER_STEPS overrides; 0 = exact screen match.
{-# NOINLINE vramBufferSteps #-}
vramBufferSteps :: Int
vramBufferSteps = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_VRAM_BUFFER_STEPS"
  pure $! case mv >>= readMaybe of { Just n | n >= 0 -> n; _ -> 1 }

-- | [AVDEMAND] F2 B0(a) (Muddy's fix, lane-GUI 2026-12-20): the engine's avatar-demand latch (texture_manager.cpp,
-- published through avatar_wait.cpp). While it is up 'runTextureRefitPass' targets the bare screen floor (buffer
-- steps 0): the mips finer than the screen needs give way first, invisibly. One relaxed atomic load, any thread.
-- The engine opt-out OPENGIRL_TEX_AVDEMAND=0 keeps it 0, which is today's refit exactly.
foreign import ccall unsafe "engine_avdemand_active"
  c_engine_avdemand_active :: IO Word8

-- | [AVDEMAND-REFIT] witness: one line on each edge of the latch as the refit sees it, with the passes run at
-- buffer 0 in the episode that just ended. hs-render only (the refit pass).
{-# NOINLINE avDemandRefitRef #-}
avDemandRefitRef :: IORef (Bool, Int)   -- ^ (active at the last pass, passes at buffer 0 this episode)
avDemandRefitRef = unsafePerformIO (newIORef (False, 0))

noteAvDemandRefit :: Int -> Bool -> IO ()
noteAvDemandRefit frameCount active = do
  (was, n) <- readIORef avDemandRefitRef
  let n' = if active then n + 1 else n
  when (active /= was) $ do
    putStrLn $ "[AVDEMAND-REFIT] f=" ++ show frameCount ++ " active=" ++ show (fromEnum active)
      ++ " bufSteps=" ++ show (if active then 0 else vramBufferSteps)
      ++ " passesAtZero=" ++ show n
    hFlush stdout
  writeIORef avDemandRefitRef $! (active, if active then n' else 0)
{-# INLINE noteAvDemandRefit #-}

-- | Cumulative count of textures re-fit (for the [QualBias] telemetry line).
{-# NOINLINE refitCountRef #-}
refitCountRef :: IORef Int
refitCountRef = unsafePerformIO (newIORef 0)

bumpRefitCount :: Int -> IO ()
bumpRefitCount n = atomicModifyIORef' refitCountRef (\x -> (x + n, ()))

-- | Snapshot the cumulative re-fit count.
getRefitCount :: IO Int
getRefitCount = readIORef refitCountRef

-- t3 async-refit (2026-07-04) verification counters (invariant #9). All cumulative /
-- atomic: the render thread bumps 'refitEnqRef' at enqueue; the 'refitWorker' pool bumps
-- done / staleSkip / genDrop / pendHigh. Read by MeshEviction's [RefitDbg]/[EVICTPROF2] so
-- an async A/B NAMES its own behaviour — a "fix" that never fires (enq==done, 0 skips/drops)
-- is a meaningless null. pendHigh is the pending-upload high-water the workers observed
-- (must stay under the 128 throttle — the OOM guard).
{-# NOINLINE refitEnqRef #-}
refitEnqRef :: IORef Int
refitEnqRef = unsafePerformIO (newIORef 0)
{-# NOINLINE refitDoneRef #-}
refitDoneRef :: IORef Int
refitDoneRef = unsafePerformIO (newIORef 0)
{-# NOINLINE refitStaleSkipRef #-}
refitStaleSkipRef :: IORef Int
refitStaleSkipRef = unsafePerformIO (newIORef 0)
{-# NOINLINE refitGenDropRef #-}
refitGenDropRef :: IORef Int
refitGenDropRef = unsafePerformIO (newIORef 0)
{-# NOINLINE refitPendHighRef #-}
refitPendHighRef :: IORef Int
refitPendHighRef = unsafePerformIO (newIORef 0)
-- t3 async-refit settling fix (2026-07-04): cumulative CONSUMED-BUT-FAILED jobs (admission
-- latch reject, disk miss, or ranged-prefix refetch) — the previously-invisible class that
-- broke steady-state settling. Bumped by the worker on every fail exit; printed as refitRej=.
{-# NOINLINE refitRejRef #-}
refitRejRef :: IORef Int
refitRejRef = unsafePerformIO (newIORef 0)
-- t3 async-refit settling fix (2026-07-04): DUPLICATE-SUPPRESSION set. A uuid is inserted at
-- enqueue (render thread, 'enqueueRefitJobs') and removed by the worker on EVERY job exit
-- (finally-guarded, exception-safe). The sharpen + selfbake candidate scans skip any uuid
-- still in this set (gated on 'refitAsyncEnabled'), so a uuid already queued/in-flight is not
-- re-enqueued every cooldown window (the enq >> done pathology). Cleared on TP by
-- 'clearTextureCache' (which drops the queue, so queued uuids would otherwise leak forever).
{-# NOINLINE refitInFlightRef #-}
refitInFlightRef :: IORef (Set.Set LLUUID)
refitInFlightRef = unsafePerformIO (newIORef Set.empty)

-- | [REFIT-DEMOTE] (lane-HP 2026-11-06, Envy alpha MUST; plan memory/lanes/lane-HP_REFIT_DEMOTE_ASYNC_PLAN_2026-11-06.md).
-- Default ON: the DEMOTE side of 'runTextureRefitPass' becomes SELECT + STAMP + ENQUEUE like sharpen, so its J2C
-- read + decode leave hs-render. Guards (Viewer.RefitDemoteQueue): G1 its own lane, popped first and past the
-- pending-upload pause; G2 at most 'refitBatch' demotes queued + started (the downgrade bucket's drain budget);
-- G3 no sharpen / self-bake enqueued while any demote is in flight; G4 a demote still QUEUED after 500 ms is taken
-- back and run on hs-render (today's path). Needs the worker pool, so OPENGIRL_REFIT_ASYNC=0 also turns it off.
-- OPENGIRL_REFIT_DEMOTE_ASYNC=0 = today's synchronous demote, byte-for-byte (no hold, no new reads). NOINLINE CAF.
{-# NOINLINE refitDemoteAsyncEnabled #-}
refitDemoteAsyncEnabled :: Bool
refitDemoteAsyncEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_REFIT_DEMOTE_ASYNC"
  pure (refitAsyncEnabled && v /= Just "0")

type RefitJob = (LLUUID, Int, Float, Word8, Int)

-- | The demote lane (the one instance). Cleared of QUEUED jobs on TP by 'clearTextureCache'.
{-# NOINLINE refitDemoteQ #-}
refitDemoteQ :: RDQ.DemoteQ LLUUID RefitJob
refitDemoteQ = unsafePerformIO RDQ.newDemoteQIO

-- | G4 wall-time threshold (Envy ruling (b), 2026-11-06: 500 ms, not frames).
refitDemoteG4Ns :: Word64
refitDemoteG4Ns = 500 * 1000000

-- | True while any demote is queued or started (the eviction cadence stays at its minimum meanwhile, so the next
-- pass refills the lane and G4 is checked on time). False when the flag is off.
refitDemoteBusy :: IO Bool
refitDemoteBusy
  | not refitDemoteAsyncEnabled = pure False
  | otherwise = (> 0) <$> atomically (RDQ.demoteInFlight refitDemoteQ)

-- | One growth side's hold record: held candidates, held passes, the open episode (frame, ns), max frames / ms.
data HoldSide = HoldSide !Int !Int !(Maybe (Int, Word64)) !Int !Int

-- | [REFIT-DEMOTE] counters, printed on the [REFITSCAN] line. Written by hs-render and the workers (atomic).
data DemoteStats = DemoteStats
  { dsEnq      :: !Int        -- demotes enqueued
  , dsInFlMax  :: !Int        -- max queued + started seen by a pass
  , dsLatMs    :: !RDQ.Hist   -- enqueue -> upload queued, ms (worker or G4)
  , dsLatFr    :: !RDQ.Hist   -- the same in render frames
  , dsG4Runs   :: !Int        -- passes where G4 fired
  , dsG4Queued :: !Int        -- queued demotes G4 took back and ran on hs-render
  , dsG4Start  :: !Int        -- G4 entries whose uuid was STARTED on a worker (dropped, not redone; must stay 0)
  , dsShp      :: !HoldSide   -- sharpen held by G3
  , dsSb       :: !HoldSide   -- self-bake held by G3 (ruling (a): no exemption, reported apart)
  }

{-# NOINLINE refitDemoteStatsRef #-}
refitDemoteStatsRef :: IORef DemoteStats
refitDemoteStatsRef = unsafePerformIO $ newIORef $
  DemoteStats 0 0 mempty mempty 0 0 0 h0 h0
  where h0 = HoldSide 0 0 Nothing 0 0

-- | A demote's upload was queued: record enqueue -> now.
noteDemoteLatency :: TextureCache -> RDQ.DemoteEntry LLUUID RefitJob -> IO ()
noteDemoteLatency tc e = do
  now <- getMonotonicTimeNSec
  fr  <- readIORef (tcRenderFrameRef tc)
  let ms = fromIntegral ((now - min now (RDQ.deEnqNs e)) `div` 1000000) :: Int
      fs = max 0 (fr - RDQ.deEnqFr e)
  atomicModifyIORef' refitDemoteStatsRef
    (\s -> (s { dsLatMs = RDQ.histAdd ms (dsLatMs s), dsLatFr = RDQ.histAdd fs (dsLatFr s) }, ()))

-- | Per pass (flag on): the in-flight high-water and both G3 hold records.
noteGrowthHold :: Int -> Int -> Bool -> Int -> Int -> IO ()
noteGrowthHold fr inFl held nShp nSb = do
  now <- getMonotonicTimeNSec
  let side n (HoldSide c p ep mF mMs) =
        let ep' | held && n > 0 = Just (maybe (fr, now) id ep)
                | held          = ep
                | otherwise     = Nothing
            (mF', mMs') = case ep of
              Just (f0, t0) -> (max mF (fr - f0), max mMs (fromIntegral ((now - min now t0) `div` 1000000)))
              Nothing       -> (mF, mMs)
        in HoldSide (if held then c + n else c) (if held && n > 0 then p + 1 else p) ep' mF' mMs'
  atomicModifyIORef' refitDemoteStatsRef
    (\s -> (s { dsInFlMax = max (dsInFlMax s) inFl, dsShp = side nShp (dsShp s), dsSb = side nSb (dsSb s) }, ()))

-- | The [REFITSCAN] suffix.
refitDemoteStatsText :: IO String
refitDemoteStatsText = do
  s <- readIORef refitDemoteStatsRef
  let tri h = show (RDQ.histPct 0.5 h) ++ "/" ++ show (RDQ.histPct 0.99 h) ++ "/" ++ show (RDQ.histMax h)
      hold (HoldSide c p _ mF mMs) = show c ++ "/" ++ show p ++ " maxFr=" ++ show mF ++ " maxMs=" ++ show mMs
  pure $ " | demote async=" ++ (if refitDemoteAsyncEnabled then "1" else "0")
      ++ " enq=" ++ show (dsEnq s) ++ " inFlMax=" ++ show (dsInFlMax s)
      ++ " latMs=" ++ tri (dsLatMs s) ++ " latFr=" ++ tri (dsLatFr s) ++ " nLat=" ++ show (sum (dsLatMs s))
      ++ " g4 runs=" ++ show (dsG4Runs s) ++ " queued=" ++ show (dsG4Queued s) ++ " started=" ++ show (dsG4Start s)
      ++ " shpHeld=" ++ hold (dsShp s) ++ " sbHeld=" ++ hold (dsSb s)

bumpRefitEnq :: Int -> IO ()
bumpRefitEnq n = when (n > 0) $ atomicModifyIORef' refitEnqRef (\x -> (x + n, ()))

-- | A worker consumed a refit job without success (t3 settling fix, 2026-07-04). Bump the
-- reject counter AND (fail-cooldown feature) extend the SHARED refit cooldown for this uuid
-- so it isn't re-selected for 'refitFailCooldownFrames' frames. The map stores uuid->stamp
-- frame with cooledOut = (frameCount - stamp >= refitCooldownFrames); the enqueue-time
-- 'stampCooldown' wrote the ENQUEUE frame, so shifting that stamp FORWARD by
-- (failCooldown - normalCooldown) lands eligibility at enqueueFrame + failCooldown. 'max 0'
-- guards a misconfigured fail-cooldown < normal (never SHORTENS). 0 disables the extension
-- (the plain refitCooldownFrames remains). Missing entry (shouldn't occur — enqueue always
-- stamps) → nothing to extend.
noteRefitFail :: TextureCache -> LLUUID -> IO ()
noteRefitFail tc uuid = do
  atomicModifyIORef' refitRejRef (\x -> (x + 1, ()))
  when (refitFailCooldownFrames > 0) $
    atomicModifyIORef' (tcRefitCooldownRef tc) $ \m ->
      case Map.lookup uuid m of
        Just stamp -> (Map.insert uuid (stamp + max 0 (refitFailCooldownFrames - refitCooldownFrames)) m, ())
        Nothing    -> (m, ())

-- | [SELFTEX-ANYCARD] (lane-LOOK 2026-12-23) The own avatar's sharper load on cards that aren't NVIDIA; the rule and
-- its reasons are at 'RDQ.selfSide'. Default ON; OPENGIRL_SELFTEX_ANYCARD=0 = the old behaviour (NVIDIA only).
{-# NOINLINE selfTexAnyCardEnabled #-}
selfTexAnyCardEnabled :: Bool
selfTexAnyCardEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_SELFTEX_ANYCARD"

-- | The own-avatar textures a re-fit worker may sharpen on a card that isn't NVIDIA. Written only by the re-fit pass on
-- the render thread, already evaluated (a Data.Set is complete once '$!' has run), so the workers never force
-- anything. Stays empty on NVIDIA and with the switch off.
{-# NOINLINE selfAnyCardSetRef #-}
selfAnyCardSetRef :: IORef (Set.Set LLUUID)
selfAnyCardSetRef = unsafePerformIO (newIORef Set.empty)

-- | Failures in a row per own texture, and the totals (asked, finished, not now, failed). Such a card only. Jobs dropped
-- at a teleport or because the texture got sharper on its own are in none of the last three.
{-# NOINLINE selfAnyCardFailRef #-}
selfAnyCardFailRef :: IORef (Map.Map LLUUID Int)
selfAnyCardFailRef = unsafePerformIO (newIORef Map.empty)

{-# NOINLINE selfAnyCardCountRef #-}
selfAnyCardCountRef :: IORef (Int, Int, Int, Int)
selfAnyCardCountRef = unsafePerformIO (newIORef (0, 0, 0, 0))

-- | A sharpen job for a texture of the own avatar on a card that isn't NVIDIA?
isSelfAnyCardJob :: LLUUID -> Word8 -> IO Bool
isSelfAnyCardJob uuid allowDowngrade
  | allowDowngrade /= 0 = pure False
  | otherwise           = Set.member uuid <$> readIORef selfAnyCardSetRef

-- | Outcome of such a job (call AFTER 'noteRefitFail' when it isn't sharp). The count of failures in a row and the wait
-- follow 'RDQ.selfFails' and 'RDQ.selfWait': sharp = the count is dropped, "not now" = it stays and the wait is a short
-- fixed one, failed = it goes up and the wait doubles. No-op for every other job.
noteSelfAnyCard :: TextureCache -> LLUUID -> Word8 -> RDQ.SelfAnswer -> IO ()
noteSelfAnyCard tc uuid allowDowngrade ans = do
  own <- isSelfAnyCardJob uuid allowDowngrade
  when own $ do
    atomicModifyIORef' selfAnyCardCountRef $ \(!a, !d, !l, !f) -> case ans of
      RDQ.SelfSharp  -> let !d' = d + 1 in ((a, d', l, f), ())
      RDQ.SelfNotNow -> let !l' = l + 1 in ((a, d, l', f), ())
      RDQ.SelfFailed -> let !f' = f + 1 in ((a, d, l, f'), ())
    n <- atomicModifyIORef' selfAnyCardFailRef $ \m ->
           let !k = RDQ.selfFails ans (Map.findWithDefault 0 uuid m)
           in (if k == 0 then Map.delete uuid m else Map.insert uuid k m, k)
    let !extra = RDQ.selfWait refitFailCooldownFrames ans n - refitFailCooldownFrames
    when (ans /= RDQ.SelfSharp && extra > 0) $
      atomicModifyIORef' (tcRefitCooldownRef tc) (\m -> (Map.adjust (+ extra) uuid m, ()))

-- | Snapshot the async-refit verification counters:
-- (enqueued, completed, rejected, staleSkips, genDrops, pendingUploadHighWater).
getRefitAsyncCounters :: IO (Int, Int, Int, Int, Int, Int)
getRefitAsyncCounters = do
  e  <- readIORef refitEnqRef
  d  <- readIORef refitDoneRef
  rj <- readIORef refitRejRef
  ss <- readIORef refitStaleSkipRef
  gd <- readIORef refitGenDropRef
  ph <- readIORef refitPendHighRef
  pure (e, d, rj, ss, gd, ph)

-- | Record the discard level a texture is now resident at (called on upload
-- success by both decode paths). Gated on 'texRefitEnabled' so the OFF path is
-- byte-identical (never touches the map). atomicModifyIORef' — worker threads.
recordDecodedDiscard :: TextureCache -> LLUUID -> Int -> IO ()
recordDecodedDiscard tc uuid lvl =
  when texRefitEnabled $
    atomicModifyIORef' (tcDecodedDiscardRef tc) (\m -> (Map.insert uuid lvl m, ()))

-- | Discard (resolution-reduction) level for a texture decode. Combines the
-- distance band (far textures need less resolution) with a VRAM-pressure boost
-- (task #9): under pressure every texture decodes a notch smaller so the set
-- fits under the engine's upload ceiling. vramP is forced to 0.0 when the adapt
-- flag is off, recovering the distance-only behaviour exactly.
{-# INLINE computeDiscardLevel #-}
computeDiscardLevel :: Float -> Float -> Int
computeDiscardLevel distSq vramP = min maxDiscard (distLvl + vramBoost)
  where
    distLvl
      | distSq < 576  = 0   -- < 24 m  (and unknown = 0.0)  -> full res
      | distSq < 2304 = 1   -- 24-48 m -> 1/2
      | distSq < 9216 = 2   -- 48-96 m -> 1/4
      | otherwise     = 3   -- >= 96 m -> 1/8
    -- VRAM-pressure additive boost. Thresholds sit just BELOW the engine's
    -- evict@80%/skip@90% marks so the working set shrinks before it overflows
    -- rather than after. The boost lifts the floor for near textures too (the
    -- biggest VRAM consumers) while distance still dominates for far ones.
    vramBoost
      | vramP < 0.78 = 0
      | vramP < 0.86 = 1
      | vramP < 0.92 = 2
      | otherwise    = 3
    -- Cap: near textures (distLvl 0) bottom out at 1/8 (boost-only 3); far ones
    -- may reach 1/16 under combined distance + severe pressure.
    maxDiscard = 4

-- | VRAM residency (Step 2b): per-texture screen-space discard floor. Returns the
-- COARSEST discard level at which the decoded texture still has ≥ ~1 texel per
-- on-screen pixel (never sharper than the screen can actually show). Replaces
-- 'computeDiscardLevel's crude 24/48/96 m distance bands for the resident set, so a
-- huge near wall and a tiny near trinket — same distance, very different screen
-- footprint — get different targets.
--   projectedPx = objRadius · Hpx / (2·tan(vfov/2)) / dist      (vfov = 60° vertical)
--   floor       = clamp(floor(log2(nativeDim / projectedPx)), 0, 4)
-- nativeDim = the texture's native max dimension; objRadius = owning object's world
-- radius; dist = sqrt distSq. Degenerate/unknown inputs → 0 (full res, conservative);
-- a sub-pixel object → maxDiscard (coarsest).
{-# INLINE screenFloorDiscard #-}
screenFloorDiscard :: Int -> Float -> Float -> Float -> Int
screenFloorDiscard nativeDim objRadius hpx distSq
  | nativeDim <= 0 || objRadius <= 0 || hpx <= 0 || distSq <= 0 = 0
  | projectedPx <= 0 = 4
  | otherwise = max 0 (min 4 (floor (logBase 2 (fromIntegral nativeDim / projectedPx))))
  where
    projectedPx = objRadius * (hpx / (2 * tan (defaultVfov / 2))) / sqrt distSq

-- | Decode J2K data and queue RGBA pixels for GPU upload.
-- ---------------------------------------------------------------------------
-- INC-2c: TWO decode entry points, because there are TWO claim semantics
-- ---------------------------------------------------------------------------
-- THE CONTRACT THIS FILE MUST HOLD (write it here, not at the release site):
--
--     engine claim held  ⟺  tcInflightSince stamped  ⟺  counted in tcDownloads
--
-- All three are taken together (runOne :634-652, requestBakedTextures :1209-1217),
-- released together (fetchAndDecodeTex's finally, startDownloadUrl's finally), and
-- reaped together (reapStuckTextures). Keeping them together is what makes the 60 s
-- reaper a FREE backstop for a decode that never reports; releasing the download
-- count early "because the download is finished" would forfeit that and need a
-- second bespoke timeout.
--
-- 'renderer_j2c_submit' RETURNS BEFORE THE DECODE HAPPENS. So handing a codestream
-- to the pool does not end the work — it moves the END of the work to the
-- completion drain, and with it the release of all three. A submit whose caller's
-- `finally` still released would drop the uuid out of BOTH halves of engineInFlight
-- (no longer in the claim set, not yet in pending-uploads), the render filter would
-- re-publish it, a second worker would claim and re-submit it, and the pool would
-- decode the same codestream twice: the re-decode storm the C1 filter exists to
-- prevent, arriving exactly under cold-load crowding.
--
-- WHY TWO ENTRY POINTS RATHER THAN A FLAG. 'decodeAndUploadJ2KCore' has four
-- callers and they do NOT share claim semantics: fetchAndDecodeTex (:708) and
-- startDownloadUrl (:1258) hold a claim; the QSem decode fork (:849) and the TEXPIN
-- re-decode (:1421) do not. For the unclaimed two an async completion's claim
-- release would be a harmless no-op, but its tcDownloads DECREMENT would not — it
-- would decrement a count that was never incremented, clamp at 0, and silently
-- under-report in-flight work forever. So async permission is carried by the
-- PRESENCE of the arbiter ref: the unclaimed callers call 'decodeAndUploadJ2K',
-- which passes Nothing and cannot reach the pool. No shared runtime state decides
-- it, and a future caller has to choose an entry point to compile at all.
{-# INLINE decodeAndUploadJ2K #-}
decodeAndUploadJ2K :: TextureCache -> LLUUID -> BS.ByteString -> IO ()
decodeAndUploadJ2K tc uuid j2cData = decodeAndUploadJ2KCore tc uuid j2cData Nothing

-- | The CLAIMED entry point: the caller holds claim+stamp+count and passes a
-- worker-LOCAL arbiter ref. If this sets the ref True, the pool has accepted the
-- codestream and the caller's `finally` must release NOTHING — all three now belong
-- to 'drainJ2cCompletions'. If it stays False the caller releases exactly as before.
{-# INLINE decodeAndUploadJ2KClaimed #-}
decodeAndUploadJ2KClaimed :: TextureCache -> LLUUID -> BS.ByteString -> IORef Bool -> IO ()
decodeAndUploadJ2KClaimed tc uuid j2cData asyncOwned =
  decodeAndUploadJ2KCore tc uuid j2cData (Just asyncOwned)

{-# INLINE decodeAndUploadJ2KCore #-}
decodeAndUploadJ2KCore :: TextureCache -> LLUUID -> BS.ByteString -> Maybe (IORef Bool) -> IO ()
decodeAndUploadJ2KCore tc uuid j2cData mAsyncOwned
  | BS.length j2cData < 16 = do
      markFailed tc uuid "Response too small"
      n <- atomicModifyIORef' (tcFailed tc) (\x -> (x+1, x+1))
      when (n <= 5) $ do
        putStrLn $ "[TEX FAIL #" ++ show n ++ "] " ++ uuidToString uuid
                 ++ " too small (" ++ show (BS.length j2cData) ++ " bytes)"
        hFlush stdout
  | otherwise = do
      distMap0 <- readIORef (tcDistMapRef tc)
      -- Task #9: VRAM pressure (0 when the adapt flag is off) boosts the discard
      -- so the decoded set shrinks to fit under the engine upload ceiling.
      vramP0 <- getTextureVramPressure
      -- RE-FIT sticky floor (Increment 3): while pressure persists, the normal
      -- decode path must NOT re-sharpen a uuid below the discard re-fit shrank it
      -- to — else re-fit (shrink) and refinement (re-grow) oscillate. Released when
      -- vramP < refitStickyRelease. Gated on texRefitEnabled → OFF path untouched.
      prevDiscard <- if texRefitEnabled
                       then Map.lookup uuid <$> readIORef (tcDecodedDiscardRef tc)
                       else pure Nothing
      let rawDistSqF = Map.findWithDefault 0.0 uuid distMap0 :: Float
      -- FOLIAGE-REPEAT BOOST (2026-07-05): a face tiling its texture N× needs ~N×
      -- the linear resolution its projected size implies (LL virtual-texture-size
      -- parity — LL multiplies face area by the TE scale). The engine records each
      -- texture's max |TE repeat| at emit; dividing distSq by boost² sharpens BOTH
      -- discard calculators below (screenFloorDiscard + computeDiscardLevel) with
      -- no signature change. Unknown texture -> boost 1 (exact current behavior).
      -- The 256×-tiled leaf-strip cones decoded at ~1 texel/repeat without this
      -- (the striped/vanishing-canopy class). Demote/refit-side boost = follow-up
      -- (needs a bulk repeat snapshot; per-uuid FFI in the render-thread fold is
      -- the anti-pattern the bulk-resolution comment below warns about).
      repRaw <- BS.useAsCString (uuidBytes uuid) (\p -> rendererTextureMaxRepeat (castPtr p))
      let repBoost = max 1.0 (min 32.0 repRaw)
          distSqF  = rawDistSqF / (repBoost * repBoost)
      -- R2b (101%-breach fix, 2026-06-09): the sticky clamp may not hold a texture
      -- COARSER than its CURRENT screen-space floor (the same texel:px metric +
      -- buffer margin the re-fit target uses). Without this bound, a texture
      -- demoted while far can NEVER re-sharpen on approach: at a crowded sim vramP
      -- never drops below the sticky release (measured 2026-06-09: vramP >= 0.76
      -- for an entire session), so the clamp is a one-way ratchet. Unknown
      -- dims/radius/distance keep the full clamp (conservative — no oscillation
      -- risk for textures we can't place on screen).
      -- OPENGIRL_TEX_STICKY_SCREEN_BOUND=0 restores the unbounded clamp.
      stickyHold <- case prevDiscard of
        Just pd | stickyScreenBoundEnabled -> do
          -- C1: native max-dim from the engine resolution (NOT the retired tcDimensions).
          -- prevDiscard=Just means this uuid is already resident, so the engine has its
          -- resolution; a 0 (race-evicted) falls into the conservative full-clamp branch.
          -- C1 review-fix (MAJOR 1): the SINGLE-uuid variant — this is the worker-thread
          -- decode path (one lookup per decode), NOT a render-thread resident-set fold.
          engMax  <- engNativeMaxOne uuid
          sizeMap <- readIORef (tcSizeMapRef tc)
          hpx     <- readIORef (tcViewportHRef tc)
          let nativeDim = if engMax > 0 then engMax * (2 ^ pd) else 0
              objRadius = Map.findWithDefault 0 uuid sizeMap
              sFloor    = screenFloorDiscard nativeDim objRadius hpx distSqF
              sTarget   = max 0 (min 4 (sFloor - vramBufferSteps))
          pure $! if nativeDim <= 0 || objRadius <= 0 || distSqF <= 0
                    then Just pd
                    else Just (min pd sTarget)
        other -> pure other
      -- Ranged fetch (Phase A): if the cached bytes are a PARTIAL prefix, cap
      -- the requested discard at the byte-implied level — never ask the decoder
      -- for more resolution than the prefix can deliver (rate-1/8 model,
      -- 'calcDiscardForBytes' against the native dims parsed from the J2C
      -- header). An unparseable header caps at the coarsest level; if even that
      -- fails to decode, 'cpuDecodeAndUploadJ2K' degrades this texture to a
      -- scheduled FULL refetch ('prefixFailFallback') instead of mark-failing.
      isPartial <- Map.member uuid <$> readIORef (tcPartialRef tc)
      let byteCap
            | not isPartial = 0
            | otherwise = case parseJ2CDims j2cData of
                Just (w, h) -> calcDiscardForBytes w h (BS.length j2cData)
                Nothing     -> 4
      -- SELF-BAKED exemption (2026-06-17, head-TP-regression fix): the self avatar's
      -- baked textures (head/beard etc.) ALWAYS decode to full MIP (discard 0) —
      -- skip the VRAM-pressure boost (computeDiscardLevel), the re-fit sticky hold,
      -- and the distance ladder. They are a tiny fixed always-near set, so always-0
      -- costs negligible VRAM and the user's own face never goes coarse after a TP
      -- into a dense region (where the pressure boost + the sharpen hard-ceiling
      -- would otherwise park them coarse forever). Only byteCap still applies, so a
      -- (never-happens-for-bakes) partial prefix can't request bytes it lacks.
      selfBaked <- isSelfBakedTexture uuid
      -- HUD LOCAL-CACHE pin: HUD-referenced textures force full MIP + skip the VRAM
      -- boost, exactly like the self-baked path (HudCache arc, 2026-07-10).
      hudPinned <- isHudPinnedTexture uuid
      -- TAM INC-2b — THE ADMISSION FLOOR. Computed here, CLAMPED IN THE ENGINE
      -- (engine/tam_admit.h explains why the policy lives on that side).
      --
      -- The native dimension comes from the codestream's own SIZ header, not
      -- from the engine's resolution table, and that is what makes this an
      -- ADMISSION policy rather than a residency one: a texture being admitted
      -- for the first time is by definition not resident, so 'engNativeMaxOne'
      -- returns 0 for it and every engine-sourced floor would degenerate to the
      -- conservative 0 — i.e. the clamp would silently never fire, on exactly
      -- the population it exists for. 'parseJ2CDims' reads bytes already in
      -- hand (the same parse 'byteCap' does for a partial prefix) and is exact.
      --
      -- Every other input is deliberately the one the [TAM-CENSUS] fold and
      -- 'runTextureRefitPass' use, so the floor shipped here is the floor those
      -- two will later score this texture against: owner radius from
      -- 'tcSizeMapRef', viewport height from 'tcViewportHRef', and the
      -- FOLIAGE-REPEAT-BOOSTED 'distSqF' rather than the raw distance. Using
      -- the raw distance here would under-sharpen tiled foliage by up to 5
      -- levels and put the clamp permanently at odds with the refit target.
      --
      -- NEGATIVE = "no honest floor, never clamp", for two distinct reasons:
      --   * self-baked / HUD-pinned — shipped policy forces these to full MIP
      --     (the head-TP regression fix and the HUD carve-out). INC-2b must not
      --     touch them, and the exemption is a Haskell-side fact, so it is
      --     expressed by withholding the floor rather than by teaching the
      --     engine two more sets.
      --   * missing native dim / radius / viewport / distance — the degenerate
      --     inputs on which 'screenFloorDiscard' returns 0. That 0 means
      --     "unknown", not "the floor is 0", and admitting on it would coarsen
      --     nothing while reporting full coverage. Same distinction the census
      --     draws with 'measurable'.
      admitSizeMap <- readIORef (tcSizeMapRef tc)
      admitHpx     <- readIORef (tcViewportHRef tc)
      let admitNativeDim = case parseJ2CDims j2cData of
                             Just (w, h) -> max w h
                             Nothing     -> 0
          admitRadius    = Map.findWithDefault 0 uuid admitSizeMap
          admitFloorLvl
            | selfBaked || hudPinned = -1
            | admitNativeDim <= 0    = -1
            | admitRadius    <= 0    = -1
            | admitHpx       <= 0    = -1
            | distSqF        <= 0    = -1
            | otherwise = screenFloorDiscard admitNativeDim admitRadius admitHpx distSqF
      -- MAT S3 SAVE (Viewer.MapSharp): a map-only texture (bump / shine) is admitted AT
      -- its raw screen floor, 1 texel per pixel. The engine clamp (tam_admit.h) would
      -- admit it one level sharper (floor - HEADROOM 1), which is where colour stays.
      -- Only with an honest floor (admitFloorLvl >= 0); never coarser than byteCap needs,
      -- never touching self-baked / HUD-pinned (they never reach this guard).
      mapSave <- isMapSaveTexture uuid
      let vramP       = if vramTexAdaptEnabled then vramP0 else 0.0
          computedLvl = if reducedResEnabled then computeDiscardLevel distSqF vramP else 0
          policyLvl   = case stickyHold of
            Just hold | vramP >= refitStickyRelease -> max computedLvl hold
            _                                       -> computedLvl
          discardLvl
            | selfBaked || hudPinned = byteCap         -- self-baked / HUD-pinned: force full MIP (0), byteCap-safe
            | mapSave && admitFloorLvl >= 0 = maximum [policyLvl, byteCap, admitFloorLvl]
            | otherwise = max policyLvl byteCap
      when vramTexAdaptEnabled $ bumpTexDiscardHist discardLvl
      when (selfBaked && discardLvl == 0) $ do
        putStrLn $ "[SELFBAKE] decode " ++ take 8 (uuidToString uuid)
                ++ " forced discard=0 (vramP=" ++ show (round (vramP * 100) :: Int) ++ "%)"
        hFlush stdout
      -- NVIDIA fast path: GPU-decode the J2C in the engine (RGBA on the GPU,
      -- then the same queueUpload→BC7 pipeline), freeing the CPU decode cores.
      -- On any GPU decode failure we fall through to the OpenJPEG CPU path — a
      -- malformed/unsupported codestream still decodes, just on the CPU.
      -- INC-1c: the engine owns the decode. The decoded RGBA never enters the
      -- Haskell heap, so OpenJPEG.hs's mallocBytes + trackOffHeap -- the largest
      -- finalizer-dependent off-heap allocation in the viewer -- no longer runs
      -- on the texture path.
      --
      -- THE AUTOMATIC CPU FALL-THROUGH IS GONE, AND THAT IS THE POINT. It was
      -- `when (not gpuOk) $ cpuDecodeAndUploadJ2K ...`, which re-decoded the same
      -- bytes in Haskell on EVERY non-success -- including the resolution-skip
      -- class and every transient backlog rejection. That fall-through was both the
      -- allocation this arc removes and the thing that MASKED the engine's outcome
      -- conflation (it silently re-classified everything downstream). Deleting it
      -- is what makes the quad-state load-bearing rather than decorative.
      --
      -- cpuDecodeAndUploadJ2K itself is NOT deleted: it is the opt-out control arm
      -- (OPENGIRL_ENGINE_J2C=0), which the A/B needs and which CLAUDE.md's
      -- default-ON rule requires be an opt-OUT rather than an opt-in.
      -- INC-2c: the pool is reachable only when the caller handed down an arbiter
      -- ref (⇒ it holds a claim) AND the opt-out flag is on. Nothing about the
      -- texture decides this, so the two unclaimed callers cannot reach it.
      let mAsyncTarget = if j2cAsyncEnabled then mAsyncOwned else Nothing
          syncEngineDecode = do
            atomicModifyIORef' texDecodeFetchRef (\x -> (x + 1, ()))  -- storm-war C: FETCH (declined-submit route)
            rc <- engineDecodeAndUploadJ2C tc uuid j2cData discardLvl distSqF 0
            case rc of
              0 -> noteDecodeFailure tc uuid (BS.length j2cData)
              2 -> do
                -- Backpressure: decoded fine, engine's backlog is saturated or a
                -- re-fit cooldown has not expired. Deliberately NO markFailed and NO
                -- success bookkeeping -- the retry machinery must see this texture as
                -- still-not-uploaded so it comes back. (WHITE-BODIES FIX 2 semantics,
                -- now reachable only for genuine backpressure rather than for every
                -- non-success.)
                nR <- atomicModifyIORef' texUploadRejectRef (\x -> (x+1, x+1))
                holdS <- noteBackpressure uuid   -- [UPLREJECT-HOLD]
                refusedAgain tc uuid
                when (nR <= 5 || nR `mod` 100 == 0) $ do
                  putStrLn $ "[TEX-UPLREJECT #" ++ show nR ++ "] " ++ uuidToString uuid
                           ++ " engine backpressure (backlog/cooldown) — will retry" ++ holdS
                  hFlush stdout
              _ -> pure ()   -- 1 and 3 are fully handled inside engineDecodeAndUploadJ2C
      case (tcEngineJ2cAvailable tc, mAsyncTarget) of
        (True, Just asyncOwned) -> do
          accepted <- engineSubmitJ2CAsync tc uuid j2cData discardLvl distSqF 0
                                           admitFloorLvl asyncOwned
          -- INC-2c: A REJECTED SUBMIT DECODES HERE AND NOW, on this worker.
          --
          -- MEASURED, not assumed (leg inc2cT2, 300 s, avatars=1): the pool saturates
          -- at ~1600 in flight during cold load and then rejects everything —
          -- 20529 of 24325 attempts, 84%. Without this fall-through each rejection
          -- discards an ALREADY-FETCHED codestream and the texture is re-published,
          -- so the cold-load window pays ~6x the fetch work to move 16% of decodes
          -- onto the pool. That would make a default-ON Inc-2c a REGRESSION against
          -- master precisely where texture load matters most.
          --
          -- ⚠ THIS IS NOT THE FALL-THROUGH INC-1c DELETED. That one was
          -- engine-failure → HASKELL decode, and its sin was re-classifying every
          -- non-success (including resolution-skip) as "retry in Haskell", which
          -- MASKED the engine's outcome conflation. This is pool-rejection → the
          -- SAME engine decoder, synchronously: identical ownership, identical
          -- quad-state handling, and it fires on exactly ONE two-valued condition
          -- ("the pool would not take it"), never on a decode outcome. Under
          -- saturation Inc-2c therefore degrades to exactly master's behaviour.
          unless accepted syncEngineDecode
        (True, Nothing) -> syncEngineDecode
        (False, _) -> cpuDecodeAndUploadJ2K tc uuid j2cData discardLvl distSqF 0

-- | Engine decode path: hand the raw J2C bytes to the engine, which decodes to
-- RGBA8 (OpenJPEG, CPU) and queues the upload internally.
-- INC-1c: returns the ENGINE'S RAW QUAD-STATE (see RENDERER_TEXUP_* in
-- renderer_c_api.h), not a Bool. It performs only the SUCCESS-side bookkeeping;
-- failure policy belongs to each caller, because the two callers need OPPOSITE
-- policies and a Bool cannot carry that:
--   * the decode path must markFailed on 0 (nothing else terminates a request);
--   * the re-fit path must NOT — the texture is ALREADY RESIDENT, so flipping it
--     to CEFailed would trigger a spurious re-request (the regression the
--     ':2041-2044' comment exists to prevent).
--
--   1 uploaded          -> recordDecodedDiscard + noteUploadSuccess + counter
--   3 resolution-skip   -> noteUploadSuccess ONLY. Ratified with BoxName
--                          2026-07-26: the texture IS resident (the GPU holds
--                          EQUAL-OR-HIGHER res), so retry state must clear --
--                          today it never does, which is a live master defect.
--                          But recordDecodedDiscard is an unconditional
--                          Map.insert, and we decoded COARSER than what is
--                          resident, so writing our level would overwrite finer
--                          truth with coarser hearsay and mislead the sticky
--                          clamp (:1784), setHudPinnedTextures (:1394) and the
--                          re-fit selector (:2191/:2288). Leaving the entry
--                          alone preserves the level from when the texture
--                          actually LANDED, which is the truth.
--   2 backpressure      -> no bookkeeping; caller retries.
--   0 decode failed     -> no bookkeeping; caller decides.
{-# INLINE engineDecodeAndUploadJ2C #-}
engineDecodeAndUploadJ2C :: TextureCache -> LLUUID -> BS.ByteString -> Int -> Float -> Word8 -> IO Word8
engineDecodeAndUploadJ2C tc uuid j2cData discardLvl distSqF allowDowngrade = do
  noteDecodePath tc True -- INC-1 witness: the engine path. Counted at ENTRY, not on
                         -- success, so a run whose decodes all FAIL still proves the
                         -- branch executed — the distinction a success-only counter
                         -- loses, and the one that separates "no effect" from
                         -- "the branch never ran".
  noteDecodeTotal        -- storm-war C: the denominator the attribution needs
  inFrustumSet <- readIORef (tcInFrustumRef tc)
  let inFrustumByte = if Set.member uuid inFrustumSet then 1 else 0 :: Word8
      distSq        = realToFrac distSqF :: CFloat
      uuidBS        = uuidBytes uuid
  (rc, w, h) <-
    BS.useAsCStringLen j2cData $ \(j2cPtr, j2cLen) ->
      BS.useAsCString uuidBS $ \uuidPtr ->
        alloca $ \wPtr -> alloca $ \hPtr -> do
          r <- rendererQueueTextureUploadJ2C
                 (castPtr uuidPtr)            -- uuid[16]
                 (castPtr j2cPtr)             -- raw J2C codestream bytes
                 (fromIntegral j2cLen)        -- length
                 (fromIntegral discardLvl)    -- discard level (engine honors it: OpenJPEG reduced-res)
                 distSq                       -- camera-relative squared distance (Slot 3)
                 inFrustumByte                -- session-37 axis-2 in-frustum flag
                 wPtr hPtr
                 allowDowngrade               -- RE-FIT: 0 normal, 1 re-fit (downgrade-only bucket)
          w' <- peek wPtr :: IO Word32
          h' <- peek hPtr :: IO Word32
          pure (r, fromIntegral w', fromIntegral h')
  case rc of
    1 -> do
      -- C1 (cache-lineage migration): the CEUploaded write (engine now owns RESOLVED,
      -- C0) and the tcDimensions write (engine getTextureResolution owns dims) are
      -- DELETED. The engine claim is released by the worker's `finally` (NOT here).
      recordDecodedDiscard tc uuid discardLvl  -- RE-FIT: track resident discard
      noteUploadSuccess tc uuid                -- C4-fix: clear retry state on recovery
      n <- atomicModifyIORef' (tcDecoded tc) (\x -> (x+1, x+1))
      when (n <= 3) $ do
        -- The engine decodes J2C with OpenJPEG on the CPU only (NVJ-DELETE,
        -- 6089bea16), so there is one path to name.
        putStrLn $ "[TEX ENG #" ++ show n ++ "] " ++ uuidToString uuid
                 ++ " " ++ show w ++ "x" ++ show h
                 ++ " (engine OpenJPEG CPU)"
        hFlush stdout
      pure rc
    3 -> do
      -- Resolution skip: the GPU already holds this texture at equal-or-higher
      -- resolution. A NORMAL outcome, not an error. Clear retry state ONLY --
      -- see the header note for why recordDecodedDiscard must NOT run here.
      noteUploadSuccess tc uuid
      nS <- atomicModifyIORef' texResSkipRef (\x -> (x+1, x+1))
      when (nS <= 3 || nS `mod` 500 == 0) $ do
        putStrLn $ "[TEX-RESSKIP #" ++ show nS ++ "] " ++ uuidToString uuid
                 ++ " " ++ show w ++ "x" ++ show h
                 ++ " already resident at >= this res (normal; retry state cleared)"
        hFlush stdout
      pure rc
    _ -> pure rc   -- 0 decode-failed / 2 backpressure: caller's policy

-- | INC-2c: hand the codestream to the engine's ASYNC pool instead of decoding it
-- on this worker. Sets @asyncOwned@ iff the pool ACCEPTED it, which transfers the
-- claim+stamp+count to 'drainJ2cCompletions'.
--
-- THE ARBITER IS WRITTEN HERE, NOT RETURNED. The ratified design says "did this
-- worker's submit return 1, decided before the finally" — an IORef written at the
-- instant of the submit's return satisfies that and survives one thing a returned
-- Bool does not: :708 wraps this call in `try`, so ANY throw after an accepted
-- submit would collapse a returned True into a `Left` and the finally would release
-- three things the pool still owns. Nothing between the submit and this write can
-- throw. The ref is allocated per invocation on the caller's own stack, so there is
-- exactly one releaser and no shared mutable state to race on.
--
-- THE SUBMIT'S OUTCOME SET IS TWO-VALUED and neither value is a decode failure:
-- 1 = accepted, 0 = rejected for byte budget / queue full. Rejection is
-- BACKPRESSURE and maps to the synchronous path's rc==2 arm. Mapping it to rc==0
-- would markFailed a texture that is merely queued-behind, i.e. white bodies.
-- Returns whether the pool ACCEPTED the codestream. False ⇒ the caller must decode it
-- synchronously (see the fall-through note at the call site); it does NOT mean failure.
--
-- TAM INC-2b: @screenFloorLvl@ is this texture's screen-space discard floor, or
-- NEGATIVE for "no honest floor". It is passed straight through to the engine,
-- which owns the clamp (engine/tam_admit.h). Haskell computes the floor because
-- only Haskell has the owner radius and the viewport height; Haskell does NOT
-- apply it, because the level has to be clamped before the engine's
-- (uuid, discardLevel)-keyed BC7 cache lookup and because INC-2c re-scores
-- resident textures with no Haskell call to hang the policy off.
{-# INLINE engineSubmitJ2CAsync #-}
engineSubmitJ2CAsync :: TextureCache -> LLUUID -> BS.ByteString -> Int -> Float -> Word8
                     -> Int -> IORef Bool -> IO Bool
engineSubmitJ2CAsync tc uuid j2cData discardLvl distSqF allowDowngrade screenFloorLvl asyncOwned = do
  -- ⚠ noteDecodePath is NOT called here, and NOT skipped either — it is called in the
  -- ACCEPTED branch only. Getting this wrong breaks the Inc-1 witness in one of two
  -- opposite ways, and this increment produced both before settling here:
  --   * counting every ATTEMPT double-counts declines (the sync fall-through counts
  --     them too) — leg 2 read 24250 "engine decodes" for 3796 real pool decodes;
  --   * counting NEITHER leaves the witness blind to the pool entirely — leg 3 read
  --     engine=3 while 2522 textures had in fact been decoded by the engine.
  -- Counting exactly the accepted submits, plus the sync path counting the declined
  -- ones itself, makes engine = every engine decode again, with no double count.
  noteAsyncEntry tc        -- INC-2c witness: an ATTEMPT to use the pool
  -- J2C-BP witness: claim->submit latency (the refill latency K has to cover).
  claimT <- Map.lookup uuid <$> readIORef (tcInflightSince tc)
  case claimT of
    Just t0 -> do
      t1 <- getMonotonicTime
      let ms = (t1 - t0) * 1000
          b | ms < 25 = 0 | ms < 100 = 1 | ms < 300 = 2 | ms < 1000 = 3 | otherwise = 4 :: Int
      atomicModifyIORef' (j2cFetchLatRefs !! b) (\x -> (x + 1, ()))
    Nothing -> pure ()
  inFrustumSet <- readIORef (tcInFrustumRef tc)
  let inFrustumByte = if Set.member uuid inFrustumSet then 1 else 0 :: Word8
      distSq        = realToFrac distSqF :: CFloat
  ok <- BS.useAsCStringLen j2cData $ \(j2cPtr, j2cLen) ->
          BS.useAsCString (uuidBytes uuid) $ \uuidPtr ->
            rendererJ2cSubmit
              (castPtr uuidPtr)             -- uuid[16]
              (castPtr j2cPtr)              -- raw J2C codestream (COPIED by the engine)
              (fromIntegral j2cLen)
              (fromIntegral discardLvl)
              distSq
              inFrustumByte
              allowDowngrade
              (fromIntegral screenFloorLvl)   -- TAM INC-2b: <0 = no honest floor
  if ok == 1
    then do
      writeIORef asyncOwned True            -- THE CLAIM TRANSFER (see above)
      atomicModifyIORef' j2cAsyncSubmitRef (\x -> (x + 1, ()))
      noteDecodePath tc True   -- INC-1 witness: an engine decode, counted exactly once
      -- storm-war C gauge, REPOSITIONED 2026-08-03. This is the DEFAULT route for
      -- every fetch-path decode, and it does not pass through
      -- 'engineDecodeAndUploadJ2C', so the attribution has to be taken HERE or the
      -- gauge prices only the sync residue (see the defect note at texDecodeTotalRef).
      -- Placed in the ACCEPTED branch for the SAME reason noteDecodePath is: a
      -- declined submit is decoded by the caller's 'syncEngineDecode', which counts
      -- it itself, so accepted-here + declined-there = every fetch decode, once.
      -- FETCH is the right bucket unconditionally: 'engineSubmitJ2CAsync' has exactly
      -- one caller (the decode path); re-fit deliberately routes synchronously
      -- through 'refitDecodeAndUpload'. If a second caller is ever added it MUST take
      -- an attribution argument rather than inherit this bucket silently.
      atomicModifyIORef' texDecodeFetchRef (\x -> (x + 1, ()))
      noteDecodeTotal
      pure True
    else do
      -- Rejected. claim+stamp+count stay with this worker, and the caller now decodes
      -- the codestream synchronously, so this is NOT a retry and NOT an upload
      -- rejection. Deliberately does NOT bump texUploadRejectRef: that counter means
      -- "the engine refused an UPLOAD", and reporting a pool-queue rejection there
      -- would make the upload path look broken while the texture in fact lands.
      nR <- atomicModifyIORef' j2cAsyncRejectRef (\x -> (x + 1, x + 1))
      when (nR <= 5 || nR `mod` 1000 == 0) $ do
        putStrLn $ "[INC2C-POOLFULL #" ++ show nR ++ "] " ++ uuidToString uuid
                 ++ " pool declined (byte budget/queue full) — decoding inline on this worker"
        hFlush stdout
      pure False

-- | INC-2c: the engine's ASYNC decode pool is ON by default. This is an opt-OUT
-- per CLAUDE.md — a working feature ships default-ON — and it is deliberately a
-- SEPARATE switch from OPENGIRL_ENGINE_J2C, giving three arms:
--
--   (default)               engine pool, asynchronous   <- treatment
--   OPENGIRL_J2C_ASYNC=0    engine, synchronous         <- Inc-1's shipped behaviour
--   OPENGIRL_ENGINE_J2C=0   Haskell OpenJPEG            <- pre-Inc-1 control
--
-- Two switches rather than a tri-state because the second one already exists and
-- already means "who owns the decode"; overloading it with "and how" is how an
-- A/B leg gets mis-set without anyone noticing.
{-# NOINLINE j2cAsyncEnabled #-}
j2cAsyncEnabled :: Bool
j2cAsyncEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_J2C_ASYNC"
  pure (v /= Just "0")

-- ---------------------------------------------------------------------------
-- INC-2c: the GRADUAL-FAILURE counters (§8 of the design doc)
-- ---------------------------------------------------------------------------
-- This increment's two failure modes are both SLOW. A claim leak presents as
-- textures gradually ceasing to load; a double release presents as over-publication
-- under crowding. Neither is visible in a short smoke, and neither is visible in a
-- counter that is only read once at the end of a run — by then a leak and a healthy
-- run differ by a number nobody has a baseline for. So these are sampled
-- PERIODICALLY and read as a TREND.
--
-- THE EXACT INVARIANT, and the reason it is worth more than the counters:
--
--     tcDownloads  ==  Map.size tcInflightSince        (always, by the contract)
--
-- Both move with the claim, at the same three places. tcDownloads clamps at 0, so a
-- DOUBLE decrement drives it BELOW the map size and it can never recover. That makes
-- `dlDrift` below a direct detector for the exact bug §3 of the design doc warns
-- about, rather than a proxy for it. A nonzero dlDrift is a defect, full stop.
--
-- The release-side split matters for the same reason: one total cannot say WHICH
-- side is wrong. finallyRel + drainRel + reapRel accounts for every claim taken, and
-- drainSkip counts completions that arrived for a uuid the reaper had already
-- released — a legitimate, expected event that MUST NOT decrement anything.
{-# NOINLINE j2cAsyncEntryRef #-}
j2cAsyncEntryRef :: IORef Int
j2cAsyncEntryRef = unsafePerformIO (newIORef 0)

{-# NOINLINE j2cAsyncSubmitRef #-}
j2cAsyncSubmitRef :: IORef Int
j2cAsyncSubmitRef = unsafePerformIO (newIORef 0)

{-# NOINLINE j2cAsyncRejectRef #-}
j2cAsyncRejectRef :: IORef Int
j2cAsyncRejectRef = unsafePerformIO (newIORef 0)

-- | J2C-BP (lane B 2026-09-29; memo P/_LANEB_OWNER_BUGS_RESULT_2026-09-29.md §11). The async pool broke
-- this module's own backpressure contract ("a worker won't pull the next UUID until this one is decoded"):
-- the workers pause only on m_pendingUploads, which the pool path bypasses (0-8 entries while the pool held
-- 1300-2600 codestreams, 376-511 MB, after every TP on BoxName). The pool is a FIFO, so the request order
-- (vsize sort, class order, TEX-AVNEAR) was flattened into fetch-completion order. The workers now also pause
-- while the pool holds more than 'j2cBpK' jobs, which keeps the backlog in the re-sorted request list.
-- DEFAULT ON; OPENGIRL_J2C_BP=0 restores the unthrottled intake. FREE class: worker threads, a POD read
-- under the pool's own mutex (the same threads already take it in submit), no texture-manager lock.
{-# NOINLINE j2cBpOn #-}
j2cBpOn :: Bool
j2cBpOn = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_J2C_BP"

-- | K >= R_max * L + texFetchWorkers, so the pool cannot run dry during the refill latency after the
-- workers resume. R_max = 100 decodes/s (the fastest pool drain measured on BoxName while backed up after
-- a TP: 64-98/s). K = 96 therefore tolerates a claim->submit refill latency of (96 - 8) / 100 = 0.88 s.
-- Chosen before the gate legs; [INC2C-ASYNC] reports the latency histogram and the pause count so the
-- legs CHECK it rather than tune it.
j2cBpK :: Int
j2cBpK = 96

{-# NOINLINE j2cBpPauseRef #-}
j2cBpPauseRef :: IORef Int
j2cBpPauseRef = unsafePerformIO (newIORef 0)

-- | Claim->submit latency histogram (ms buckets <25 / <100 / <300 / <1000 / >=1000), both arms.
{-# NOINLINE j2cFetchLatRefs #-}
j2cFetchLatRefs :: [IORef Int]
j2cFetchLatRefs = unsafePerformIO (mapM newIORef [0, 0, 0, 0, 0])

j2cPoolQueued :: IO Int
j2cPoolQueued = alloca $ \qPtr -> do
  poke qPtr (0 :: Word32)
  rendererJ2cStats nullPtr qPtr nullPtr nullPtr nullPtr nullPtr
  fromIntegral <$> peek qPtr

{-# NOINLINE j2cCompletionCountRef #-}
j2cCompletionCountRef :: IORef Int
j2cCompletionCountRef = unsafePerformIO (newIORef 0)

{-# NOINLINE j2cDrainReleaseRef #-}
j2cDrainReleaseRef :: IORef Int
j2cDrainReleaseRef = unsafePerformIO (newIORef 0)

{-# NOINLINE j2cDrainSkipRef #-}
j2cDrainSkipRef :: IORef Int
j2cDrainSkipRef = unsafePerformIO (newIORef 0)

{-# NOINLINE j2cFinallyReleaseRef #-}
j2cFinallyReleaseRef :: IORef Int
j2cFinallyReleaseRef = unsafePerformIO (newIORef 0)

{-# NOINLINE j2cReapReleaseRef #-}
j2cReapReleaseRef :: IORef Int
j2cReapReleaseRef = unsafePerformIO (newIORef 0)

{-# NOINLINE j2cDrainErrorRef #-}
j2cDrainErrorRef :: IORef Int
j2cDrainErrorRef = unsafePerformIO (newIORef 0)

-- | INC-2c: apply one completion's bookkeeping and release the claim+stamp+count the
-- submitting worker handed over. Render thread, once per drained completion.
--
-- THE STILL-STAMPED TEST IS THE ARBITER FOR BOTH, AND THE TEST-AND-DELETE IS ONE
-- ATOMIC STEP. Two things can legitimately end a claim lifetime before its
-- completion arrives:
--
--   * the 60 s reaper, for a decode slower than its threshold;
--   * a TELEPORT — 'clearTextureCache' empties tcInflightSince, zeroes tcDownloads,
--     clears the engine claim set AND drops tcDecodedDiscardRef, because the old
--     region's residency is gone.
--
-- THE TP CASE IS NEW WITH ASYNC and it is why the outcome, not just the release, is
-- gated. Synchronously the decode finished before the caller's generation check, so
-- bookkeeping could never outlive the region it described. A pool completion can:
-- it would write a residency level into the freshly-cleared tcDecodedDiscardRef for
-- a texture 'Renderer_TextureClearAll' has already destroyed, and clear the retry
-- state of a texture that now has to be fetched again. That is coarser-and-stale
-- hearsay overwriting the map whose whole contract is "the level from when the
-- texture actually LANDED" — the sticky clamp, setHudPinnedTextures and the re-fit
-- selector all read it.
--
-- Releasing twice is the other half. tcDownloads clamps at 0, so a second decrement
-- drives it below the true in-flight count permanently and SILENTLY, which
-- over-publishes. A read followed by a separate modify would reopen that window;
-- 'atomicModifyIORef'' returning the pre-delete membership closes it. The reaper and
-- this drain both run on the render thread (both from 'requestTextures'), so a
-- same-thread ordering is all that is needed against it.
--
-- Cost of gating: a >60 s decode that DID upload loses its residency record, so it
-- gets no sticky hold. That is the conservative branch of the clamp, and the engine
-- snapshot — not this map — is what keeps it from being re-fetched. Correct, and
-- strictly better than recording a level for a texture that may not be there.
{-# INLINE withAsyncClaim #-}
withAsyncClaim :: TextureCache -> LLUUID -> IO () -> IO ()
withAsyncClaim tc uuid applyBookkeeping = do
  -- [ALLOCBRACKET] drainDel — SIBLING delete site, and in the SHIPPED (async)
  -- configuration this is the delete that actually carries the traffic: siteB
  -- only runs for decodes the pool REJECTED. siteB and drainDel must be read as
  -- one quantity.
  --
  -- The closing read is forced through 'stillLive' so the 'Map.member' probe
  -- thunk is charged to this bracket rather than leaking into the caller's
  -- accounting. This is byte-identical semantics: the very next line
  -- ('if not stillLive') forces it unconditionally anyway; it is forced one
  -- statement earlier, nothing more.
  abG0 <- getAllocationCounter
  stillLive <- atomicModifyIORef' (tcInflightSince tc) $ \m ->
                 (Map.delete uuid m, Map.member uuid m)
  abG1 <- stillLive `seq` getAllocationCounter
  abNote abSiteDrainDel (abG0 - abG1)
  if not stillLive
    then
      -- Expected and harmless. Counted rather than ignored: a drainSkip rate that
      -- CLIMBS means decodes are routinely outliving the reaper, which is a real
      -- signal about pool saturation even though each individual skip is correct.
      atomicModifyIORef' j2cDrainSkipRef (\x -> (x + 1, ()))
    else do
      -- Guarded because 'rendererJ2cDrainCompletions' has already REMOVED every
      -- record it handed us: a throw here would abort the batch and strand every
      -- remaining texture's claim until the reaper, with nothing left to redeliver.
      -- The release below therefore runs whatever happens.
      outcome <- try applyBookkeeping :: IO (Either SomeException ())
      case outcome of
        Right () -> pure ()
        Left e -> do
          nE <- atomicModifyIORef' j2cDrainErrorRef (\x -> (x + 1, x + 1))
          when (nE <= 5) $ do
            putStrLn $ "[INC2C-DRAIN-ERR #" ++ show nE ++ "] " ++ uuidToString uuid
                     ++ " " ++ take 160 (show e)
            hFlush stdout
      rendererTextureReleaseClaim (uuidBytes uuid)
      atomically $ modifyTVar' (tcDownloads tc) (\d -> max 0 (d - 1))
      atomicModifyIORef' j2cDrainReleaseRef (\x -> (x + 1, ()))

-- | Count an ENTRY into the async path — before the submit, so a run whose every
-- submit is REJECTED still proves the branch executed. Same discipline as the
-- Inc-1 witness: an instrument that reads 0 must distinguish "no effect" from
-- "never ran", and only entry-counting does that.
--
-- IT ALSO CARRIES THE DENSE SAMPLING CLOCK. Measured on the first leg: the
-- frame-driven gate in 'requestTextures' counts ASSET-COLLECT PASSES, and those are
-- very unevenly spaced — tcFrameCounter had not reached 60 four minutes in (cold load,
-- almost no passes) and then reached 600 by the 300 s mark once the region was
-- streaming. A `mod 600` gate therefore yielded exactly TWO samples for the whole leg,
-- which is a before/after pair and not a trend. Decodes are the even, dense clock
-- (~3600 in that same leg), so the trend rides them.
--
-- ⚠ The early reading is what made the sparse gate look DEAD rather than merely
-- uneven, and it was wrong: a rate read off an early window is not that window's
-- steady state. The gate is sparse, not dead.
--
-- The frame gate is KEPT as the backstop, because in the SYNC arm this function never
-- runs, and then a run with no line at all cannot be told apart from a broken
-- instrument.
{-# INLINE noteAsyncEntry #-}
noteAsyncEntry :: TextureCache -> IO ()
noteAsyncEntry tc = do
  n <- atomicModifyIORef' j2cAsyncEntryRef (\x -> (x + 1, x + 1))
  when (n `mod` 100 == 0) $ do
    f <- readIORef (tcFrameCounter tc)
    noteAsyncTrend tc "entry" f

-- | The §8 trend line. Called from 'requestTextures' on a frame cadence, NOT at
-- shutdown: the whole point is the shape over the soak.
--
-- inPool     submits - completions. Bounded oscillation = healthy. A monotone climb
--            = completions are being lost (the 60 s reaper should absorb them —
--            confirm reapRel rises to match, rather than assuming it does).
-- dlDrift    tcDownloads - Map.size tcInflightSince. Zero in the steady state.
--
--            ⚠ THE ALARM IS ON ACCUMULATION. Not magnitude, not sign, not run length
--            — those were each tried and each was wrong, and the corrections are kept
--            here because the wrong versions were both PLAUSIBLE.
--
--            `tcDownloads` and `Map.size tcInflightSince` are read as two SEPARATE
--            non-atomic reads, while the code that maintains them moves the pair as
--            two consecutive statements in THREE places, and they do NOT agree on
--            order:
--
--              runOne acquire          insert stamp,  then +1 count   -> window -N
--              requestBakedTextures    +1 count,      then insert     -> window +N
--              every release path      delete stamp,  then -1 count   -> window +N
--
--            ⇒ BOTH SIGNS ARE PRODUCED BY BENIGN SAMPLING. A sampler catching N
--            workers inside one of those pairs reads exactly ±N, bounded by how many
--            workers are momentarily in flight, and self-cancelling.
--
--            A REAL DEFECT IS CUMULATIVE, and that is the only thing that separates
--            it. The leak leg 1 found read +41 AND EQUALLED drainSkip AND GREW: every
--            lost insert permanently orphaned one count. So the test is whether
--            |drift| TRACKS THE EVENT COUNT or stays bounded while the event count
--            climbs into the hundreds.
--
--            ⚠ TWO SUPERSEDED VERSIONS, both mine, both from inferring the rule from
--            whatever samples were in hand instead of from the code:
--              * |drift| >= 2 -- inferred from FOUR quiet samples. A churn soak read
--                -5 with runs of 14 while every identity closed exactly. Magnitude and
--                run length track WORKERS IN FLIGHT, so the threshold moved with load.
--              * "negative by construction, any positive is the leak" -- asserted as
--                mechanism after reading only runOne's acquire. The other two paths
--                order the pair the other way and produce positives. 3 of 3450 soak
--                samples were +1.
--            The samples were never going to say which axis was right; only the code
--            could, and it had not been read to the end.
--
--            Soak evidence for the current reading: 3450 samples, 259 nonzero, drift
--            bounded in [-5, +1] throughout, min per fifth of the run -4/-5/-5/-4/-5
--            (flat). 259 lost decrements would sit near -259.
-- claims     Map.size tcInflightSince = claims outstanding. Monotone climb = leak.
-- rel        finally / drain / reap split, plus drainSkip (expected, harmless).
{-# INLINE noteAsyncTrend #-}
noteAsyncTrend :: TextureCache -> String -> Int -> IO ()
noteAsyncTrend tc src frame = do
  entries <- readIORef j2cAsyncEntryRef
  subs    <- readIORef j2cAsyncSubmitRef
  rej     <- readIORef j2cAsyncRejectRef
  comps   <- readIORef j2cCompletionCountRef
  drainR  <- readIORef j2cDrainReleaseRef
  drainS  <- readIORef j2cDrainSkipRef
  finR    <- readIORef j2cFinallyReleaseRef
  reapR   <- readIORef j2cReapReleaseRef
  bpPauses <- readIORef j2cBpPauseRef
  lat     <- mapM readIORef j2cFetchLatRefs
  claims  <- Map.size <$> readIORef (tcInflightSince tc)
  dls     <- readTVarIO (tcDownloads tc)
  -- INC-2c: the POOL'S OWN BYTES. The pool copies each codestream into engine memory,
  -- which is invisible to every Haskell-side gauge -- offHeapMB, the retainer census
  -- and the GC pause all read clean while private commit climbed ~9.8 GB across a
  -- 92-minute churn soak. This is the increment's own allocation and it was the one
  -- suspect that arc could not exclude, so it is measured here rather than argued
  -- about. queued is the pool's backlog depth; poolMB is what it is holding.
  (poolQueued, poolBytes) <-
    alloca $ \qPtr -> alloca $ \bPtr -> do
      poke qPtr (0 :: Word32)
      poke bPtr (0 :: Word64)
      rendererJ2cStats nullPtr qPtr bPtr nullPtr nullPtr nullPtr
      q <- peek qPtr
      b <- peek bPtr
      pure (fromIntegral q :: Int, fromIntegral b :: Integer)
  putStrLn $ "[INC2C-ASYNC] src=" ++ src ++ " f=" ++ show frame
          ++ " async=" ++ (if j2cAsyncEnabled then "ON" else "OFF")
          ++ " entries=" ++ show entries
          ++ " submits=" ++ show subs ++ " inlineDeclined=" ++ show rej
          -- OFFLOAD SHARE, printed forever and deliberately as a PERCENTAGE. A pool
          -- that silently degrades to 0% offload still decodes every texture (the
          -- saturation fall-through guarantees that), so nothing breaks and no
          -- counter looks alarming -- it is the absent-witness class wearing async's
          -- clothes. Two raw totals side by side do not make that visible at a
          -- glance; a share does, and it is the number that says whether this
          -- increment is doing anything at all.
          ++ " offload=" ++ show ((100 * subs) `div` max 1 (subs + rej)) ++ "%"
          ++ " completions=" ++ show comps
          ++ " inPool=" ++ show (subs - comps)
          ++ " claims=" ++ show claims
          ++ " downloads=" ++ show dls
          ++ " dlDrift=" ++ show (dls - claims)
          ++ " rel[fin/drain/reap]=" ++ show finR ++ "/" ++ show drainR ++ "/" ++ show reapR
          ++ " drainSkip=" ++ show drainS
          ++ " poolQueued=" ++ show poolQueued
          ++ " poolMB=" ++ show (poolBytes `div` (1024 * 1024))
          ++ " bp=" ++ (if j2cBpOn then "1" else "0") ++ " K=" ++ show j2cBpK
          ++ " bpPauses=" ++ show bpPauses
          ++ " fetchMs[<25/<100/<300/<1000/>=1000]=" ++ intercalate "/" (map show lat)
          -- NO VERDICT ON THIS LINE, DELIBERATELY. dlDrift is only interpretable
          -- ACROSS samples: both signs occur benignly (the three maintaining sites
          -- disagree on statement order), so a single reading cannot distinguish the
          -- sampling window from a defect no matter which way it points. Two previous
          -- versions of this suffix DID render a verdict — one on magnitude, one on
          -- sign — and both were wrong, and both got read as authoritative because a
          -- log line looks like a conclusion. The value goes out bare; judge it on
          -- whether |drift| tracks the event count or stays bounded.
          ++ (if dls /= claims then "  (drift: judge on accumulation across samples, not here)" else "")
  hFlush stdout

-- | WHITE-BODIES FIX 2 (2026-07-17): count of CPU-decoded uploads the engine
-- REJECTED at queue time (512MB backlog cap / res-skip / cooldown all return 0).
-- Before this fix the reject was invisible AND recorded as success, poisoning
-- residency bookkeeping (Haskell believed content resident that never landed).
{-# NOINLINE texUploadRejectRef #-}
texUploadRejectRef :: IORef Int
texUploadRejectRef = unsafePerformIO (newIORef 0)

-- | [UPLREJECT-HOLD] (AFTER_WED row 69, 2026-12-17). An upload the engine refused for backpressure (return code 2:
-- backlog cap / role pending / re-fit cooldown) used to be wanted again on the very next publish, because the
-- reject sites write no retry state and 'fetchWanted' honours 'tcRetryReady' only for engine failed-set members.
-- With the backlog full that is fetch + decode + reject every pass: 2.7 - 3.5 x the distinct decodes on a storm
-- leg (memory/lanes/lane-HPSCENE_UPLREJECT_PAPER_2026-12-17.md). Now each reject stamps a short per-texture
-- "not before" time: 0.5 s, doubling per consecutive reject, capped at 8 s. 'fetchWanted' (the publish filter and
-- 'prioRequestLapsed') and the worker claim ('claimRetryOk') refuse the texture until it passes;
-- 'noteUploadSuccess' clears it; a TP clears the map ('clearTextureCache'). It is NOT a failure: no failed-set
-- mark and no 'tcAttempts' bump, so the lifetime retry cap and the white-bodies rule (a rejected upload is never
-- recorded as resident) are untouched. The baked requester ('requestBakedTextures') is NOT gated: its count is
-- bounded by 'bakeConcurrency' and its caller memo keys on 'tcRetryReady' wakes only.
-- Default ON. Opt-out OPENGIRL_UPLREJECT_HOLD=0 = the old behaviour (also the negative control).
--
-- PIN class: FREE data, no thunk domain. Writers = the decode / drain / fetch worker threads at the three reject
-- sites + 'noteUploadSuccess'; readers = hs-render ('fetchWanted' callers) and the fetch workers
-- ('claimRetryOk'). Every write is force-THEN-write ('modifyIORef'', or an explicit seq before 'writeIORef') on a
-- "Data.Map.Strict" map of 'UplHold', whose two fields are strict, so the map spine, the keys and the values are
-- evaluated by the WRITER before the new map is visible. No reader ever forces a thunk another thread could also
-- force. This is the 'tcRetryReady' pattern on purpose, NOT 'atomicModifyIORef'' (which installs the new value
-- before forcing it). The price is a lost update when two writers race, and both losses are harmless here: a lost
-- stamp is one extra retry, a lost delete is an entry that expires by its own time.
data UplHold = UplHold !Int !Double   -- ^ consecutive rejects, monotonic-seconds "not before"

{-# NOINLINE uplRejectHoldOn #-}
uplRejectHoldOn :: Bool
uplRejectHoldOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_UPLREJECT_HOLD"
  pure (v /= Just "0")

{-# NOINLINE uplRejectHoldRef #-}
uplRejectHoldRef :: IORef (Map.Map LLUUID UplHold)
uplRejectHoldRef = unsafePerformIO (newIORef Map.empty)

-- | A hold older than this no longer counts as "consecutive": the next reject starts again at 0.5 s.
uplHoldStaleSecs :: Double
uplHoldStaleSecs = 30.0

-- | Is this texture inside its backpressure hold? (Always False with the opt-out: the map stays empty.)
{-# INLINE uplHeld #-}
uplHeld :: Map.Map LLUUID UplHold -> Double -> LLUUID -> Bool
uplHeld m now u = case Map.lookup u m of
  Just (UplHold _ t) -> now < t
  Nothing            -> False

-- | Every backpressure reject site calls this once (after its texUploadRejectRef bump): count the reject by
-- kind for the exit-time [UPLREJECT-TOTAL] line (both arms, no opt-out), then stamp the hold.
noteBackpressure :: LLUUID -> IO String
noteBackpressure uuid = do
  uplRejectNoteKind uuid
  noteBackpressureHold uuid

-- | Stamp the hold for one backpressure reject. Returns the suffix for the [TEX-UPLREJECT] line, printed in
-- BOTH arms so a control leg proves which arm it ran.
noteBackpressureHold :: LLUUID -> IO String
noteBackpressureHold uuid
  | not uplRejectHoldOn = pure " hold=OFF (OPENGIRL_UPLREJECT_HOLD=0)"
  | otherwise = do
      now <- getMonotonicTime
      m <- readIORef uplRejectHoldRef
      let n = case Map.lookup uuid m of
                Just (UplHold k t) | now - t <= uplHoldStaleSecs -> k + 1
                _                                                -> 1 :: Int
          secs = min 8.0 (0.5 * fromIntegral ((2 :: Int) ^ min 5 (n - 1))) :: Double
          m' = Map.insert uuid (UplHold n (now + secs)) m
      m' `seq` writeIORef uplRejectHoldRef m'
      pure (" hold=" ++ show secs ++ "s n=" ++ show n)

-- | [UPLGATE] (AFTER_WED row 69 fix v2, 2026-12-17). Gate on the BACKLOG ITSELF. The per-texture hold above
-- failed its proof: on a deep storm hundreds of scene textures each paid the hold ramp, and the bakes were not
-- held at all (BoxName leg uplH3: 11,700 rejects with the hold ON). The cause is upstream of the reject: the fetch
-- workers and the bake requester start work the engine has no room for. The worker's old entry-count pause
-- (`pend > 128`) never fires in the viewer exe: 'rendererGetPendingTextureUploadCount' links to the stub in
-- cbits/imgui_stubs.c there and reads 0. This gate reads the engine's byte counter instead (one relaxed atomic
-- load, no lock).
--
-- Scene textures ('texFetchWorker'): a worker does not pull while
--   bytes + (inFlight + 1) * 4 MiB > cap - 32 MiB        (and bytes >= cap / 4)
-- inFlight = 'tcDownloads' (claims not yet finished, the async decode pool included); 4 MiB = the measured mean
-- backlog entry (uplH3: 512 MB over 127 - 146 entries). The `bytes >= cap / 4` floor means a drifted
-- 'tcDownloads' can never close the gate over a small backlog: the upload drain always has > 100 MB to work on.
-- The scene line (480 MiB) sits ABOVE the engine's 90 % [ATLAS-HOLD-STARVE] line (460.8 MiB) on purpose: a stuck
-- backlog still climbs past 476 MiB, so that yield still fires. Do not lower the line under 90 % of the cap.
--
-- Bakes ('requestBakedTextures', hs-render): the top 32 MiB band is theirs, so when room appears bakes go BEFORE
-- scene textures. A pass starts only the bakes that fit, bakes in flight counted.
-- v4 (row 69 fix A, 2026-12-18): a bake is metered at 32 MiB (the engine reserves w*h*8 for off-thread
-- conversion, and the self bakes are 2048: 32 MiB, not the 8 MiB v3 assumed) against cap + the engine's bake
-- allowance ('uplGateBakeOverCap', 64 MiB: the engine lets a bake the viewer marked exceed the cap by that much,
-- see [BAKE-OVERCAP] in engine/texture_manager.cpp). At a scene-full backlog (480 - 508 MiB) that is 2 - 3 bakes.
-- BOUND: a deferred bake waits at most 'uplGateBakeBoundSecs' (2.0 s, plus one frame); then the bound fires.
-- v3 passed every avatar's bakes ungated on that frame, into a backlog with 4 - 7 MB left (BoxName ybUG3 chain B: every
-- printed H reject followed a bound fire at pendMB 505 - 508). v4's bound fire passes only what fits under
-- cap + allowance, bakes in flight counted, so it never sends a bake over cap + 64 MiB; it stays as the clock
-- reset + the [UPLGATE-BAKE] line. Liveness no longer needs it: below the cap there are always 64 MiB for bakes
-- alone, and in-flight bakes free their room when they land (pool entries also expire after 30 s).
-- The bound assumes asset-collect passes less than 'uplGateBakeStreakSecs' apart.
--
-- Default ON. Opt-out OPENGIRL_UPLREJECT_GATE=0 = no byte gate (also the negative control). The banner line
-- "[UPLGATE] on=..." prints once in both arms. The per-texture hold stays as the backstop for what still rejects
-- (a 2048 texture is 32 MiB, 8 x the estimate).
--
-- PIN class: FREE for the engine getter (POD out, any thread). The worker gate runs on the fetch worker threads
-- and reads only evaluated values: a Word64 from the FFI and the 'tcDownloads' TVar Int ('modifyTVar'' writers).
-- 'uplGatePauseRef' is written and read by the workers only. The bake gate state ('uplGateBakeRef') is hs-render
-- only (PIN_RENDER caller), strict fields, written with ($!). No thunk domain is shared across threads.
{-# NOINLINE uplGateCap #-}
uplGateCap :: Word64   -- the engine reject cap in bytes; 0 = gate off (opt-out, or no engine cap: the m31 stub)
uplGateCap = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_UPLREJECT_GATE"
  cap <- rendererGetPendingTextureUploadBytesCap
  let on = v /= Just "0" && cap > 4 * uplGateBakeBandBytes
  putStrLn $ "[UPLGATE] on=" ++ show on ++ " capMB=" ++ show (cap `div` 1048576)
          ++ " sceneLineMB=" ++ show ((cap - min cap uplGateBakeBandBytes) `div` 1048576)
          ++ " estMB=" ++ show (uplGateEstBytes `div` 1048576)
          ++ " bakeEstMB=" ++ show (uplGateBakeEstBytes `div` 1048576)
          ++ " bakeSceneEstMB=" ++ show (uplGateBakeSceneEstBytes `div` 1048576)
          ++ " bakeOverCapMB=" ++ show (uplGateBakeOverCap `div` 1048576)
          ++ " bakeBoundS=" ++ show uplGateBakeBoundSecs
          ++ " v=4 env=OPENGIRL_UPLREJECT_GATE,OPENGIRL_BAKE_OVERCAP"
  hFlush stdout
  pure $! if on then cap else 0

-- | [BAKE-OVERCAP] v4: how far the engine lets a viewer-marked bake take the backlog past the cap (64 MiB; 0 with
-- OPENGIRL_BAKE_OVERCAP=0, and 0 on the m31 stub, which writes no fields). Read from the engine, so the gate and
-- the engine cannot disagree. Forced on the init thread (see the seq after the TextureCache record).
{-# NOINLINE uplGateBakeOverCap #-}
uplGateBakeOverCap :: Word64
uplGateBakeOverCap = unsafePerformIO $ do
  fs <- uplRejectSrcDiag
  pure $! case drop 11 fs of
    (v : _) -> v
    []      -> 0

-- | [UPLREJECT-SRC] v4: the engine's diag fields (see 'rendererGetUploadRejectDiag'); [] on the m31 stub.
uplRejectSrcDiag :: IO [Word64]
uplRejectSrcDiag = allocaArray 16 $ \p -> do
  n <- rendererGetUploadRejectDiag p 16
  peekArray (min 16 (fromIntegral n)) p

-- | uplGateBakeEstBytes (v4 32 MiB) meters bake ROOM against cap + allowance. uplGateBakeSceneEstBytes (8 MiB,
-- the v3 value) is what the SCENE line reserves per admitted bake: kept at v3 on purpose, so the scene gate and
-- the load it admits are exactly v3's (fix A moves bakes above the cap; it does not take room from the scene).
uplGateEstBytes, uplGateBakeEstBytes, uplGateBakeSceneEstBytes, uplGateBakeBandBytes :: Word64
uplGateEstBytes          = 4 * 1024 * 1024
uplGateBakeEstBytes      = 32 * 1024 * 1024
uplGateBakeSceneEstBytes = 8 * 1024 * 1024
uplGateBakeBandBytes     = 32 * 1024 * 1024

-- | The longest a deferred bake start waits before one ungated pass.
uplGateBakeBoundSecs :: Double
uplGateBakeBoundSecs = 2.0

-- | No deferral for this long = the waiting streak ended; the next deferral starts a new clock.
uplGateBakeStreakSecs :: Double
uplGateBakeStreakSecs = 5.0

-- | Scene gate, pure. cap must be > the bake band (guaranteed by 'uplGateCap').
-- bakeRes (v3, 2026-12-17) = bakes ADMITTED and not yet seen by the completion drain (fetching, or waiting in the
-- async decode pool; see 'uplGateBakeReserved'). Each is already in 'tcDownloads' at the 4 MiB scene estimate, so
-- only the difference to the 8 MiB bake estimate is added: the scene now leaves an admitted bake's room free.
-- Without it (BoxName chain B, 3 of 4 gate-on legs) the scene filled to 491 - 496 MiB while bakes admitted earlier
-- were still downloading or decoding, and those bakes then hit the engine cap in one burst.
{-# INLINE uplGateSceneClosed #-}
uplGateSceneClosed :: Word64 -> Word64 -> Int -> Int -> Bool
uplGateSceneClosed cap bytes inflight bakeRes =
  bytes >= cap `div` 4
  && bytes + (fromIntegral (max 0 inflight) + 1) * uplGateEstBytes
           + fromIntegral (max 0 bakeRes) * (uplGateBakeSceneEstBytes - uplGateEstBytes)
     > cap - uplGateBakeBandBytes

-- | How many more bakes fit under `limit`, pure. v4: the caller passes limit = cap + 'uplGateBakeOverCap', and
-- each bake costs 'uplGateBakeEstBytes' (32 MiB).
{-# INLINE uplGateBakeRoom #-}
uplGateBakeRoom :: Word64 -> Word64 -> Int -> Int
uplGateBakeRoom limit bytes bakeInflight
  | bytes >= limit = 0
  | otherwise      = max 0 (fromIntegral ((limit - bytes) `div` uplGateBakeEstBytes) - max 0 bakeInflight)

{-# NOINLINE uplGatePauseRef #-}
uplGatePauseRef :: IORef Int
uplGatePauseRef = unsafePerformIO (newIORef 0)

-- | [UPLGATE] v3 (2026-12-17): bakes handed to the engine's async decode pool, by hand-off time. A bake leaves
-- 'tcBakeInflight' when its fetch worker hands the J2C to the pool (see 'releaseClaimAndAccounting' in the bake
-- fetch), but its bytes reach the engine backlog only when the pool decodes and queues it. Added on the bake
-- fetch worker, removed by the completion drain ('drainJ2cCompletions', hs-render), read by both gates. An entry
-- older than 'uplGateBakePoolStaleSecs' is not counted and is pruned at the next add (a completion lost to a TP
-- cannot hold room for ever). Empty with the gate off (the add is skipped).
-- PIN: strict Map (Data.Map.Strict) of an evaluated key to a Double, every write by atomicModifyIORef', so the
-- value in the IORef is always fully built: no thunk crosses threads.
{-# NOINLINE uplGateBakePoolRef #-}
uplGateBakePoolRef :: IORef (Map.Map LLUUID Double)
uplGateBakePoolRef = unsafePerformIO (newIORef Map.empty)

uplGateBakePoolStaleSecs :: Double
uplGateBakePoolStaleSecs = 30.0

uplGateBakePoolAdd :: LLUUID -> IO ()
uplGateBakePoolAdd uuid
  | uplGateCap == 0 = pure ()
  | otherwise = do
      now <- getMonotonicTime
      atomicModifyIORef' uplGateBakePoolRef $ \m ->
        (Map.insert uuid now (Map.filter (\t -> now - t <= uplGateBakePoolStaleSecs) m), ())

uplGateBakePoolDone :: LLUUID -> IO ()
uplGateBakePoolDone uuid = do
  m <- readIORef uplGateBakePoolRef
  when (Map.member uuid m) $ atomicModifyIORef' uplGateBakePoolRef (\m' -> (Map.delete uuid m', ()))

uplGateBakePoolCount :: Double -> IO Int
uplGateBakePoolCount now = do
  m <- readIORef uplGateBakePoolRef
  pure $! Map.foldl' (\a t -> if now - t <= uplGateBakePoolStaleSecs then a + 1 else a) (0 :: Int) m

-- | Bakes admitted and not yet seen by the completion drain: fetching ('tcBakeInflight') + in the decode pool.
uplGateBakeReserved :: TextureCache -> Double -> IO Int
uplGateBakeReserved tc now = do
  held <- readTVarIO (tcBakeInflight tc)
  poolN <- uplGateBakePoolCount now
  pure $! Map.size held + poolN

-- | [UPLREJECT-TOTAL] (row 69 v3, 2026-12-17). Every backpressure reject counted by kind, printed ONCE at exit
-- ('uplRejectFinal', called from the loop-exit block in app/OpenGirl.hs), in BOTH arms, no opt-out. The
-- [TEX-UPLREJECT #n] lines print #1 - #5 and then every 100th, so a reader that classifies those lines compares
-- a near-complete count (a leg with < 100 rejects) against a 1-in-100 sample (BoxName chain B, paper section 9).
-- bake = the reject's id was started as an avatar bake fetch this session ('uplBakeIdsRef', added on hs-render
-- in 'requestBakedTextures'); other = everything else. bake + other = all (the texUploadRejectRef total).
{-# NOINLINE uplBakeIdsRef #-}
uplBakeIdsRef :: IORef (Set.Set LLUUID)
uplBakeIdsRef = unsafePerformIO (newIORef Set.empty)

data UplRejKind = UplRejKind !Int !Int   -- bake, other

{-# NOINLINE uplRejectKindRef #-}
uplRejectKindRef :: IORef UplRejKind
uplRejectKindRef = unsafePerformIO (newIORef (UplRejKind 0 0))

uplRejectNoteKind :: LLUUID -> IO ()
uplRejectNoteKind uuid = do
  isBake <- Set.member uuid <$> readIORef uplBakeIdsRef
  atomicModifyIORef' uplRejectKindRef $ \(UplRejKind b o) ->
    (if isBake then UplRejKind (b + 1) o else UplRejKind b (o + 1), ())

uplRejectFinal :: IO ()
uplRejectFinal = do
  n <- readIORef texUploadRejectRef
  UplRejKind b o <- readIORef uplRejectKindRef
  ids <- Set.size <$> readIORef uplBakeIdsRef
  pauses <- readIORef uplGatePauseRef
  UplBakeGate _ _ _ defers fires <- readIORef uplGateBakeRef
  putStrLn $ "[UPLREJECT-TOTAL] all=" ++ show n ++ " bake=" ++ show b ++ " other=" ++ show o
          ++ " bakeIds=" ++ show ids ++ " gate=" ++ show (uplGateCap /= 0) ++ " pauses=" ++ show pauses
          ++ " bakeDefers=" ++ show defers ++ " boundFires=" ++ show fires
          ++ " (exit-time totals: every reject counted, both arms)"
  -- [UPLREJECT-SRC] row 69 v4 (2026-12-18): the engine's side of the same rejects, on its own line so the
  -- [UPLREJECT-TOTAL] readers keep parsing. Every engine rc 2 by source (cap; the role-pending smaller-refinement
  -- guard; the downgrade cooldown), each as unmarked/marked, where marked = a viewer-started bake (the same ids as
  -- bakeIds above). A cache-hit (BC7) refusal is not an rc 2 (the engine decodes the texture instead), so the
  -- three sources should sum to all= and their marked halves to bake=. peakBytes = the host backlog's highest
  -- value at any insert; limitBytes = cap + the bake allowance.
  fs <- uplRejectSrcDiag
  putStrLn $ case fs of
    (cu : cm : ru : rm : du : dm : peak : pass : bc7 : marked : drops : over : cap : _) ->
      "[UPLREJECT-SRC] capRej=" ++ show cu ++ "/" ++ show cm ++ " roleRej=" ++ show ru ++ "/" ++ show rm
        ++ " cooldownRej=" ++ show du ++ "/" ++ show dm ++ " peakBytes=" ++ show peak
        ++ " peakMB=" ++ show (peak `div` 1048576) ++ " capBytes=" ++ show cap ++ " overCapBytes=" ++ show over
        ++ " limitBytes=" ++ show (cap + over) ++ " overCapPass=" ++ show pass ++ " bc7CapRefusals=" ++ show bc7
        ++ " markedIds=" ++ show marked ++ " markDrops=" ++ show drops
        ++ " (exit-time, engine; rejects as unmarked/marked-bake)"
    _ -> "[UPLREJECT-SRC] fields=" ++ show (length fs) ++ " (no engine diag: m31 stub or an older DLL)"
  hFlush stdout

-- | Fetch-worker side: True = do not pull now (the caller sleeps 8 ms and asks again).
uplGateWorkerClosed :: TextureCache -> IO Bool
uplGateWorkerClosed tc
  | uplGateCap == 0 = pure False
  | otherwise = do
      bytes <- rendererGetPendingTextureUploadBytes
      if bytes < uplGateCap `div` 4
        then pure False
        else do
          inflight <- readTVarIO (tcDownloads tc)
          bakeRes <- uplGateBakeReserved tc =<< getMonotonicTime
          let closed = uplGateSceneClosed uplGateCap bytes inflight bakeRes
          when closed $ do
            n <- atomicModifyIORef' uplGatePauseRef (\x -> (x + 1, x + 1))
            when (n == 1 || n `mod` 5000 == 0) $ do
              putStrLn $ "[UPLGATE] pause #" ++ show n ++ " pendMB=" ++ show (bytes `div` 1048576)
                      ++ " inflight=" ++ show inflight ++ " bakeRes=" ++ show bakeRes
              hFlush stdout
          pure closed

-- | Bake gate state (hs-render only): streak start (0 = none), last deferral time, the frame the bound last
-- fired on, deferral count, bound-fire count.
data UplBakeGate = UplBakeGate !Double !Double !Int !Int !Int

{-# NOINLINE uplGateBakeRef #-}
uplGateBakeRef :: IORef UplBakeGate
uplGateBakeRef = unsafePerformIO (newIORef (UplBakeGate 0 0 (-1) 0 0))

-- | Bake side: the prefix of this pass's bake starts that the backlog has room for (see the block comment for
-- the bound). All of them when the gate is off or when they fit. v4: the bound-fire frame passes only the prefix
-- that fits under cap + 'uplGateBakeOverCap' too (v3 passed all of them there).
uplGateBakes :: TextureCache -> Double -> Int -> [a] -> IO [a]
uplGateBakes tc now heldN xs
  | null xs || uplGateCap == 0 = pure xs
  | otherwise = do
      bytes <- rendererGetPendingTextureUploadBytes
      -- v3: a bake waiting in the async decode pool has left 'tcBakeInflight' (heldN) but its bytes have not
      -- reached the engine yet; count it too, or the same room is handed out twice.
      poolN <- uplGateBakePoolCount now
      let room = uplGateBakeRoom (uplGateCap + uplGateBakeOverCap) bytes (heldN + poolN)
      if room >= length xs
        then pure xs
        else do
          frameNow <- readIORef (tcRenderFrameRef tc)
          UplBakeGate since lastDefer fireFrame defers fires <- readIORef uplGateBakeRef
          let since' = if since <= 0 || now - lastDefer > uplGateBakeStreakSecs then now else since
          if frameNow == fireFrame
            then pure (take room xs)
            else if now - since' >= uplGateBakeBoundSecs
              then do
                writeIORef uplGateBakeRef $! UplBakeGate 0 now frameNow defers (fires + 1)
                putStrLn $ "[UPLGATE-BAKE] bound fire #" ++ show (fires + 1) ++ " f=" ++ show frameNow
                        ++ " waitedS=" ++ show (now - since') ++ " pendMB=" ++ show (bytes `div` 1048576)
                        ++ " defers=" ++ show defers
                        ++ " sent=" ++ show room ++ " want=" ++ show (length xs) ++ " inflight=" ++ show (heldN + poolN)
                hFlush stdout
                pure (take room xs)
              else do
                writeIORef uplGateBakeRef $! UplBakeGate since' now fireFrame (defers + 1) fires
                when (defers == 0 || (defers + 1) `mod` 1000 == 0) $ do
                  putStrLn $ "[UPLGATE-BAKE] defer #" ++ show (defers + 1) ++ " f=" ++ show frameNow
                          ++ " room=" ++ show room ++ " want=" ++ show (length xs)
                          ++ " pendMB=" ++ show (bytes `div` 1048576)
                  hFlush stdout
                pure (take room xs)

-- | INC-1c: count of engine uploads skipped because the GPU already holds the
-- texture at equal-or-higher resolution. A NORMAL outcome, not an error, which
-- is why it needs its own counter and its own wire code: lumping it in with
-- texUploadRejectRef would make the reject rate look catastrophic and invite
-- someone to "fix" the healthy path.
--
-- THIS COUNTER EXISTS BECAUSE THE RATE WAS UNKNOWN. texture_manager.cpp carries
-- a "~77% of wasted upload slots" figure for this class; it is an in-source
-- comment, never an observation, and it was quoted onward (by me) as though it
-- were one. First actual measurement, 2026-07-26 on BoxName: ZERO firings over 5250
-- decodes across both arms of the Inc-1 A/B. So on this venue the class is inert
-- and the handler below is correct-but-unexercised. Rate elsewhere (NVIDIA rig,
-- progressive-refinement paths, re-fit) remains unmeasured -- this counter is how
-- it gets measured. Do not re-quote 77% without a counter behind it.
{-# NOINLINE texResSkipRef #-}
texResSkipRef :: IORef Int
texResSkipRef = unsafePerformIO (newIORef 0)

-- ---------------------------------------------------------------------------
-- Storm-war C: decode ATTRIBUTION (who is asking for all these decodes?)
-- ---------------------------------------------------------------------------
-- The engine counts decodes; nothing counted CALLERS. So a cold-load that ran
-- ~8000 decodes for a ~2272-texture working set had ~83% of its decode volume
-- unattributed, and every eviction/gauge argument built on it was arithmetic on
-- an unknown. These four counters close the identity:
--
--     fetchDecodes + refitDecodes + otherDecodes == totalDecodes   (exact,
--     otherDecodes is DERIVED, so it names the residue instead of hiding it)
--
-- 'refitReads' is the re-fit pass's disk re-read count, which is NOT the same
-- as refitDecodes (a read can be dropped by the sufficiency check or the
-- non-NVIDIA gate before any decode) -- the eviction gauge needs the read side,
-- the CPU-cost argument needs the decode side, and conflating them is how the
-- 83% went unnoticed.
--
-- ⚠ INSTRUMENT DEFECT, FOUND AND FIXED 2026-08-03 (born blind; never emitted a
-- quoted number, so the backward sweep is empty -- no banked verdict cites
-- [TEX-PATHATTR]). AS FIRST WRITTEN, BOTH the total and the fetch attribution were
-- bumped ONLY on the SYNCHRONOUS route (noteDecodeTotal lives at the head of
-- 'engineDecodeAndUploadJ2C'; the fetch bump lived in 'syncEngineDecode'). But the
-- INC-2c async pool is DEFAULT-ON, and an ACCEPTED submit never touches
-- 'engineDecodeAndUploadJ2C' at all -- the decode happens on an engine pool worker
-- and returns through the completion channel. So the gauge saw only the sync
-- RESIDUE: the pool-rejection fall-through plus re-fit. The identity still balanced
-- (other == 0 by construction, which is exactly why it looked healthy) -- it simply
-- balanced over a few percent of the population. A denominator that is silently a
-- subset is worse than no denominator: it reads as a measurement.
--
-- BIAS DIRECTION: strictly DOWNWARD on total and on fetch, and the miss is
-- LARGEST exactly when the pool is healthy -- i.e. the post-stormfix regime this
-- gauge was built to price. Post-fix the accepted-async branch bumps both, so
-- total covers every engine decode on every route, counted exactly once.
--
-- The three refs are bumped from N decode worker threads concurrently, so all
-- three bumps are atomicModifyIORef' -- a lost update on a plain modifyIORef' is
-- the same class of silent under-count this fix exists to remove.
{-# NOINLINE texDecodeTotalRef #-}
texDecodeTotalRef :: IORef Int
texDecodeTotalRef = unsafePerformIO (newIORef 0)

{-# NOINLINE texDecodeFetchRef #-}
texDecodeFetchRef :: IORef Int
texDecodeFetchRef = unsafePerformIO (newIORef 0)

{-# NOINLINE texDecodeRefitRef #-}
texDecodeRefitRef :: IORef Int
texDecodeRefitRef = unsafePerformIO (newIORef 0)

{-# NOINLINE texRefitReadRef #-}
texRefitReadRef :: IORef Int
texRefitReadRef = unsafePerformIO (newIORef 0)

-- | Bump the total and emit the attribution line every 500 decodes (the same
-- cadence as [TEX-NCHIST] / [TEX-NVJ], so all three can be read side by side).
{-# INLINE noteDecodeTotal #-}
noteDecodeTotal :: IO ()
noteDecodeTotal = do
  n <- atomicModifyIORef' texDecodeTotalRef (\x -> (x + 1, x + 1))
  when (n == 1 || n `mod` 500 == 0) $ do
    f  <- readIORef texDecodeFetchRef
    rf <- readIORef texDecodeRefitRef
    rr <- readIORef texRefitReadRef
    aa <- readIORef j2cAsyncSubmitRef
    ar <- readIORef j2cAsyncRejectRef
    -- fetchAsync/fetchSync decompose the fetch bucket against the INC-2c pool
    -- counters, so a future regression that re-blinds one route shows up as a
    -- disagreement here rather than as a quietly-shrinking denominator.
    putStrLn $ "[TEX-PATHATTR] decodes=" ++ show n
             ++ " fetch=" ++ show f
             ++ " refit=" ++ show rf
             ++ " other=" ++ show (n - f - rf)
             ++ " refitDiskReads=" ++ show rr
             ++ " fetchAsync=" ++ show aa
             ++ " fetchSyncDeclined=" ++ show ar
    hFlush stdout

-- ---------------------------------------------------------------------------
-- INC-2b: the ASYNC completion channel
-- ---------------------------------------------------------------------------
-- The synchronous path does its bookkeeping on the return value of
-- 'engineDecodeAndUploadJ2C'. Async decouples the outcome from the call, so the
-- engine hands back one record per terminal outcome and this is where the SAME
-- four-way table is applied. See the RendererJ2cCompletion block in
-- renderer_c_api.h for the wire layout and the contract.
--
-- WHY THE TABLE IS DUPLICATED RATHER THAN SHARED WITH THE SYNC PATH: the sync
-- path holds the codestream ('j2cData') and the partial-prefix context live on
-- its own stack, and it is a per-texture call inside a decode worker. This runs
-- on the RENDER thread over a batch, with only what the record carries. Forcing
-- one function to serve both would mean passing dummies for the half that does
-- not apply, and a dummy srcLen is exactly the fake-number-in-a-log problem.
-- What MUST NOT drift is the table itself, so it is spelled out identically and
-- both copies name the same contract block.
--
-- ⚠ NOT EXERCISED YET. Nothing calls 'renderer_j2c_submit', so the pool is empty
-- and this drains 0 every frame. Inc-2c makes it live, and must re-test it then.
-- A drain that has only ever returned 0 is not a tested drain.

-- | Max completions applied per frame. Matches the engine's in-flight bound, so
-- a full queue drains in one pass rather than dribbling across frames.
j2cCompletionDrainCap :: Int
j2cCompletionDrainCap = 4096

-- | Wire record size. Must equal @sizeof(RendererJ2cCompletion)@, which the C
-- side pins with a static_assert. If these ever disagree the peeks below read
-- garbage with no link error — the reason the C side asserts every offset.
j2cCompletionRecSize :: Int
j2cCompletionRecSize = 36

-- | Drain and apply every terminal outcome the async decode pool has published.
-- Render thread, once per frame, from 'requestTextures'.
{-# INLINE drainJ2cCompletions #-}
drainJ2cCompletions :: TextureCache -> IO ()
drainJ2cCompletions tc =
  allocaBytes (j2cCompletionDrainCap * j2cCompletionRecSize) $ \buf -> do
    n <- rendererJ2cDrainCompletions buf (fromIntegral j2cCompletionDrainCap)
    when (n > 0) $ mapM_ (applyOne buf) [0 .. fromIntegral n - 1]
  where
    applyOne buf i = do
      let base = buf `plusPtr` (i * j2cCompletionRecSize)
      uuidBS <- BS.packCStringLen (castPtr base, 16)
      rc     <- peekByteOff base 16 :: IO Word8
      dlvl   <- peekByteOff base 20 :: IO Int32
      w      <- peekByteOff base 24 :: IO Word32
      h      <- peekByteOff base 28 :: IO Word32
      srcLen <- peekByteOff base 32 :: IO Word32
      let uuid = LLUUID uuidBS
      atomicModifyIORef' j2cCompletionCountRef (\x -> (x + 1, ()))
      uplGateBakePoolDone uuid   -- [UPLGATE] a bake the pool held is no longer the bake gate's to count
      -- INC-2c: the claim-lifetime test gates BOTH the bookkeeping and the release —
      -- see 'withAsyncClaim' for why a completion that outlived its claim (reaper, or
      -- a TP) must not write residency for a texture that may no longer exist.
      withAsyncClaim tc uuid (applyOutcome uuid rc dlvl w h srcLen)

    applyOutcome :: LLUUID -> Word8 -> Int32 -> Word32 -> Word32 -> Word32 -> IO ()
    applyOutcome uuid rc dlvl w h srcLen =
      case rc of
        1 -> do
          -- Full success. Identical to the sync path's rc==1 arm.
          recordDecodedDiscard tc uuid (fromIntegral dlvl)
          noteUploadSuccess tc uuid
          nD <- atomicModifyIORef' (tcDecoded tc) (\x -> (x+1, x+1))
          when (nD <= 3) $ do
            putStrLn $ "[TEX ENG-ASYNC #" ++ show nD ++ "] " ++ uuidToString uuid
                     ++ " " ++ show w ++ "x" ++ show h ++ " (engine pool)"
            hFlush stdout
        3 -> do
          -- Resolution-skip: NORMAL. Clear retry state ONLY. Calling
          -- recordDecodedDiscard here would overwrite the resident level with a
          -- level that was never uploaded — see the RENDERER_TEXUP_ block.
          noteUploadSuccess tc uuid
          nS <- atomicModifyIORef' texResSkipRef (\x -> (x+1, x+1))
          when (nS <= 3 || nS `mod` 500 == 0) $ do
            putStrLn $ "[TEX-RESSKIP #" ++ show nS ++ "] " ++ uuidToString uuid
                     ++ " " ++ show w ++ "x" ++ show h
                     ++ " already resident at >= this res (normal; async)"
            hFlush stdout
        2 -> do
          -- Backpressure at the engine's upload gate, discovered on a worker.
          -- NO markFailed and NO success bookkeeping: the retry machinery must
          -- still see this texture as not-uploaded so it comes back.
          nR <- atomicModifyIORef' texUploadRejectRef (\x -> (x+1, x+1))
          holdS <- noteBackpressure uuid   -- [UPLREJECT-HOLD]
          refusedAgain tc uuid
          when (nR <= 5 || nR `mod` 100 == 0) $ do
            putStrLn $ "[TEX-UPLREJECT #" ++ show nR ++ "] " ++ uuidToString uuid
                     ++ " engine backpressure (async, backlog/cooldown) — will retry" ++ holdS
            hFlush stdout
        _ ->
          -- 0 = decode failed. srcLen is echoed from the submit precisely so this
          -- path has a real prefix length; the codestream itself is long gone.
          noteDecodeFailure tc uuid (fromIntegral srcLen)

-- | The cached file didn't decode. Delete it at the first failure, so the retry gets the texture from the server instead of
-- the same bytes in this session and in every later one. A texture that is broken on the server too is saved again by that
-- one extra download and stays. Not in a replay: its bytes don't come back. On its own thread, because the caller is the
-- render thread. A retry that comes before the delete is done fails once more, and the next one asks the server.
dropUndecodable :: TextureCache -> LLUUID -> IO ()
dropUndecodable tc uuid = do
  attempts <- atomically $ Map.findWithDefault 0 uuid <$> readTVar (tcAttempts tc)
  replayActive <- NetReplay.isReplayActive
  when (attempts <= 1 && not replayActive) $ do
    _ <- forkIO $ do
      _ <- (try (SF.remove (texDiskCachePath tc uuid)) :: IO (Either SomeException ()))
      pure ()
    pure ()

-- | Terminal-failure policy for a J2C that would not decode. Factored out so the
-- engine path and the Haskell control arm cannot drift: this is the ONLY code
-- that reaches markFailed / prefixFailFallback, and markFailed is the only writer
-- of the retry state that terminates a request. Without it an undecodable texture
-- is re-published every asset-collect pass, hits the local disk cache with no
-- network throttle, fails again, and loops at pump rate forever -- invisibly.
{-# INLINE noteDecodeFailure #-}
noteDecodeFailure :: TextureCache -> LLUUID -> Int -> IO ()
noteDecodeFailure tc uuid srcLen = do
  -- Ranged fetch (Phase A): a PARTIAL prefix that fails to decode is NOT a hard
  -- failure -- degrade to a full refetch instead of marking the texture dead.
  isPartial <- Map.member uuid <$> readIORef (tcPartialRef tc)
  if isPartial
    then prefixFailFallback tc uuid srcLen
    else do
      markFailed tc uuid "J2K decode failed"
      dropUndecodable tc uuid
      n <- atomicModifyIORef' (tcFailed tc) (\x -> (x+1, x+1))
      when (n <= 5) $ do
        putStrLn $ "[TEX FAIL #" ++ show n ++ "] " ++ uuidToString uuid
                 ++ " J2K decode failed (" ++ show srcLen ++ " bytes)"
        hFlush stdout

-- ---------------------------------------------------------------------------
-- INC-1 LIVENESS WITNESS (off-heap arc, 2026-07-26)
-- ---------------------------------------------------------------------------
-- Inc-1(b-sync) routes J2C decode into the engine so that OpenJPEG.hs's
-- `mallocBytes (pixCount*4)` + `trackOffHeap` — the largest finalizer-dependent
-- off-heap allocation in the viewer — stops running on the texture path. The
-- A/B therefore needs to answer "did the gate actually flip?" independently of
-- any timing number.
--
-- WHY NOT `offHeapRgbaMB`. That column cannot answer it. OpenJPEG.hs's
-- allocation site has FOUR consumers and SculptCache.hs:156 is live and
-- unportable (generateSculptMesh reads R,G,B per grid sample in Haskell), so
-- the column falls to sculpt-scale rather than to zero. It is a MAGNITUDE
-- signal, not a liveness signal.
--
-- WHY A PAIR, NOT A COUNTER. A single "haskell decodes" counter proves liveness
-- only by ABSENCE — "no line printed" is indistinguishable from a broken print,
-- a mis-set env var, or a build that never got deployed. This project has been
-- burned by exactly that (banked: prove configuration against a POSITIVE
-- control, never an absence; and an A/B null needs a positive control
-- separating "no effect" from "the branch never ran"). So both paths are
-- counted and BOTH numbers are printed on the same line:
--
--   control arm    haskell>0  engine=0
--   treatment arm  haskell=0  engine>0     <- the flip took
--   broken run     no line at all          <- distinguishable from either
--
-- The line is emitted from whichever path is live, so it appears in both arms.
-- Cheap by construction: two IORef bumps per decode, printing 1-in-250.
{-# NOINLINE hsDecodeCountRef #-}
hsDecodeCountRef :: IORef Int
hsDecodeCountRef = unsafePerformIO (newIORef 0)

{-# NOINLINE engineDecodeCountRef #-}
engineDecodeCountRef :: IORef Int
engineDecodeCountRef = unsafePerformIO (newIORef 0)

-- | Record which decoder served a texture. True = engine (C++ OpenJPEG),
-- False = the in-process Haskell OpenJPEG path Inc-1 retires.
-- retryPending = Map.size tcAttempts, the count of textures still carrying retry
-- state. It rides this line because it prices a LIVE MASTER DEFECT for free:
-- today a resolution-skip returns 0, so the caller skips ALL success bookkeeping
-- including noteUploadSuccess, so retry state never clears and the texture is
-- re-requested forever -- each cycle re-decoding on both paths. Inc-1c clears
-- retry state on code 3, so the treatment arm's retryPending should fall well
-- below the control arm's. Computed INSIDE the print guard, so the Map.size is
-- paid 1-in-250, not per decode.
{-# INLINE noteDecodePath #-}
noteDecodePath :: TextureCache -> Bool -> IO ()
noteDecodePath tc viaEngine = do
  if viaEngine
    then atomicModifyIORef' engineDecodeCountRef (\x -> (x + 1, ()))
    else atomicModifyIORef' hsDecodeCountRef     (\x -> (x + 1, ()))
  hs  <- readIORef hsDecodeCountRef
  eng <- readIORef engineDecodeCountRef
  let tot = hs + eng
  when (tot <= 3 || tot `mod` 250 == 0) $ do
    retryPending <- Map.size <$> readTVarIO (tcAttempts tc)
    putStrLn $ "[INC1-DECODEPATH] haskell=" ++ show hs ++ " engine=" ++ show eng
            ++ " retryPending=" ++ show retryPending
            ++ " (Inc-1 witness: treatment arm MUST hold haskell=0)"
    hFlush stdout

-- | CPU decode path: OpenJPEG decode (the original in-process Haskell path), used
-- when the engine route is opted out (OPENGIRL_ENGINE_J2C=0).
{-# INLINE cpuDecodeAndUploadJ2K #-}
cpuDecodeAndUploadJ2K :: TextureCache -> LLUUID -> BS.ByteString -> Int -> Float -> Word8 -> IO ()
cpuDecodeAndUploadJ2K tc uuid j2cData discardLvl distSqF allowDowngrade = do
      noteDecodePath tc False  -- INC-1 witness: this is the path Inc-1 retires
      mResult <- decodeJ2KDiscard discardLvl j2cData
      case mResult of
        -- INC-1c: shared with the engine path so the two arms cannot drift.
        Nothing -> noteDecodeFailure tc uuid (BS.length j2cData)
        Just (w, h, rgbaFP) -> do
          -- Queue for GPU upload using the renderer's texture pipeline.
          -- malloc a C copy of the pixel data, pass to engine, then free.
          -- The engine's queueUpload does a synchronous memcpy into a staging buffer.
          let pixelBytes = w * h * 4
              uuidBS = uuidBytes uuid
          -- Slot 3: read current distSq snapshot. Cold-load / unknown UUID → 0.0
          -- = highest priority (per dispatch). Engine partial_sorts queue by distSq
          -- each frame and drains nearest-first, so the user perceives the room
          -- they just teleported into rendering ahead of the rest of the sim.
          let distSq = realToFrac distSqF :: CFloat
          -- Session-37 axis-2: lookup in-frustum membership at upload time.
          -- Drives the engine's per-frame texUploads* {queued,completed} ×
          -- {in,out}-Frustum counters surfaced via FrameStats_C.
          inFrustumSet <- readIORef (tcInFrustumRef tc)
          let inFrustumByte = if Set.member uuid inFrustumSet then 1 else 0 :: Word8
          stablePtr <- mallocBytes pixelBytes
          withForeignPtr rgbaFP $ \srcPtr ->
            copyBytes stablePtr srcPtr pixelBytes
          rc <- BS.useAsCString uuidBS $ \uuidPtr ->
            rendererQueueTextureUpload
              (castPtr uuidPtr)      -- uuid[16]
              (castPtr stablePtr)    -- pixel data (malloc'd copy)
              (fromIntegral w)       -- width
              (fromIntegral h)       -- height
              4                      -- components (RGBA)
              (fromIntegral discardLvl) -- discard level (reduced-resolution decode)
              distSq                 -- camera-relative squared distance (Slot 3)
              inFrustumByte          -- session-37 axis-2 in-frustum flag
              allowDowngrade         -- RE-FIT: 0 normal, 1 re-fit (downgrade-only bucket)
          free stablePtr
          if rc /= 1
            then do
              -- WHITE-BODIES FIX 2 (2026-07-17): the engine REJECTED the queue
              -- (512MB backlog cap / res-skip / cooldown → returns 0). The GPU
              -- path (engineDecodeAndUploadJ2C :1901) already checks rc; this
              -- path recorded SUCCESS regardless, poisoning residency
              -- bookkeeping (recordDecodedDiscard/noteUploadSuccess/tcDecoded
              -- claimed content resident that never landed → white bodies).
              -- Skip ALL success bookkeeping + the [TEX OK] print; the retry/
              -- re-request machinery sees the texture as still-not-uploaded.
              nR <- atomicModifyIORef' texUploadRejectRef (\x -> (x+1, x+1))
              holdS <- noteBackpressure uuid   -- [UPLREJECT-HOLD]
              when (nR <= 5 || nR `mod` 100 == 0) $ do
                putStrLn $ "[TEX-UPLREJECT #" ++ show nR ++ "] " ++ uuidToString uuid
                         ++ " " ++ show w ++ "x" ++ show h
                         ++ " engine rejected queued upload (backlog/res-skip/cooldown)" ++ holdS
                hFlush stdout
            else do
              -- C1 (cache-lineage migration): CEUploaded + tcDimensions writes DELETED
              -- (engine owns RESOLVED + dims). Claim released by the worker's `finally`.
              recordDecodedDiscard tc uuid discardLvl  -- RE-FIT: track resident discard
              noteUploadSuccess tc uuid                -- C4-fix: clear retry state on recovery
              n <- atomicModifyIORef' (tcDecoded tc) (\x -> (x+1, x+1))
              let uuidStr = uuidToString uuid
              -- Sample first non-zero alpha pixel to verify alpha channel
              alphaInfo <- withForeignPtr rgbaFP $ \srcPtr -> do
                let checkAlpha i
                      | i >= min 100 (w * h) = pure "all-zero"
                      | otherwise = do
                          a <- peekByteOff srcPtr (i * 4 + 3) :: IO Word8
                          if a > 0 && a < 255
                            then pure $ "has-alpha(px" ++ show i ++ "=" ++ show a ++ ")"
                            else if a > 0
                              then pure $ "opaque(px" ++ show i ++ "=" ++ show a ++ ")"
                              else checkAlpha (i + 1)
                checkAlpha 0
              when (n <= 3 || take 8 uuidStr == "a5851ebe") $ do
                putStrLn $ "[TEX OK #" ++ show n ++ "] " ++ uuidStr
                         ++ " " ++ show w ++ "x" ++ show h
                         ++ " " ++ alphaInfo
                hFlush stdout

-- ---------------------------------------------------------------------------
-- RE-FIT pass (Increment 3) — shrink already-resident, too-sharp textures.
-- ---------------------------------------------------------------------------

-- | Re-read a resident texture's raw J2C from the LOCAL disk cache (saved on the
-- original fetch). Returns Nothing if absent/corrupt — re-fit then skips that uuid.
-- Strictly local: no HTTP re-download (re-fit must not add network work).
readRefitJ2C :: TextureCache -> LLUUID -> IO (Maybe BS.ByteString)
readRefitJ2C tc uuid = do
  atomicModifyIORef' texRefitReadRef (\x -> (x + 1, ()))  -- storm-war C: re-fit disk re-read count
  let path = texDiskCachePath tc uuid
  onDisk <- SF.doesFileExist path  -- [FRZFIX L0]
  if not onDisk
    then pure Nothing
    else do
      r <- try (readFileOffHeap path) :: IO (Either SomeException BS.ByteString)
      pure $ case r of
        Right bs | BS.length bs >= 16 -> Just bs
        _                             -> Nothing

-- | Decode + queue one re-fit. NVIDIA only (the re-fit vendor gate): the engine's
-- J2C decoder (OpenJPEG, CPU) re-decodes at the target discard → RGBA → queueUpload. The
-- 'allowDowngrade' byte picks the route: 1 = DEMOTE (the engine's OOM-safe
-- downgrade bucket, escapes the 90% upload latch), 0 = SHARPEN (the NORMAL
-- nearest-first upload path, correctly subject to the admission latch).
-- Deliberately does NOT fall back to the CPU path: 'cpuDecodeAndUploadJ2K' markFails
-- on decode error, which for an ALREADY-RESIDENT texture would flip its entry to
-- CEFailed and trigger a spurious re-request (a regression). On a non-NVIDIA box
-- re-fit is a no-op (False); the decode-time adaptive path still applies there.
-- [SELFTEX-ANYCARD] One exception on such a box: a SHARPEN of an own-avatar texture ('selfAnyCardSetRef').
-- Both routes land in 'engineDecodeAndUploadJ2C', which records the new discard
-- into tcDecodedDiscardRef on success (sharpen LOWERS the recorded level, so the
-- decode-path sticky clamp stays honest).
refitDecodeAndUpload :: TextureCache -> LLUUID -> BS.ByteString -> Int -> Float -> Word8 -> IO Bool
refitDecodeAndUpload tc uuid j2cData targetDiscard distSqF allowDowngrade =
  (== 1) <$> refitDecodeAndUploadRc tc uuid j2cData targetDiscard distSqF allowDowngrade

-- | The same with the engine's answer (RENDERER_TEXUP_*; 0 when the vendor gate says no): the worker tells "not now" (2)
-- from a failure for the own avatar's requests.
refitDecodeAndUploadRc :: TextureCache -> LLUUID -> BS.ByteString -> Int -> Float -> Word8 -> IO Word8
refitDecodeAndUploadRc tc uuid j2cData targetDiscard distSqF allowDowngrade = do
  -- INC-1c: gated on the re-fit vendor gate (tcRefitVendorGate; was tcNvjAvailable
  -- until NVJ-DELETE r2), NOT on tcEngineJ2cAvailable, and that separation is
  -- deliberate. Re-fit is a different feature from decode routing; flipping it on
  -- here would silently enable the sharpen/demote pass on non-NVIDIA hardware for
  -- the first time -- a user-visible rendering change riding a memory fix, with its
  -- own byte-uncapped downgrade bucket. If re-fit on non-NVIDIA is ever wanted it
  -- gets its own increment and its own gate.
  --
  -- (== 1): only a real upload counts. Codes 2 and 3 mean nothing was uploaded,
  -- and 0 must NOT reach noteDecodeFailure here -- the texture is ALREADY
  -- RESIDENT, so marking it failed would flip it to CEFailed and trigger a
  -- spurious re-request. That is the regression the comment above guards.
  gate <- readIORef (tcRefitVendorGate tc)
  own  <- if gate then pure False else isSelfAnyCardJob uuid allowDowngrade
  if gate || own
    then do
      atomicModifyIORef' texDecodeRefitRef (\x -> (x + 1, ()))  -- storm-war C: RE-FIT attribution
      engineDecodeAndUploadJ2C tc uuid j2cData targetDiscard distSqF allowDowngrade
    else pure 0

-- | Enqueue a batch of refit jobs onto the STM 'tcRefitQueue' (t3 async, 2026-07-04).
-- STRICTNESS-CRITICAL (CLAUDE.md forkIO / lazy-SceneObject ban): each tuple element is
-- forced to WHNF (and the uuid's backing ByteString forced) HERE, on the render thread,
-- BEFORE the list crosses to a worker — so no render-thread thunk (over the distMap /
-- sizeMap / decoded maps the candidates were derived from) is ever evaluated on a worker.
-- target / distSqF come from plain Int / Float maps, not SceneObject fields, but forcing
-- them keeps the crossing byte-flat regardless (the exact class the ban targets).
enqueueRefitJobs :: TextureCache -> [(LLUUID, Int, Float, Word8, Int)] -> IO ()
enqueueRefitJobs tc jobs = do
  forceRefitJobs jobs
  markRefitJobsInFlight jobs
  atomically $ QF.appendQueue (tcRefitQueue tc) jobs

-- | Force every element strict on THIS (render) thread; mapM_ traverses the whole spine.
-- Shared by 'enqueueRefitJobs' and 'enqueueRefitDemoteJobs', so both lanes cross the SAME
-- strict payload to the worker pool (the sole-forcer claim above).
forceRefitJobs :: [RefitJob] -> IO ()
forceRefitJobs jobs =
  mapM_ (\(u, t, d, ad, g) ->
           uuidBytes u `seq` t `seq` d `seq` ad `seq` g `seq` pure ()) jobs

-- | Duplicate-suppression (t3 settling fix): mark each uuid in-flight BEFORE it becomes
-- visible to a worker, so the next candidate scan won't re-enqueue a uuid already queued.
-- The worker removes it on its (finally-guarded) exit; a G4 take-back removes it after its
-- hs-render run. Only reached under refitAsyncEnabled (the sole callers are the async
-- branches), so the ASYNC=0 path never touches the set.
markRefitJobsInFlight :: [RefitJob] -> IO ()
markRefitJobsInFlight jobs =
  atomicModifyIORef' refitInFlightRef
    (\s -> (foldl' (\acc (u,_,_,_,_) -> Set.insert u acc) s jobs, ()))

-- | [REFIT-DEMOTE]: enqueue demote jobs onto the demote lane (G1), stamped with enqueue time
-- and render frame (G4 + latency). Same forcing and in-flight marking as 'enqueueRefitJobs'.
enqueueRefitDemoteJobs :: Int -> [RefitJob] -> IO ()
enqueueRefitDemoteJobs frame jobs = do
  forceRefitJobs jobs
  markRefitJobsInFlight jobs
  now <- getMonotonicTimeNSec
  -- Each entry forced HERE (its strict fields force key, job, time, frame); demoteEnqueue
  -- forces the spine. Workers only ever match evaluated cells (Envy READ, sole-forcer).
  let es = [ RDQ.DemoteEntry u j now frame | j@(u, _, _, _, _) <- jobs ]
  mapM_ (\e -> e `seq` pure ()) es
  atomically $ RDQ.demoteEnqueue refitDemoteQ es
  atomicModifyIORef' refitDemoteStatsRef (\s -> (s { dsEnq = dsEnq s + length jobs }, ()))

-- | Dedicated refit-decode worker (t3 async, 2026-07-04): a trimmed 'texFetchWorker' with
-- NO HTTP — the J2C is already on local disk (re-fit never re-downloads). Drains the STM
-- 'tcRefitQueue' (strict (uuid,target,distSqF,allowDowngrade,gen) jobs the render-thread
-- refit pass enqueues), honours the SAME pending-upload throttle as the fetch workers, then
-- BEFORE decoding runs the two async guards (generation + staleness §3c) and, for the
-- sharpen route, the ranged-prefix insufficiency dance. 'try' per iteration so a thrown
-- GPU / FFI exception NEVER kills the worker (the pool must not die silently) — inv#8.
--
-- forkIO SAFETY (CLAUDE.md ban): the job tuple carries ONLY strict primitives + the
-- ByteString-backed uuid (forced at enqueue by 'enqueueRefitJobs'); the worker touches ZERO
-- SceneObject fields — only readRefitJ2C(uuid) (disk), the FFI(bytes), tcInFrustumRef,
-- tcPartialRef, tcDecodedDiscardRef, tcGeneration, and the atomic counters. Candidate
-- SELECTION (which reads SceneObject-derived maps) stays entirely on the render thread.
refitWorker :: TextureCache -> IO ()
refitWorker tc = forever $ do
  _ <- (try runOne :: IO (Either SomeException ()))
  pure ()
 where
  runOne = do
    -- Same backpressure as texFetchWorker (inv#6): pause before pulling when the engine
    -- pending-upload backlog is high, so refit decodes can't outrun the upload drain (and
    -- so refit yields to the fetch workers under cold-load). Track the high-water for the
    -- [EVICTPROF2] OOM guard (must stay under the 128 throttle).
    pend <- rendererGetPendingTextureUploadCount
    atomicModifyIORef' refitPendHighRef (\h -> (max h (fromIntegral pend), ()))
    -- [REFIT-DEMOTE] G1: the demote lane is popped first, and above the 128 throttle a worker
    -- may still take a demote (it frees bytes; at most refitBatch are in flight, G2) but never
    -- a sharpen / self-bake job. Flag off: the demote lane is always empty and the throttle
    -- sleeps before any pop, as before.
    let pendHigh = pend > 128
    if pendHigh && not refitDemoteAsyncEnabled
      then threadDelay 8000   -- ~8ms; the upload drain runs once per render frame
      else mask $ \restore -> do
        -- Masked from the pop to the 'finally': a popped job always reaches its exit path
        -- (the blocking pop itself stays interruptible).
        mj <- atomically (RDQ.popRefitJob refitDemoteQ (tcRefitQueue tc) pendHigh)
        case mj of
          Nothing -> restore (threadDelay 8000)   -- pendHigh and no demote queued
          Just (Right job@(uuid, _, _, _, _)) ->
            -- DUPLICATE-SUPPRESSION removal (t3 settling fix): drop the uuid from the
            -- in-flight set on EVERY exit path — success, staleSkip, genDrop, fail, OR a
            -- thrown FFI/GPU exception — so it can never leak into the set and block its own
            -- re-selection forever. 'finally' makes it exception-safe (inv#8: the pool's
            -- outer 'try' still catches, but the set is already cleaned by then).
            () <$ (restore (processJob job)
              `finally` atomicModifyIORef' refitInFlightRef (\s -> (Set.delete uuid s, ())))
          Just (Left e) -> do
            -- [REFIT-DEMOTE] FIX 1: the same finally also drops the job from the lane's
            -- started count, on every exit (success, staleSkip, genDrop, disk miss, reject,
            -- exception). Queued jobs leave the count by leaving the queue (pop, TP clear, G4).
            let job@(uuid, _, _, _, _) = RDQ.deJob e
            ok <- restore (processJob job)
                    `finally` (atomicModifyIORef' refitInFlightRef (\s -> (Set.delete uuid s, ()))
                               >> atomically (RDQ.demoteFinish refitDemoteQ uuid))
            when ok $ noteDemoteLatency tc e
  -- Process ONE consumed refit job. Split out so the in-flight removal above wraps the
  -- WHOLE body in 'finally'. On every non-success exit that could otherwise re-select the
  -- same uuid next cooldown window (disk miss, ranged-prefix refetch, admission-latch
  -- reject), 'noteRefitFail' bumps refitRej AND extends the shared cooldown — the failure
  -- feedback that restores steady-state settling (staleSkip/genDrop are legitimate moots,
  -- NOT fails, so they don't extend the cooldown).
  -- Returns True only when the re-decode was queued for upload ([REFIT-DEMOTE] latency).
  processJob (uuid, target, distSqF, allowDowngrade, jobGen) = do
    let jobFailed = noteRefitFail tc uuid >> noteSelfAnyCard tc uuid allowDowngrade RDQ.SelfFailed
    -- (b) generation guard (§3c): a TP cache-clear (clearTextureCache) bumps tcGeneration;
    -- a job minted before it now targets an evicted texture → drop (re-uploading a dead
    -- texture is strictly worse thrash). Mirrors the fetch worker's curGen /= spawnGen check.
    curGen <- readIORef (tcGeneration tc)
    if curGen /= jobGen
      then atomicModifyIORef' refitGenDropRef (\x -> (x + 1, ())) >> pure False
      else do
        -- (a) staleness re-check (§3c) against the LIVE resident discard: another decode may
        -- have moved this uuid past the job's target while it sat in the queue. sharpen
        -- (allowDowngrade 0): moot once target is no longer SHARPER than resident
        -- (target >= cur). demote (1): moot once target no longer SHRINKS (target <= cur).
        -- Missing key = evicted = moot. The cooldown remains the real anti-thrash guard;
        -- this only catches curDiscard drift, not target drift (can't be cheaply recomputed).
        decoded <- readIORef (tcDecodedDiscardRef tc)
        let stale = case Map.lookup uuid decoded of
              Just cur | allowDowngrade == 1 -> target <= cur
                       | otherwise           -> target >= cur
              Nothing                        -> True
        if stale
          then atomicModifyIORef' refitStaleSkipRef (\x -> (x + 1, ())) >> pure False
          else do
            mJ2C <- readRefitJ2C tc uuid
            case mJ2C of
              Nothing  -> jobFailed >> pure False   -- disk miss / corrupt: fail-cooldown + rej
              Just j2c -> do
                -- Ranged-prefix insufficiency (sharpen route only; DEAD by default, live
                -- under OPENGIRL_TEX_PREFIX_KB): if this uuid is a PARTIAL disk prefix that
                -- can't deliver the target discard, schedule a FULL refetch instead of
                -- decoding bytes that aren't there. Self-baked textures are full-fetched
                -- (never in tcPartialRef) so this is a natural no-op for the selfbake jobs
                -- sharing allowDowngrade=0 (byte-equivalent to the sync selfbake bypass).
                proceed <-
                  if allowDowngrade == 0
                    then do
                      partials <- readIORef (tcPartialRef tc)
                      let insufficient = Map.member uuid partials
                            && (case parseJ2CDims j2c of
                                  Just (w, h) ->
                                    target < calcDiscardForBytes w h (BS.length j2c)
                                  Nothing -> True)
                      if insufficient
                        then scheduleRefineRefetch tc uuid >> jobFailed >> pure False
                        else pure True
                    else pure True
                if not proceed then pure False else do
                  rc <- refitDecodeAndUploadRc tc uuid j2c target distSqF allowDowngrade
                  -- On success the atomic completions (recordDecodedDiscard, noteUploadSuccess,
                  -- tcDecoded) already landed INSIDE engineDecodeAndUploadJ2C — do NOT
                  -- double-write them here (inv#7, scout hazard #1). Only the cumulative
                  -- side-counters remain: refitDone (verify) + the SAME per-side cumulative
                  -- the sync path bumped (demote → refitCountRef; sharpen → sharpenCountRef;
                  -- selfbake → neither). On FAIL (admission-latch reject) → noteRefitFail.
                  if rc == 1
                    then do
                      atomicModifyIORef' refitDoneRef (\x -> (x + 1, ()))
                      noteSelfAnyCard tc uuid allowDowngrade RDQ.SelfSharp
                      if allowDowngrade == 1
                        then bumpRefitCount 1
                        else do
                          selfSet <- readIORef selfBakedTexRef
                          unless (Set.member uuid selfSet) $
                            atomicModifyIORef' sharpenCountRef (\x -> (x + 1, ()))
                      pure True
                    else do                        -- admission-latch reject: fail-cooldown + rej
                      noteRefitFail tc uuid
                      noteSelfAnyCard tc uuid allowDowngrade (RDQ.selfAnswer rc)
                      pure False
  -- (The STM pop is 'RDQ.popRefitJob': the demote lane first, then this shared queue; it
  -- blocks at zero CPU when both are empty — texFetchWorker's pullNext idiom.)

-- | RE-FIT pass: under sustained VRAM pressure, shrink already-resident textures
-- that are SHARPER than current pressure wants down to the pressure target, in
-- place (small replaces big → net VRAM drop once the old frees). Self EXEMPT.
-- Render-thread only (NO forkIO — called from the eviction loop). A no-op when
-- disabled (caller gates) or no candidates.
--
-- Demote candidate = a resident texture whose tracked discard < computeDiscardLevel
-- for its current distance + pressure (bigger than pressure wants), with a KNOWN
-- distance (in the per-frame distMap → skips unknown/self-foreground), not self,
-- not in per-uuid cooldown. Batch is sharpest-first (biggest VRAM win) and tiny
-- (refitBatch, matched to the engine drain budget). Each attempted uuid is
-- cooldown-stamped UP FRONT (success or fail) so a perpetually-failing texture
-- can't spin the pass. Returns the number actually re-fit (demoted + sharpened).
--
-- SHARPEN side (2026-06-09, the missing up-ratchet): the mirror pass. When VRAM
-- sits BELOW the sticky release (vramFast < 0.72 — see 'sharpenPassEligible'),
-- resident textures COARSER than their screen-space target re-decode sharper,
-- nearest-first, through the NORMAL upload route (allowDowngrade=0). Demote
-- candidates are built only when 'demoteEligible' (the caller's lagged
-- vramP > 0.80 fire gate), so the 0.72-0.80 band stays a dead zone — hysteresis,
-- the two sides never fight. Shared per-uuid cooldown stamps damp any residual
-- demote↔sharpen thrash across passes.
-- [EVICTPROF2] sub-timers (2026-07-04, 30fps rung 1): the caller passes 'epNow' (a QPC
-- read that returns 0 when OPENGIRL_EVICT_PROFILE2 is off) so this pass can measure its
-- two inner spans WITHOUT importing the profiler gate (module-dependency direction):
--   t2 = candidate prep (engResolutionMaxMap bulk FFI + decoded-map scans + sortOn)
--   t3 = the decode/upload foldM (disk read + engine OpenJPEG decode + queueUpload)
-- Returns ((nDemote,nSharpen,nSelfBake), t2Ticks, t3Ticks) — counts SPLIT per side
-- (2026-07-04 design §5: an A/B null must name its blocker) + raw QPC tick deltas
-- (0 when the flag is off); the caller converts via the shared QPC frequency.
{-# INLINE runTextureRefitPass #-}
-- | [BLURFIX] (lane B 2026-10-01, owner bug: a vendor board stuck at the 64 px TEX-FLOOR copy; memo
-- P/_LANEB_BLURFIX_2026-10-01.md). The engine governor drops mips on its own (floor copy, off/in-frustum tiers,
-- compaction); 'tcDecodedDiscardRef' only ever learned the level a texture was DECODED at, so the refit pass
-- (nativeDim = engineCurrentMax * 2^curDiscard, legacy and kernel alike) read a 1024 floored to 64 as native 64,
-- "already sharp" -- never a sharpen candidate. Drain the engine's resident-discard events (render order, validated
-- against the current handle) into the map before the pass reads it. Render thread only. Opt-out OPENGIRL_BLURFIX=0
-- (the engine then returns no events).
--
-- OFF-FRUSTUM PARKING: a COARSER engine level is applied only once the texture is in the frustum (tcInFrustumRef).
-- The governor floors off-frustum textures on purpose to make room; applying that level at once would make them sharpen
-- candidates while still off-frustum (a sharpen <-> floor loop and VRAM growth). An equal or SHARPER level (an upload
-- landing) is applied at once. Parked levels live in 'blurPendingRef' (render thread; cleared on TP), latest wins;
-- only textures the refit map knows as resident are applied.
drainEngineDiscardEvents :: TextureCache -> IO ()
drainEngineDiscardEvents tc = when texRefitEnabled $ do
  evs <- allocaBytes (blurDrainCap * 16) $ \pu -> allocaBytes blurDrainCap $ \pl -> do
    let loop acc = do
          n <- fromIntegral <$> rendererDrainTextureDiscardEvents pu pl (fromIntegral blurDrainCap)
          if n <= 0 then pure acc else do
            batch <- mapM (\i -> do
                       bs  <- BS.packCStringLen (castPtr (pu `plusPtr` (i * 16)), 16)
                       lvl <- peekByteOff pl i :: IO Word8
                       pure (LLUUID bs, fromIntegral lvl :: Int)) [0 .. n - 1]
            let acc' = acc ++ batch
            if n >= blurDrainCap then loop acc' else pure acc'
    loop []
  pend0 <- readIORef blurPendingRef
  unless (null evs && Map.null pend0) $ do
    inFr <- readIORef (tcInFrustumRef tc)
    dec0 <- readIORef (tcDecodedDiscardRef tc)
    let pend1 = foldl' (\p (u, l) -> Map.insert u l p) pend0 evs     -- render order: the latest level wins
        known = Map.filterWithKey (\u _ -> Map.member u dec0) pend1   -- resident per the refit map
        ready = Map.filterWithKey (\u l -> Set.member u inFr || l <= Map.findWithDefault l u dec0) known
    unless (Map.null ready) $
      atomicModifyIORef' (tcDecodedDiscardRef tc) (\m -> (Map.union ready m, ()))
    writeIORef blurPendingRef (known `Map.difference` ready)
  where blurDrainCap = 1024 :: Int

{-# NOINLINE blurPendingRef #-}
blurPendingRef :: IORef (Map.Map LLUUID Int)
blurPendingRef = unsafePerformIO (newIORef Map.empty)

-- | [BLURFIX] (c): hand the published camera-relative distance map (min over faces; the same map sharpen ranks by) to
-- the engine, so its in-frustum tier and compaction rank by CURRENT distance, not the distance at upload. Only these
-- UUIDs are touched (others keep their last distance). Render thread only. Skipped when OPENGIRL_BLURFIX=0.
-- [ROWI-C2] (lane-SIGNS2 2026-11-08, row i low-res signs): the engine gets the FOLIAGE-REPEAT boosted distance,
-- rawDsq / clamp(maxRepeat,1,32)^2 (the boost the refit/sharpen targets use, :839/:881/:5239), not the raw one,
-- so its tiers agree with the targets (sign S1: raw 204.5 = 14.3 m, boosted 51 = 7.1 m). Engine readers of the
-- pushed value (texture_manager.cpp m_textureDistSq, written only here + the upload hint at :2845/:3236):
-- :4466 governor candidate distSq -> :4538 inTierFloor (1024 inside 8 m, used :4670 + :4812 skipNearFloor),
-- :4537 offTierMax (512 inside 16 m, :4541/:4578/:4589), :4818 stage-3 farthest-first order, :4682/:4833 witness.
-- Haskell's own distMap (setTextureCacheDistMap, the upload hint) stays RAW. Opt-out OPENGIRL_ENGDIST_REPBOOST=0.
{-# INLINE pushTextureDistances #-}
pushTextureDistances :: Map.Map LLUUID Float -> IO ()
pushTextureDistances m0
  | not blurFixEnabled || Map.null m0 = pure ()
  | otherwise = do
      m <- if not engDistRepBoostEnabled then pure m0 else do
             repMap <- engMaxRepeatMap
             let boost u d = let b = max 1.0 (min 32.0 (Map.findWithDefault 0 u repMap)) in d / (b * b)
             pure $! Map.mapWithKey boost m0
      let ks  = Map.keys m
          buf = BS.concat (map uuidBytes ks)
      when (BS.length buf == 16 * length ks) $
        BS.useAsCString buf $ \pu ->
          withArrayLen (map realToFrac (Map.elems m) :: [CFloat]) $ \n pd ->
            rendererUpdateTextureDistances (castPtr pu) pd (fromIntegral n)

{-# NOINLINE engDistRepBoostEnabled #-}
engDistRepBoostEnabled :: Bool
engDistRepBoostEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_ENGDIST_REPBOOST"

{-# NOINLINE blurFixEnabled #-}
blurFixEnabled :: Bool
blurFixEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_BLURFIX"

-- | SELFTEX-RECOVER (lane B, 2026-10-05; beard repro b2 + fix desk 9c5577b5). Two parts,
-- one switch, because the first alone is a regression:
--   F0 the SELF set covers the self ATTACHMENTS' textures again. Since the S6 slim marshal
--      (2026-07-17) only avatar rows and self-HUD prims carry soTextureIDs, so the caller's
--      selfTexUUIDs shrank to bakes + HUD (b2: selfTex=25 next to 60 SELF face textures).
--      The worn mesh body, head and clothing became world textures to this pass: demoted
--      under pressure, and sharpened back only to their screen-space floor. The caller now
--      passes those textures (C-store read over the memoized self-LID closure); with this
--      switch on they join the exempt set (never demoted, as the "self EXEMPT (full
--      quality)" guard below always intended).
--   F2 recovery. The exempt set is excluded from the regular sharpen side, so F0 alone would
--      leave a SELF texture decoded coarse under a VRAM spike stuck forever. The self-baked
--      re-request side (target discard 0, guards only) therefore runs over
--      selfBaked U (SELF minus HUD-pinned) while the regular sharpen gate is open
--      (sharpenOk: vramFast < sharpenHardCeil), so recovery never adds bytes above the
--      ceiling the governor steers to. HUD-pinned textures keep their own carve-out.
-- The C++ REFITSCAN kernel gets the same union as its selfBaked table, so the
-- [REFITSCAN-ORACLE] stays like-for-like. OPENGIRL_SELFTEX_RECOVER=0 = the old behaviour
-- (the gate's NEGCTL arm). PIN: no new node; both parts widen this render-thread pass's
-- inputs (PIN_RENDER, as before).
{-# NOINLINE selfTexRecoverEnabled #-}
selfTexRecoverEnabled :: Bool
selfTexRecoverEnabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_SELFTEX_RECOVER"

-- | NEGCTL for the [SELFTEX-RECOVER] containment oracle (diagnostic, default off): the
-- reference gains one synthetic row, so every oracle print MUST report missing >= 1 and
-- print DRIFT. Production decisions are never touched.
{-# NOINLINE selfTexRecoverNegctl #-}
selfTexRecoverNegctl :: Bool
selfTexRecoverNegctl = unsafePerformIO $ (== Just "1") <$> lookupEnv "OPENGIRL_SELFTEX_RECOVER_NEGCTL"

-- | [SELFTEX-RES] witness state: (last print frame, last printed summary).
{-# NOINLINE selfTexResLastRef #-}
selfTexResLastRef :: IORef (Int, (Int, Int, Int, Int))
selfTexResLastRef = unsafePerformIO (newIORef (minBound `div` 2, (-1, -1, -1, -1)))

-- | F2 re-requests per uuid (cumulative), the flap witness: a SELF texture the recovery
-- and a shedder pass back and forth shows up as a high per-uuid count.
{-# NOINLINE selfTexRecoverReqRef #-}
selfTexRecoverReqRef :: IORef (Map.Map LLUUID Int)
selfTexRecoverReqRef = unsafePerformIO (newIORef Map.empty)

-- | Cumulative [SELFTEX-RECOVER] containment-oracle (compares, drift) counters.
{-# NOINLINE selfTexRecoverOracleRef #-}
selfTexRecoverOracleRef :: IORef (Int, Int)
selfTexRecoverOracleRef = unsafePerformIO (newIORef (0, 0))

runTextureRefitPass :: TextureCache -> Set.Set LLUUID -> Set.Set LLUUID -> Int -> Bool -> IO Int64
                    -> IO ((Int, Int, Int), Int64, Int64)
runTextureRefitPass tc selfTexUUIDs0 selfAttachTex frameCount demoteEligible epNowT = do
  -- SELFTEX-RECOVER F0: the full SELF set (witness, always) and the exempt set (switch).
  let selfAllTex   = Set.union selfTexUUIDs0 selfAttachTex
      selfTexUUIDs = if selfTexRecoverEnabled then selfAllTex else selfTexUUIDs0
  t2a      <- epNowT                   -- t2 span start (before the candidate-prep FFI/scans)
  vramP    <- getTextureVramPressure  -- lagged driver heap (OFF/legacy path + slow backstop)
  vramFast <- getTextureVramFast      -- fast synchronous byte sensor (residency steer)
  vramDev  <- readIORef vramDeviceRef -- [SENSOR-TRUTH] F2 sharpen-gate input (witness text only here)
  -- [AVDEMAND] F2 B0(a) (Muddy's fix): while the engine's avatar-demand latch is up, every target in THIS pass (the
  -- legacy comprehensions, the kernel params, the map-save filter) uses buffer steps 0 = the bare screen floor, so
  -- the oracle still compares like with like. Read once per pass.
  avDemand <- c_engine_avdemand_active
  let bufSteps = if avDemand /= 0 then 0 else vramBufferSteps
  noteAvDemandRefit frameCount (avDemand /= 0)
  refitGate <- readIORef (tcRefitVendorGate tc) -- NVJ-DELETE r2: re-fit vendor gate (NVIDIA), set after renderer_init
  distMap  <- readIORef (tcDistMapRef tc)
  sizeMap  <- readIORef (tcSizeMapRef tc)
  hpx      <- readIORef (tcViewportHRef tc)
  drainEngineDiscardEvents tc          -- [BLURFIX] (a): the governor's own mip drops, BEFORE 'decoded' is read
  decoded  <- readIORef (tcDecodedDiscardRef tc)
  -- C1 (cache-lineage migration): native max-dim per resident uuid from the engine
  -- resolution (NOT the retired tcDimensions). C1 review-fix (MAJOR 1): ONE bulk
  -- 'rendererSnapshotResolution' (one engine shared_lock) — NOT a per-decoded-uuid
  -- find()+lock fold, which fires every refitPassMinInterval=3 frames over the FULL
  -- resident set under pressure (the render-thread hot-loop-per-texture-lock the C1
  -- constraint forbade). The pure candidate comprehensions read engMaxMap as a Map.
  --
  -- REFITSCAN-MT (2026-09-05): the snapshot LIST is taken once and handed to the C++
  -- kernel as-is (engine order; the kernel sorts with Map.fromList last-wins
  -- semantics). The Haskell Map is now a LAZY binding over that same list, forced only
  -- by the legacy arm (OPENGIRL_REFITSCAN=0), the [REFITSCAN-ORACLE] reference and the
  -- mod-120 [SharpenSkip] print — so on a plain kernel pass the ~3-4k-entry
  -- Map.fromList is never built. Same list ⇒ same values on every arm.
  -- REFITTABLES rung 8: on the engine-tables arm the two lists are NOT taken here. The
  -- kernel snapshots them itself; when a Haskell reference is needed this pass (the
  -- [REFITSCAN-ORACLE] compare, the mod-120 [SharpenSkip] print, or a kernel refusal) the
  -- copy-out of the kernel's OWN records fills 'engRecsBox' right after the kernel call, and
  -- the lazy binds below read it then. Nothing forces them before the kernel runs (the only
  -- consumers are the legacy comprehensions and the print), which is what makes this exact.
  nPassSoFar <- readIORef refitScanPassRef
  let engTablesArm = refitScanEnabled && refitTablesRelocOn
      oracleDueNow = refitScanOracleEvery > 0 && (nPassSoFar + 1) `mod` refitScanOracleEvery == 0
      skipPrintDue = texSharpenEnabled && vramResidencyEnabled && frameCount `mod` 120 == 0
      hsRecsNeeded = not engTablesArm || oracleDueNow || skipPrintDue
  engRecsBox <- newIORef ([], [])
  engRecsL <- if engTablesArm
                then unsafeInterleaveIO (readIORef engRecsBox)
                else (,) <$> rendererSnapshotResolution <*> rendererSnapshotMaxRepeats
  let resRecs = fst engRecsL
  let engMaxMap = engResolutionMaxMapFrom resRecs
  -- FOLIAGE-REPEAT BOOST (2026-07-05): both candidate lists below divide distSq by
  -- clamp(maxRepeat,1,32)^2 so high-repeat textures target ~repeat× sharper levels
  -- (LL virtual-texture-size parity). Without this the SHARPEN side (the only
  -- re-decode mechanism for already-resident textures) kept the 256×-tiled leaf
  -- strips at their unboosted screen floor forever — the ghost/striped pine class.
  -- Demote side gets the same boost = high-repeat textures also demote later.
  -- (REFITSCAN-MT: list once, lazy Map — same treatment as resRecs/engMaxMap above.)
  let repRecs = snd engRecsL
  let repMap = engMaxRepeatMapFrom repRecs
  cooldown <- readIORef (tcRefitCooldownRef tc)
  partials <- readIORef (tcPartialRef tc)  -- ranged fetch: uuid → PARTIAL prefix length
  selfBakedSet <- readIORef selfBakedTexRef  -- self-baked TP-regression fix: always-full-MIP set
  hudPinnedSet <- readIORef hudPinnedTexRef  -- HUD local-cache pin: never-demote + always-sharpen-eligible
  -- t3 async-refit duplicate-suppression (2026-07-04): uuids already queued/in-flight to the
  -- refitWorker pool. The sharpen + selfbake scans skip these so a uuid isn't re-enqueued
  -- every window while its decode is still pending (the enq >> done pathology). ASYNC=0 →
  -- Set.empty WITHOUT reading the ref, so the legacy path is byte-equivalent in decisions
  -- (the extra scan conjunct is always-True over the empty set) AND in reads (no readIORef).
  inflight <- if refitAsyncEnabled then readIORef refitInFlightRef else pure Set.empty
  let cooledOut uuid = case Map.lookup uuid cooldown of
        Just lf -> frameCount - lf >= refitCooldownFrames
        Nothing -> True
      -- VRAM residency arc (Step 2b): the pressure FLOOR now steers on the FAST
      -- sensor (vramFast) — a demote's freed bytes show up the SAME frame, so the
      -- floor relaxes the instant we reach the set-point (no overshoot from acting on
      -- the ~1s-lagged driver read, which stays pinned at saturation). OFF (residency
      -- disabled) → 0, recovering the gentle distance-ladder behaviour.
      pressureFloor
        | not vramResidencyEnabled = 0
        | vramFast >= 0.90         = 3
        | vramFast >= 0.86         = 2
        | vramFast >= vramSetPoint = 1
        | otherwise               = 0
      -- Native max dimension of a resident texture, reconstructed from its decoded
      -- size and the discard level it was decoded at: nativeDim = decodedMaxDim·2^d.
      -- C1: decodedMaxDim comes from the engine resolution (engMaxMap), not tcDimensions.
      nativeDimOf uuid curDiscard = case Map.lookup uuid engMaxMap of
        Just m | m > 0 -> m * (2 ^ curDiscard)
        _              -> 0
      -- Residency ON target: the per-texture SCREEN-SPACE floor (Step 2b) — never
      -- sharper than the screen needs, held 'vramBufferSteps' sharper as anti-thrash
      -- margin, then pushed COARSER by the pressure backstop. A screen-FILLING texture
      -- (screen target already 0) stays at full res until SEVERE pressure, so near
      -- faces/walls aren't softened — this replaces the old coarse <12 m near-exempt
      -- with the proper texel:pixel metric. Far/small things absorb pressure first
      -- (the far-first batchSort), so the backstop degrades by priority.
      refitTargetOn nativeDim objRadius distSqF =
        let screenFloor  = screenFloorDiscard nativeDim objRadius hpx distSqF
            screenTarget = max 0 (min 4 (screenFloor - bufSteps))   -- [AVDEMAND] B0(a)
            fillsScreen  = screenTarget <= 0
            effFloor     = if fillsScreen && vramFast < refitSevereVramP then 0 else pressureFloor
        in max screenTarget effFloor
      -- Residency OFF: the legacy distance+pressure ladder (today's A/B baseline).
      refitTargetOff distSqF =
        let t    = computeDiscardLevel distSqF vramP
            tEsc = if vramP >= refitSevereVramP then min 4 (t + 1) else t
        in max pressureFloor tEsc
      -- FOLIAGE-REPEAT: boosted distance for the target calculators (see repMap note).
      repBoostSq uuid = let b = max 1.0 (min 32.0 (Map.findWithDefault 0 uuid repMap))
                        in b * b
      -- [SENSOR-TRUTH] (f) WASTE GUARD (lane-BUG 2026-10-19, Envy GO): the re-decode exists on the
      -- NVIDIA path only ('refitDecodeAndUpload'); elsewhere every job fails into the fail-cooldown
      -- and comes back (one disk read per sharpen / selfbake job on a worker, and up to refitBatch
      -- J2C reads per demote pass on THIS thread). F2 reopens sharpen there, so with the switch on
      -- no side builds candidates where re-fit can't run: nothing queued, nothing read. The pass
      -- itself still runs (the [BLURFIX] drain + witnesses). Switch off = master.
      -- [SELFTEX-ANYCARD] (2026-12-23): this guard now covers demote and sharpen only; the own-avatar side has its rule.
      refitVendorOk = refitGate || not sensorTruthEnabled
      demoteOn      = demoteEligible && refitVendorOk
      candidates
        | not demoteOn = []   -- caller's lagged vramP > 0.80 fire gate (hysteresis vs sharpen) + vendor guard
        | otherwise =
            [ (uuid, curDiscard, target, distSqF)
            | (uuid, curDiscard) <- Map.toList decoded
            , not (Set.member uuid selfTexUUIDs)        -- self EXEMPT (full quality)
            , not (Set.member uuid hudPinnedSet)        -- HUD-pinned: never demote (full quality)
            , Just rawDsq <- [Map.lookup uuid distMap]  -- known distance only (skip unknown/self-foreground)
            , let distSqF = rawDsq / repBoostSq uuid
            , let target = if vramResidencyEnabled
                             then refitTargetOn (nativeDimOf uuid curDiscard)
                                                (Map.findWithDefault 0 uuid sizeMap) distSqF
                             else refitTargetOff distSqF
            , target > curDiscard                       -- strictly shrink (downgrade-only)
            , cooledOut uuid
            ]
      -- Priority under residency: FAR first (least noticed), then sharpest (biggest
      -- reclaim). Without residency: today's sharpest-first regardless of owner.
      batchSort xs
        | vramResidencyEnabled = sortOn (\(_,cd,_,dsq) -> (negate dsq, cd)) xs
        | otherwise            = sortOn (\(_,cd,_,_) -> cd) xs
      -- REFITSCAN-MT: the three legacy batches stay bound (lazily) under *Legacy
      -- names — the opt-out arm, the oracle reference, and nothing else forces them.
      batchLegacy = take refitBatch (batchSort candidates)
      -- SHARPEN side (the up-ratchet mirror): same candidate shape but strictly
      -- target < curDiscard, built ONLY below the sticky release on the FAST
      -- sensor (dead zone 0.72-0.80 vs the demote fire gate = no fighting). Same
      -- refitTargetOn — at vramFast < set-point its pressureFloor is 0, so the
      -- target is the pure screen-space level (with the buffer margin). NEAREST
      -- first: the blurry wall at the camera recovers before the far hillside.
      -- Gate matches 'sharpenPassEligible' (hard ceiling 0.88, NOT the set-point —
      -- v2's set-point gate starved sharpen at the loaded-TestVenue equilibrium of
      -- fast 0.85-0.89, 2026-06-10; see sharpenHardCeil's no-fighting argument;
      -- keep the two sites in sync).
      -- [SENSOR-TRUTH] F2: the SAME gate function as 'sharpenPassEligible' (device fraction).
      sharpenOk = texSharpenEnabled && vramResidencyEnabled
                  && sharpenGateOpen vramFast vramDev
      sharpenOn = sharpenOk && refitVendorOk
      sharpenCandidates
        | not sharpenOn = []
        | otherwise =
            [ (uuid, curDiscard, target, distSqF)
            | (uuid, curDiscard) <- Map.toList decoded
            , not (Set.member uuid selfTexUUIDs) || Set.member uuid hudPinnedSet
                                                        -- self handled by the normal decode path;
                                                        -- BUT HUD-pinned uuids stay sharpen-eligible even
                                                        -- if also in selfTexUUIDs (the stuck-low-res carve-out)
            , not (Set.member uuid inflight)            -- t3: skip uuids already queued/in-flight
            , Just rawDsq <- [Map.lookup uuid distMap]  -- known distance only
            , let distSqF = rawDsq / repBoostSq uuid    -- FOLIAGE-REPEAT boost
            , let target = refitTargetOn (nativeDimOf uuid curDiscard)
                                         (Map.findWithDefault 0 uuid sizeMap) distSqF
            , target < curDiscard                       -- strictly sharpen
            , cooledOut uuid
            ]
      -- Throughput scales with headroom: at fast sensor well below the set-point
      -- (>=0.10 under), drain the coarse backlog 4x faster — measured 2026-06-09:
      -- ~2,800 textures at discard 3 with fast=56% would take ~35min at batch 4.
      -- [SENSOR-TRUTH] F2: "headroom" is device headroom under the gate's own line when the
      -- engine publishes it (the texture fraction says nothing about the device).
      sharpenWellUnder = case vramDev of
        Just (u, r) -> u < min sharpenHardCeil r - 0.10
        Nothing     -> vramFast < vramSetPoint - 0.10
      sharpenBatchN
        | sharpenWellUnder = refitBatch * 4
        | otherwise        = refitBatch
      sharpenBatchLegacy = take sharpenBatchN (sortOn (\(_,_,_,dsq) -> dsq) sharpenCandidates)
      -- SELF-BAKED force-sharpen (2026-06-17, head-TP-regression fix): the self
      -- avatar's baked textures must reach full MIP (discard 0) and STAY there,
      -- IGNORING the sharpen hard ceiling (a dense region equilibrates above it) and
      -- the self-exclusion above (which would otherwise leave a coarse self-baked
      -- decode parked forever — e.g. one decoded before the self-baked set was known,
      -- or under transient pressure). target is always 0; only the per-uuid cooldown
      -- applies. Tiny fixed set, so unbounded by sharpenBatchN. Independent of
      -- texSharpenEnabled's ceiling gate (sharpenOk) — keyed purely on selfBakedSet.
      -- SELFTEX-RECOVER F2: the same side, over selfRecoverSet — the bakes always, plus the
      -- rest of the SELF set (HUD-pinned excluded) while sharpenOk holds. Switch off, or the
      -- gate closed, = selfBakedSet exactly (the old batch).
      -- [SELFTEX-ANYCARD]: on a card that isn't NVIDIA this side is the ONLY one that asks, bakes included,
      -- and only while there is room; on NVIDIA the rule is the old one ('RDQ.selfSide' has both).
      selfSideNow = RDQ.selfSide (texSharpenEnabled && vramResidencyEnabled) selfTexRecoverEnabled
                                 selfTexAnyCardEnabled sensorTruthEnabled refitGate
                                 (sharpenGateOpen vramFast vramDev) (Set.size inflight)
      f2On = RDQ.ssWorn selfSideNow
      selfRecoverSet
        | f2On =
            Set.union selfBakedSet (Set.difference selfAllTex hudPinnedSet)
        | otherwise = selfBakedSet
      selfBakedSharpenBatchLegacy
        | not (RDQ.ssAsk selfSideNow) = []               -- both sharpen switches + the (f) waste guard
        | Set.null selfRecoverSet = []
        | otherwise =
            [ (uuid, curDiscard, 0 :: Int, Map.findWithDefault 0.0 uuid distMap)
            | (uuid, curDiscard) <- Map.toList decoded
            , Set.member uuid selfRecoverSet            -- self-baked (+ SELF under F2)
            , not (Set.member uuid inflight)            -- t3: skip uuids already queued/in-flight
            , curDiscard > 0                            -- resident-coarse → needs refine
            , cooledOut uuid
            ]
      -- Stamp cooldown on every attempted uuid up front (bounds spin on failures /
      -- missing disk cache, and prevents re-selecting the same uuid next frame
      -- before the engine has drained the queued upload). Shared map across both
      -- sides → a uuid touched by one side is off-limits to the other for
      -- refitCooldownFrames.
      stampCooldown (uuid,_,_,_) =
        atomicModifyIORef' (tcRefitCooldownRef tc)
          (\m -> (Map.insert uuid frameCount m, ()))
  -- ═══ REFITSCAN-MT (2026-09-05) — the candidate scan as a lock-free POD kernel ═══
  -- The three comprehensions above are ~7 LLUUID-keyed Map/Set probes per resident
  -- texture, twice, on hs-render: the evRfPassMs mass (6-9.5 ms per firing pass at
  -- 3-5k resident textures). The kernel (engine/refit_scan.cpp via Viewer.RefitScanFFI)
  -- evaluates the SAME per-texture function over the SAME VALUES — every map read
  -- above is poked in Map.toAscList / Set.toAscList order, the two engine lists in
  -- snapshot order — as job_parallel_for chunks (FREE), then gathers in row order,
  -- stable-sorts on the identical keys and takes the identical counts (PIN_SEQ on
  -- row order). Byte-identical by construction: same inputs, same arithmetic op-for-
  -- op (the -ffp-contract=off TU), same order, same stable sort. The ONE step that is
  -- not constructive is 'logBase 2' inside 'screenFloorDiscard' — the kernel calls
  -- logf(x)/logf(2) exactly as GHC does; the oracle below is what proves the two
  -- CRTs agree, every Nth pass. Default-ON; OPENGIRL_REFITSCAN=0 restores the legacy
  -- comprehensions verbatim. The apply half below (stampCooldown / decode / enqueue)
  -- is UNCHANGED on both arms. PIN: marshal PIN_RENDER, chunks FREE, gather+sort
  -- PIN_SEQ, apply PIN_RENDER — no Haskell node moves, no sole-forcer claim needed.
  (batch, sharpenBatch, selfBakedSharpenBatch, mScan) <-
    if not refitScanEnabled
      then pure (batchLegacy, sharpenBatchLegacy, selfBakedSharpenBatchLegacy, Nothing)
      else do
        let selfBakeOk = RDQ.ssAsk selfSideNow && not (Set.null selfRecoverSet)   -- as the legacy list
            -- The exact Float subexpression of 'screenFloorDiscard' (same literals, same
            -- ops, same GHC), so the kernel receives its BITS, not a re-derivation.
            kProj = hpx / (2 * tan (defaultVfov / 2)) :: Float
            params = RefitScanParams
              { rspFrameCount     = frameCount
              , rspCooldownFrames = refitCooldownFrames
              , rspResidencyOn    = vramResidencyEnabled
              , rspDemoteEligible = demoteOn    -- [SENSOR-TRUTH] (f): = the legacy list's gate
              , rspSharpenOk      = sharpenOn
              , rspSelfBakeOk     = selfBakeOk
              , rspPressureFloor  = pressureFloor
              , rspBufferSteps    = bufSteps   -- [AVDEMAND] B0(a): 0 while avatars wait on room
              , rspRefitBatch     = refitBatch
              , rspSharpenBatchN  = sharpenBatchN
              , rspVramP          = vramP
              , rspVramFast       = vramFast
              , rspHpx            = hpx
              , rspKProj          = kProj
              , rspSevereVramP    = refitSevereVramP
              , rspUseEngineTables = engTablesArm }
        r <- refitScanRun (Map.toAscList decoded) (Map.toAscList distMap) (Map.toAscList sizeMap)
                          (if engTablesArm then [] else [ (LLUUID u, resolutionMaxDim v) | (u, v) <- resRecs ])
                          (if engTablesArm then [] else [ (LLUUID u, v) | (u, v) <- repRecs ])
                          (Map.toAscList cooldown)
                          (Set.toAscList selfTexUUIDs) (Set.toAscList hudPinnedSet)
                          (Set.toAscList inflight) (Set.toAscList selfRecoverSet) params  -- F2: same union
        -- REFITTABLES rung 8: fill the lazy reference lists from the kernel's own records
        -- when this pass will read them (oracle / print / refusal fallback).
        let refusedNow = case r of { Nothing -> True; Just _ -> False }
        when (engTablesArm && (hsRecsNeeded || refusedNow)) $ do
          recs <- refitScanEngineTables
          writeIORef engRecsBox recs
          modifyIORef' refitTablesCopyRef (+ 1)
        case r of
          Nothing -> do   -- the kernel refused its arguments: legacy arm, counted, witnessed
            modifyIORef' refitScanRefusedRef (+ 1)
            pure (batchLegacy, sharpenBatchLegacy, selfBakedSharpenBatchLegacy, Nothing)
          Just (dB, sB, bB, st) -> pure (dB, sB, bB, Just st)
  -- [REFITSCAN-ORACLE] every Nth kernel pass (OPENGIRL_REFITSCAN_ORACLE_EVERY, default 8;
  -- 0 = off): force the legacy comprehensions over the SAME maps (still in scope,
  -- unforced) and require the three lists EQUAL — length and every (uuid, cur, target,
  -- distSq) tuple at EPS=0. NEGCTL (OPENGIRL_REFITSCAN_NEGCTL=1) perturbs the REFERENCE
  -- only: +1 on the first target of the first non-empty reference list, or a synthetic
  -- row when all three are empty (so the control is never vacuous — the SKADD lesson)
  -- ⇒ mism MUST rise and DRIFT MUST print on stdout AND stderr. Production untouched.
  -- [REFITSCAN] witness every 30 kernel passes: a leg must POSITIVELY see the kernel ran.
  case mScan of
    Nothing -> pure ()
    Just st -> do
      nPass <- atomicModifyIORef' refitScanPassRef (\c -> (c + 1, c + 1))
      when (refitScanOracleEvery > 0 && nPass `mod` refitScanOracleEvery == 0) $ do
        let bump (u, c, t, d) = (u, c, t + 1, d)
            (refD, refS, refB)
              | not refitScanNegctl                     = (batchLegacy, sharpenBatchLegacy, selfBakedSharpenBatchLegacy)
              | (x : xs) <- batchLegacy                 = (bump x : xs, sharpenBatchLegacy, selfBakedSharpenBatchLegacy)
              | (x : xs) <- sharpenBatchLegacy          = (batchLegacy, bump x : xs, selfBakedSharpenBatchLegacy)
              | (x : xs) <- selfBakedSharpenBatchLegacy = (batchLegacy, sharpenBatchLegacy, bump x : xs)
              | otherwise                               = ([(nullUUID, 0, 1, 0.0)], sharpenBatchLegacy, selfBakedSharpenBatchLegacy)
            listMism ref got
              | length ref /= length got = max (length ref) (length got)
              | otherwise                = length (filter id (zipWith (/=) ref got))
            mD   = listMism refD batch
            mS   = listMism refS sharpenBatch
            mB   = listMism refB selfBakedSharpenBatch
            mism = mD + mS + mB
            cmp  = length refD + length refS + length refB
        modifyIORef' refitScanOracleCmpRef  (+ cmp)
        modifyIORef' refitScanOracleMismRef (+ mism)
        when (mism > 0) $ do
          let m = "[REFITSCAN-ORACLE] DRIFT f=" ++ show frameCount ++ " pass=" ++ show nPass
                  ++ " mism=" ++ show mism ++ " (demote=" ++ show mD ++ " sharpen=" ++ show mS
                  ++ " selfbake=" ++ show mB ++ ") cmp=" ++ show cmp
                  ++ (if refitScanNegctl then " [NEGCTL — expected]" else "")
          putStrLn m; hPutStrLn stderr m; hFlush stdout; hFlush stderr
      when (nPass `mod` 30 == 0) $ do
        oc <- readIORef refitScanOracleCmpRef
        om <- readIORef refitScanOracleMismRef
        rf <- readIORef refitScanRefusedRef
        tcCopies <- readIORef refitTablesCopyRef
        msDrop <- readIORef mapSaveDroppedRef
        demoteTxt <- refitDemoteStatsText
        putStrLn $ "[REFITSCAN] f=" ++ show frameCount ++ " passes=" ++ show nPass
          ++ " rows=" ++ show (rssRows st)
          ++ " cand(d/s/b)=" ++ show (rssDemoteCand st) ++ "/" ++ show (rssSharpenCand st) ++ "/" ++ show (rssSelfBakeCand st)
          ++ " out(d/s/b)=" ++ show (rssDemoteOut st) ++ "/" ++ show (rssSharpenOut st) ++ "/" ++ show (rssSelfBakeOut st)
          ++ " kernelUs=" ++ show (rssKernelUs st) ++ " sortUs=" ++ show (rssSortUs st)
          ++ " parChunks=" ++ show (rssParChunks st) ++ " anomalies=" ++ show (rssAnomalies st)
          ++ " capped=" ++ show (rssCapped st) ++ " refused=" ++ show rf
          ++ " engTables=" ++ show (if engTablesArm then 1 else (0 :: Int))
          ++ " tablesCopies=" ++ show tcCopies
          ++ " mapSaveDrop=" ++ show msDrop
          ++ " | oracle cmp=" ++ show oc ++ " mism=" ++ show om
          ++ (if refitScanNegctl then " NEGCTL" else "")
          ++ demoteTxt
        hFlush stdout
  -- MAT S3 SAVE (Viewer.MapSharp): a map-only texture is held AT its raw screen floor, so
  -- the sharpen side must not pull it back by the 'vramBufferSteps' headroom. The kernel
  -- and the legacy comprehensions both target floor - buffer; this filter runs AFTER the
  -- [REFITSCAN-ORACLE] compare above (which keeps comparing the unfiltered lists, so no
  -- false DRIFT) and BEFORE anything is stamped or enqueued. Per SAVE map candidate:
  --   cur - target <= buffer -> dropped: the only gain was the headroom step;
  --   otherwise              -> kept, target + buffer (capped at 4): a real approach
  --                             still sharpens, to the 1-texel/px level.
  -- target + buffer is the buffer-0 screen target whenever the screen term decides the
  -- target; when the pressure floor decides it, SAVE errs one level coarser (its intent).
  -- SHARP mode: mapSaveTextures is empty and the list passes through untouched.
  mapSaveSet <- mapSaveTextures
  let sharpenBatchSent
        | Set.null mapSaveSet = sharpenBatch
        | otherwise =
            [ cand'
            | cand@(u, cd, t, d) <- sharpenBatch
            , let saveMap = Set.member u mapSaveSet
                  t'      = min 4 (t + bufSteps)   -- [AVDEMAND] B0(a): the same steps the targets used
            , not saveMap || t' < cd
            , let cand' = if saveMap then (u, cd, t', d) else cand ]
  -- t2 END / t3 START. Force the candidate batches here so all candidate-prep cost (the
  -- comprehensions + sortOn — forced lazily otherwise inside the foldMs below) is charged
  -- to t2, not t3. Pure forcing, no result change; the foldMs force these same spines
  -- anyway, so this only relocates when the work happens (cost-neutral when profiling off).
  length batch `seq` length sharpenBatchSent `seq` length selfBakedSharpenBatch `seq` pure ()
  let nMapSaveDrop = length sharpenBatch - length sharpenBatchSent
  when (nMapSaveDrop > 0) $ modifyIORef' mapSaveDroppedRef (+ nMapSaveDrop)
  t2b      <- epNowT
  -- G4's hs-render run of one taken-back demote: today's read + decode, behind the worker's
  -- generation and staleness guards (the job waited, so the texture may have moved on).
  let demoteOnRenderThread uuid target distSqF jobGen = do
        curGen <- readIORef (tcGeneration tc)
        dec    <- readIORef (tcDecodedDiscardRef tc)
        if curGen /= jobGen || maybe True (target <=) (Map.lookup uuid dec)
          then pure False
          else do
            mJ2C <- readRefitJ2C tc uuid
            case mJ2C of
              Nothing  -> pure False
              Just j2c -> refitDecodeAndUpload tc uuid j2c target distSqF 1
  -- [REFIT-DEMOTE] (default ON): SELECT + STAMP + ENQUEUE on the demote lane, as sharpen does.
  -- Returns the ENQUEUED count (inv#5), or on a G4 pass the count completed here.
  --   G4 first: if the oldest QUEUED demote has waited > 500 ms, every queued demote comes
  --   back and runs here, on today's path (plus the worker's gen + staleness guards), and the
  --   pass adds no new demote. Started jobs are left to their worker.
  --   Otherwise G2: skip uuids already queued / started on any side, then cap the batch at
  --   refitBatch - (queued + started).
  -- OPENGIRL_REFIT_DEMOTE_ASYNC=0 -> the synchronous foldM below, unchanged.
  nDemote <-
    if refitDemoteAsyncEnabled
      then do
        nowNs <- getMonotonicTimeNSec
        (stale, nDup) <- atomically (RDQ.demoteTakeStale refitDemoteQ nowNs refitDemoteG4Ns)
        if not (null stale) || nDup > 0
          then do
            n <- foldM (\acc e -> do
                    let (uuid, target, distSqF, _, jobGen) = RDQ.deJob e
                    ok <- demoteOnRenderThread uuid target distSqF jobGen
                            `finally` atomicModifyIORef' refitInFlightRef (\s -> (Set.delete uuid s, ()))
                    when ok $ noteDemoteLatency tc e
                    pure (if ok then acc + 1 else acc)
                 ) (0 :: Int) stale
            when (n > 0) $ bumpRefitCount n
            atomicModifyIORef' refitDemoteStatsRef
              (\s -> (s { dsG4Runs = dsG4Runs s + 1, dsG4Queued = dsG4Queued s + length stale
                        , dsG4Start = dsG4Start s + nDup }, ()))
            pure n
          else do
            inFl0 <- atomically (RDQ.demoteInFlight refitDemoteQ)
            let admitted = RDQ.demoteSelect refitBatch inFl0 inflight (\(u, _, _, _) -> u) batch
            if null admitted
              then pure 0
              else do
                mapM_ stampCooldown admitted
                gen <- readIORef (tcGeneration tc)          -- inv#3b: gen snapshot at enqueue
                enqueueRefitDemoteJobs frameCount
                  [ (uuid, target, dsq, 1 :: Word8, gen)    -- allowDowngrade=1 (downgrade bucket)
                  | (uuid, _cd, target, dsq) <- admitted ]
                let nEnq = length admitted
                bumpRefitEnq nEnq
                pure nEnq
    else if null batch
      then pure 0
      else do
        mapM_ stampCooldown batch
        n <- foldM (\acc (uuid, _cd, target, distSqF) -> do
                mJ2C <- readRefitJ2C tc uuid
                case mJ2C of
                  Nothing  -> pure acc
                  Just j2c -> do
                    ok <- refitDecodeAndUpload tc uuid j2c target distSqF 1
                    pure (if ok then acc + 1 else acc)
             ) (0 :: Int) batch
        when (n > 0) $ bumpRefitCount n
        pure n
  -- [REFIT-DEMOTE] G3: while any demote is queued or started (counted AFTER this pass's own
  -- enqueue), no sharpen and no self-bake is stamped or enqueued, so growth waits for the
  -- relief to land (ruling (a): self-bake too, reported apart). A held candidate is not
  -- stamped, so the next pass re-selects it. The oracles above keep comparing the selected
  -- lists. Flag off: inFlAfter = 0, nothing is held, both lists pass through unchanged.
  inFlAfter <- if refitDemoteAsyncEnabled then atomically (RDQ.demoteInFlight refitDemoteQ) else pure 0
  let (sharpenGo, selfBakeGo0, growthHeldNow) = RDQ.gateGrowth inFlAfter sharpenBatchSent selfBakedSharpenBatch
      selfBakeGo = RDQ.selfCut selfSideNow selfBakeGo0   -- [SELFTEX-ANYCARD] at most 8 under way; NVIDIA: all
  -- [SELFTEX-ANYCARD] the whole own set, room or not, so that a request under way may still finish.
  unless refitGate $ do
    writeIORef selfAnyCardSetRef $!
      if selfTexAnyCardEnabled then Set.union selfBakedSet (Set.difference selfAllTex hudPinnedSet) else Set.empty
    unless (null selfBakeGo) $ atomicModifyIORef' selfAnyCardCountRef $ \(!a, !d, !l, !f) ->
      let !a' = a + length selfBakeGo in ((a', d, l, f), ())
  when refitDemoteAsyncEnabled $
    noteGrowthHold frameCount inFlAfter growthHeldNow (length sharpenBatchSent) (length selfBakedSharpenBatch)
  -- SHARPEN side. t3 async (default ON): SELECT + STAMP-COOLDOWN + ENQUEUE only — the
  -- disk-read + decode + upload run on the 'refitWorker' pool off the render thread. The
  -- cooldown is stamped UP FRONT exactly as the sync path (the duplicate-enqueue guard,
  -- inv#2); the gen snapshot (inv#3b) is taken here and rides in each job. Returns the
  -- ENQUEUED count (inv#5) so the cadence keys on pressure, not on the near-zero
  -- same-frame completion count. OPENGIRL_REFIT_ASYNC=0 → the byte-equivalent legacy
  -- synchronous foldM below (inv#10).
  nSharpen <-
    if null sharpenGo
      then pure 0
      else if refitAsyncEnabled
        then do
          mapM_ stampCooldown sharpenGo
          gen <- readIORef (tcGeneration tc)          -- inv#3b: gen snapshot at enqueue
          enqueueRefitJobs tc
            [ (uuid, target, dsq, 0 :: Word8, gen)    -- allowDowngrade=0 (normal route)
            | (uuid, _cd, target, dsq) <- sharpenGo ]
          let nEnq = length sharpenGo
          bumpRefitEnq nEnq
          when (nEnq > 0) $ do
            tot <- readIORef sharpenCountRef           -- cumulative COMPLETED (worker-bumped)
            putStrLn $ "[Sharpen] f=" ++ show frameCount
                    ++ " ENQ n=" ++ show nEnq          -- semantic shift: enqueued, not completed
                    ++ " vramFast=" ++ show (round (vramFast * 100) :: Int) ++ "%"
                    ++ " vramDev=" ++ showVramDevice vramDev
                    ++ " doneTotal=" ++ show tot
            hFlush stdout
          pure nEnq
        else do
          mapM_ stampCooldown sharpenGo
          n <- foldM (\acc (uuid, _cd, target, distSqF) -> do
                  mJ2C <- readRefitJ2C tc uuid
                  case mJ2C of
                    Nothing  -> pure acc
                    Just j2c -> do
                      -- Ranged fetch (Phase B v1): a PARTIAL prefix can only
                      -- deliver down to its byte-implied discard — if the sharpen
                      -- target is sharper than that, schedule a FULL refetch
                      -- (replaces the cache entry, re-decodes via the pump)
                      -- instead of decoding bytes that aren't there. Unparseable
                      -- partial header → also refetch (can't trust the prefix).
                      let insufficient = Map.member uuid partials
                            && (case parseJ2CDims j2c of
                                  Just (w, h) ->
                                    target < calcDiscardForBytes w h (BS.length j2c)
                                  Nothing -> True)
                      if insufficient
                        then do
                          scheduleRefineRefetch tc uuid
                          pure acc
                        else do
                          -- allowDowngrade=0 → NORMAL nearest-first upload route
                          -- (subject to the admission latch — correct for growth).
                          ok <- refitDecodeAndUpload tc uuid j2c target distSqF 0
                          pure (if ok then acc + 1 else acc)
               ) (0 :: Int) sharpenGo
          when (n > 0) $ do
            tot <- atomicModifyIORef' sharpenCountRef (\x -> (x + n, x + n))
            putStrLn $ "[Sharpen] f=" ++ show frameCount
                    ++ " n=" ++ show n
                    ++ " vramFast=" ++ show (round (vramFast * 100) :: Int) ++ "%"
                    ++ " vramDev=" ++ showVramDevice vramDev
                    ++ " total=" ++ show tot
            hFlush stdout
          pure n
  -- SELF-BAKED force-sharpen (2026-06-17): refine any resident-coarse self-baked texture
  -- back to full MIP, regardless of the hard ceiling; never demotes. t3 async (default ON):
  -- SELECT + STAMP-COOLDOWN + ENQUEUE only, same as the sharpen side (allowDowngrade=0,
  -- target=0). The worker's ranged-prefix check is a natural no-op here (baked textures are
  -- full-fetched, never in tcPartialRef), so it stays byte-equivalent to the sync bypass.
  -- Returns the ENQUEUED count (inv#5). OPENGIRL_REFIT_ASYNC=0 → the legacy sync foldM.
  nSelfBake <-
    if null selfBakeGo
      then pure 0
      else if refitAsyncEnabled
        then do
          mapM_ stampCooldown selfBakeGo
          gen <- readIORef (tcGeneration tc)          -- inv#3b: gen snapshot at enqueue
          enqueueRefitJobs tc
            [ (uuid, target, dsq, 0 :: Word8, gen)
            | (uuid, _cd, target, dsq) <- selfBakeGo ]
          let nEnq = length selfBakeGo
              -- SELFTEX-RECOVER: this line keeps counting BAKES only; the F2 rows print as
              -- [SELFTEX-RECOVER] below.
              nBk  = length [ () | (u, _, _, _) <- selfBakeGo, Set.member u selfBakedSet ]
          bumpRefitEnq nEnq
          when (nBk > 0) $ do
            putStrLn $ "[SELFBAKE] sharpen f=" ++ show frameCount
                    ++ " ENQ n=" ++ show nBk
                    ++ " vramFast=" ++ show (round (vramFast * 100) :: Int) ++ "%"
                    ++ " (enqueued self-baked refine to discard 0, off-thread)"
            hFlush stdout
          pure nEnq
        else do
          mapM_ stampCooldown selfBakeGo
          n <- foldM (\acc (uuid, _cd, target, distSqF) -> do
                  mJ2C <- readRefitJ2C tc uuid
                  case mJ2C of
                    Nothing  -> pure acc
                    Just j2c -> do
                      ok <- refitDecodeAndUpload tc uuid j2c target distSqF 0
                      pure (if ok then acc + 1 else acc)
               ) (0 :: Int) selfBakeGo
          when (n > 0) $ do
            putStrLn $ "[SELFBAKE] sharpen f=" ++ show frameCount
                    ++ " n=" ++ show n
                    ++ " vramFast=" ++ show (round (vramFast * 100) :: Int) ++ "%"
                    ++ " (refined self-baked to discard 0, ignoring ceiling)"
            hFlush stdout
          pure n
  t3b      <- epNowT   -- t3 span end (after all three decode/upload foldMs)
  -- SELFTEX-RECOVER witnesses (lane B, 2026-10-05). [SELFTEX-RECOVER] names every pass that
  -- re-requested SELF non-baked textures (F2 rows); the per-uuid count is the flap witness.
  let recoverRows = [ u | (u, _, _, _) <- selfBakeGo, not (Set.member u selfBakedSet) ]
  unless (null recoverRows) $ do
    atomicModifyIORef' selfTexRecoverReqRef
      (\m -> (foldl' (\a u -> Map.insertWith (+) u (1 :: Int) a) m recoverRows, ()))
    putStrLn $ "[SELFTEX-RECOVER] f=" ++ show frameCount
            ++ " REQ n=" ++ show (length recoverRows)
            ++ " vramFast=" ++ show (round (vramFast * 100) :: Int) ++ "%"
            ++ " (SELF non-baked refine to discard 0)"
    hFlush stdout
  -- [SELFTEX-RES]: the resident discard of EVERY SELF texture (switch on or off, so the
  -- NEGCTL arm is judged on the same population), plus a same-frame containment oracle:
  -- the OLD rule's self-baked rows must all be in this pass's batch, and the batch must be
  -- exactly old U the F2 rule, re-derived here independently of the kernel. Evaluated at
  -- most once per 60 frames; prints on change, on drift, or every 3600 frames.
  (resLastF, resLastSum) <- readIORef selfTexResLastRef
  when (frameCount - resLastF >= 60) $ do
    let selfRes  = Map.restrictKeys decoded selfAllTex
        coarseM  = Map.filter (> 0) selfRes
        summ     = (Set.size selfAllTex, Map.size selfRes, Map.size coarseM, sum (Map.elems coarseM))
        ruleRows s = Set.fromList [ u | (u, cd) <- Map.toList (Map.restrictKeys decoded s)
                                      , not (Set.member u inflight), cd > 0, cooledOut u ]
        sideOn   = RDQ.ssAsk selfSideNow   -- as the batch
        oldSel0  = if sideOn then ruleRows selfBakedSet else Set.empty
        oldSel   = if selfTexRecoverNegctl then Set.insert nullUUID oldSel0 else oldSel0
        expAdd   = if sideOn && f2On
                     then ruleRows (Set.difference (Set.difference selfAllTex hudPinnedSet) selfBakedSet)
                     else Set.empty
        newSel   = Set.fromList [ u | (u, _, _, _) <- selfBakedSharpenBatch ]
        nMissing = Set.size (Set.difference oldSel newSel)
        nShort   = Set.size (Set.difference expAdd newSel)
        nExtra   = Set.size (Set.difference newSel (Set.union oldSel expAdd))
        drift    = nMissing + nShort + nExtra
    when (summ /= resLastSum || frameCount - resLastF >= 3600 || drift > 0) $ do
      writeIORef selfTexResLastRef (frameCount, summ)
      (oCmp, oDrift) <- atomicModifyIORef' selfTexRecoverOracleRef
        (\(c, d) -> let r = (c + 1, d + drift) in (r, r))
      reqs <- readIORef selfTexRecoverReqRef
      let (nSelf, nRes, nCoarse, sumCur) = summ
          nAttach = Set.size (Set.difference selfAttachTex selfTexUUIDs0)
          pct x   = show (round (x * 100) :: Int) ++ "%"
          coarse8 = intercalate "," [ take 8 (uuidToString u) ++ ":" ++ show cd
                                    | (u, cd) <- take 64 (Map.toList coarseM) ]
      putStrLn $ "[SELFTEX-RES] f=" ++ show frameCount
              ++ " self=" ++ show nSelf ++ " attach=" ++ show nAttach
              ++ " res=" ++ show nRes ++ " coarse=" ++ show nCoarse ++ " sumCur=" ++ show sumCur
              ++ " recover=" ++ (if selfTexRecoverEnabled then "1" else "0")
              ++ " gate=" ++ (if sharpenOk then "open" else "closed")
              ++ " vramFast=" ++ pct vramFast ++ " vramP=" ++ pct vramP
              ++ " vramDev=" ++ showVramDevice vramDev
              ++ " req=" ++ show (sum (Map.elems reqs))
              ++ " reqMax=" ++ show (if Map.null reqs then 0 else maximum (Map.elems reqs))
              ++ " | oracle old=" ++ show (Set.size oldSel) ++ " new=" ++ show (Set.size newSel)
              ++ " exp=" ++ show (Set.size expAdd) ++ " drift=" ++ show drift
              ++ " cmpTot=" ++ show oCmp ++ " driftTot=" ++ show oDrift
              ++ (if selfTexRecoverNegctl then " NEGCTL" else "")
              ++ " | coarse8=" ++ (if null coarse8 then "-" else coarse8)
      -- [SELFTEX-OWN]: the same textures by sharpness, and 'px' = the sum of the widths the ENGINE holds for them (its
      -- own record, not our level bookkeeping), so a request that ended without a sharper image shows.
      px <- sum <$> mapM engNativeMaxOne (take 256 (Map.keys selfRes))
      (ownAsk, ownDone, ownLater, ownFail) <- readIORef selfAnyCardCountRef
      ownFails <- readIORef selfAnyCardFailRef
      let lvls = Map.elems selfRes
      putStrLn $ "[SELFTEX-OWN] f=" ++ show frameCount
              ++ " full=" ++ show (length (filter (<= 0) lvls)) ++ " half=" ++ show (length (filter (== 1) lvls))
              ++ " lower=" ++ show (length (filter (> 1) lvls)) ++ " px=" ++ show px
              ++ " asked=" ++ show ownAsk ++ " done=" ++ show ownDone ++ " later=" ++ show ownLater
              ++ " failed=" ++ show ownFail
              ++ " holding=" ++ show (Map.size ownFails) ++ " underway=" ++ show (Set.size inflight)
              ++ " card=" ++ (if refitGate then "nvidia" else "other")
              ++ " anycard=" ++ (if selfTexAnyCardEnabled then "1" else "0")
              ++ " room=" ++ (if sharpenOk then "1" else "0")
      hFlush stdout
      when (drift > 0) $ do
        let m = "[SELFTEX-RECOVER-ORACLE] DRIFT f=" ++ show frameCount
                ++ " missing=" ++ show nMissing ++ " short=" ++ show nShort ++ " extra=" ++ show nExtra
                ++ (if selfTexRecoverNegctl then " [NEGCTL — expected]" else "")
        putStrLn m; hPutStrLn stderr m; hFlush stdout; hFlush stderr
  -- [SharpenSkip] (2026-06-09, the resisting brick wall): every ~120 frames dump
  -- the full quality-state of the NEAREST known-distance decoded textures, so a
  -- specific "this near surface won't sharpen" report names its blocker directly:
  -- cur=0 + small native = CONTENT-LIMITED source (no machinery can fix it);
  -- tgt>=cur = target math; cooled=False = cooldown. Telemetry-class (3 lines /
  -- 120 frames when sharpen is eligible).
  -- 2026-11-06 (lane-HP, Envy [ecd553] alpha MUST): j2c= used to come from a WHOLE
  -- readRefitJ2C of each row's J2C, i.e. up to 3 disk reads on hs-render (this pass
  -- runs from the evict pass) only to print a bool. On a stalled volume a log line
  -- could hold the frame. It prints "-" now, with no read and no stat (a
  -- doesFileExist would still be periodic file I/O on hs-render). It also stops
  -- inflating texRefitReadRef, which counted these probe reads as refit re-reads.
  -- 2026-06-10: fire regardless of sharpenOk — when the gate is CLOSED is exactly
  -- when "why is this near surface coarse" needs answering (run-2: fast pinned 89%,
  -- above even the 0.88 ceiling, so the gated version never printed).
  when (texSharpenEnabled && vramResidencyEnabled && frameCount `mod` 120 == 0) $ do
    let nearest = take 3 (sortOn (\(_, _, dsq) -> dsq)
          [ (uuid, curDiscard, distSqF)
          | (uuid, curDiscard) <- Map.toList decoded
          , not (Set.member uuid selfTexUUIDs)
          , Just distSqF <- [Map.lookup uuid distMap]
          ])
    flip mapM_ nearest $ \(uuid, curDiscard, distSqF) -> do
      let ndim   = nativeDimOf uuid curDiscard
          orad   = Map.findWithDefault 0 uuid sizeMap
          target = refitTargetOn ndim orad distSqF
      putStrLn $ "[SharpenSkip] " ++ take 8 (uuidToString uuid)
              ++ " cur=" ++ show curDiscard ++ " tgt=" ++ show target
              ++ " native=" ++ show ndim
              ++ " rad=" ++ show (round orad :: Int)
              ++ " d2=" ++ show (round distSqF :: Int)
              ++ " cooled=" ++ show (cooledOut uuid)
              ++ " j2c=-"   -- not probed: see the 2026-11-06 note above
    hFlush stdout
  -- (per-side counts, t2 candidate-prep ticks, t3 decode/upload ticks). Deltas are 0
  -- when 'epNowT' is the off-path 'pure 0' (OPENGIRL_EVICT_PROFILE2 off).
  pure ((nDemote, nSharpen, nSelfBake), t2b - t2a, t3b - t2b)

-- | Get cache stats: (decoded, failed, downloading).
{-# INLINE textureCacheStats #-}
textureCacheStats :: TextureCache -> IO (Int, Int, Int)
textureCacheStats tc = do
  d <- readIORef (tcDecoded tc)
  f <- readIORef (tcFailed tc)
  a <- atomically $ readTVar (tcDownloads tc)
  pure (d, f, a)

-- | On-disk J2C cache effectiveness: @(hits, misses)@.
--
-- Added 2026-08-01 as the prerequisite gauge for the on-disk cache cap (task #35).
-- 'tcDiskHits' had been counting since the disk cache existed with no reader anywhere
-- in the tree; this is that reader, plus the denominator that makes it a RATE rather
-- than a level. An eviction policy is judged by what it does to this ratio, so the
-- ratio has to be observable BEFORE the policy ships -- otherwise the cap's own
-- regression test has no instrument, and a "no regression" verdict would be a zero
-- from a dead gauge rather than a measurement.
--
-- Deliberately a SEPARATE reader rather than widening 'textureCacheStats': that
-- function is a 3-tuple with three call sites plus a drop-in re-export in
-- "Texture.WorkerClient", and this module already establishes (see RETAINER-CENSUS
-- below) that adding a read-only reader beside it is cheaper than changing its shape.
--
-- Raw counters, NOT a pre-divided percentage: both terms are wanted separately at the
-- call site (a session with 4 hits and 1 miss and one with 4,000 and 1,000 share a
-- ratio and mean different things), and a rate computed here would hide a zero
-- denominator behind a NaN.
{-# INLINE textureDiskStats #-}
textureDiskStats :: TextureCache -> IO (Int, Int)
textureDiskStats tc = do
  h <- readIORef (tcDiskHits tc)
  m <- readIORef (tcDiskMiss tc)
  pure (h, m)

-- | RETAINER-CENSUS (2026-07-27): ELEMENT COUNTS of this module's long-lived
-- per-UUID containers, for the @[RETAINER-CENSUS]@ line in
-- "Viewer.Frame.PerfTrace".
--
-- WHY IT LIVES HERE: 'TextureCache' is exported ABSTRACT (see the module header
-- export list — @TextureCache@, no @(..)@), so no field accessor typechecks
-- outside this module. Adding one read-only reader beside 'textureCacheStats' is
-- strictly cheaper than widening the type's surface, and keeps every field
-- private exactly as before.
--
-- WHY COUNTS, NOT BYTES: a byte estimate of a @Map LLUUID Double@ requires
-- assuming a per-node overhead and a payload size, and both assumptions have
-- been wrong before. @Map.size@ / @Set.size@ are O(1) for @Data.Map@ /
-- @Data.Set@ (the count is stored in the node), so this is O(containers), not
-- O(elements) — no traversal, no allocation, safe at any cadence.
--
-- WHAT EACH ONE MEANS FOR THE +629 MB/2h PARKED RATCHET (delete-site audit,
-- 2026-07-27 — every mutation site in this file was enumerated):
--
--   texDiscard   'tcDecodedDiscardRef'. One entry per texture ever successfully
--                uploaded ('recordDecodedDiscard', gated on the DEFAULT-ON
--                'texRefitEnabled'). Its two per-key deletes both sit on
--                ranged-fetch paths ('prefixFailFallback' /
--                'scheduleRefineRefetch') which are DEFAULT-OFF
--                ('texPrefixBytes' == 0 unless OPENGIRL_TEX_PREFIX_KB is set),
--                so in the shipped configuration this map is INSERT-ONLY and is
--                emptied only by teleport. Engine-side VRAM eviction has no hook
--                here. PRIME SUSPECT.
--   texRefitCd   'tcRefitCooldownRef'. INSERT-ONLY in every configuration —
--                there is no per-key delete anywhere, by design ("missing key =
--                evicted = moot"). Only a teleport empties it. PRIME SUSPECT.
--   texAttempt   'tcAttempts'. Deleted on upload SUCCESS only, so a UUID that
--                fails permanently is retained for the whole session.
--                (REJECTED as a separate row: 'tcRetryReady'. It has the same
--                insert sites and the same success-only delete site as
--                'tcAttempts', so it is a duplicate signal, not an independent
--                one. Its MESH counterpart 'mcRetryReady' is NOT a duplicate —
--                that one has no delete at all — and is carried in
--                'meshCacheCensus'.)
--   texInflight  'tcInflightSince'. NEGATIVE CONTROL, not a suspect: it is
--                bracketed by 'finally' on every fetch and additionally reaped
--                at 60 s, so it is bounded by the in-flight count. If this one
--                climbs too, the defect is not per-container retention but
--                something wider, and the whole census should be re-read in that
--                light.
textureCacheCensus :: TextureCache -> IO [(String, Int)]
textureCacheCensus tc = do
  disc  <- Map.size <$> readIORef (tcDecodedDiscardRef tc)
  cool  <- Map.size <$> readIORef (tcRefitCooldownRef tc)
  att   <- Map.size <$> readTVarIO (tcAttempts tc)
  infl  <- Map.size <$> readIORef (tcInflightSince tc)
  pure [ ("texDiscard", disc)
       , ("texRefitCd", cool)
       , ("texAttempt", att)
       , ("texInflight", infl)
       ]
{-# INLINE textureCacheCensus #-}

-- | The viewer is closing: nothing that still waits in a queue is fetched, read or decoded any more. A fetch that has
-- started ends by itself.
{-# INLINE dropWaitingTextures #-}
dropWaitingTextures :: TextureCache -> IO ()
dropWaitingTextures tc = atomically $ do
  writeTVar (tcNeededQueue tc) []
  writeTVar (tcEnvironmentQueue tc) []
  writeTVar (tcRefitQueue tc) []

-- | Clear all texture cache entries and reset counters.
-- Called on teleport to allow GPU texture cleanup.
-- C1 (cache-lineage migration): returns [] — the engine owns GPU-handle destruction
-- on TP (Renderer_TextureClearAll's synchronous ImagePool drain), and the dead
-- CEUploaded list is gone (both callers `_ <-` discard it). Also clears the engine
-- claim set (rendererTextureClearClaims; the engine's Renderer_TextureClearAll also
-- clears — double-clear is idempotent + cheap, kept so a future non-Haskell TP path
-- stays covered) and drops the worker-only tcEntries CEFailed map.
-- Note: disk cache is NOT cleared — textures persist across TPs for fast revisit loading.
{-# INLINE clearTextureCache #-}
clearTextureCache :: TextureCache -> IO [LLUUID]
clearTextureCache tc = do
  -- Bump generation: in-flight downloads from old sim will see stale gen and discard results
  atomicModifyIORef' (tcGeneration tc) (\g -> (g + 1, ()))
  atomically $ do
    writeTVar (tcDownloads tc) 0
    writeTVar (tcBakeInflight tc) Map.empty  -- BAKE-ADMIT: old region's bake slots; the
                                             -- stale-gen forks still delete their own key
                                             -- on exit, which is a harmless no-op
    writeTVar (tcAttempts tc) Map.empty
    writeTVar (tcNeededQueue tc) []   -- texture pump: drop the old region's queue on TP
    writeTVar (tcEnvironmentQueue tc) [] -- EEP: discard prior-region celestial requests
    writeTVar (tcEnvironmentWanted tc) Set.empty
    writeTVar (tcRefitQueue tc) []    -- t3 async-refit: drop old region's refit jobs (gen guard also catches in-flight)
    RDQ.demoteClearQueued refitDemoteQ >> pure ()  -- [REFIT-DEMOTE] FIX 1: queued demotes leave the in-flight
                                             -- count with the queue; started ones drop in their worker's
                                             -- finally (the gen guard moots them)
  writeIORef (tcStickyRef tc) []              -- [TEXQ-MERGE] the old region's priority items go with its queue
  writeIORef blurPendingRef Map.empty         -- [BLURFIX] parked engine levels belong to the old region's images
  writeIORef texQPrioWantedRef Set.empty      -- [TEXQ] census sets (leg-only) follow the queue
  writeIORef texQLastFullRef Set.empty
  rendererTextureClearClaims                  -- C1: defensive engine claim-set clear (idempotent)
  rendererTextureClearFailed                  -- C4: drop the engine terminal-FAILED set on TP
                                              -- (the engine's Renderer_TextureClearAll also clears)
  writeIORef (tcDecoded tc) 0
  writeIORef (tcFailed tc) 0
  writeIORef (tcInflightSince tc) Map.empty  -- texture pump: clear reaper/backoff state
  writeIORef (tcRetryReady tc) Map.empty
  writeIORef uplRejectHoldRef Map.empty       -- [UPLREJECT-HOLD] old region's holds are gone
  writeIORef (tcDecodedDiscardRef tc) Map.empty  -- RE-FIT: old region's residency is gone
  writeIORef (tcRefitCooldownRef tc) Map.empty
  writeIORef selfAnyCardFailRef Map.empty        -- [SELFTEX-ANYCARD] a new place starts with short waits again
  writeIORef refitInFlightRef Set.empty          -- t3 async-refit: queued jobs dropped above,
                                                 -- so their in-flight uuids must be released too
                                                 -- (else they'd block re-selection forever)
  -- Ranged fetch: tcPartialRef/tcForceFullRef are deliberately NOT cleared —
  -- they mirror the disk cache (which also survives TP): a prefix on disk is
  -- still a prefix in the new region, and a pending force-full intent stays valid.
  pure []

-- C1 (cache-lineage migration): runTexBooksAudit + texBooksHealEnabled +
-- lookupTextureDimensions are RETIRED. The audit existed to detect the
-- book(CEUploaded, queue-time) vs engine(m_textureMap, completion-time) divergence
-- and heal it; with CEUploaded deleted (the engine is the single source of truth for
-- RESOLVED — C0) that divergence class is structurally impossible, so there is
-- nothing to audit or heal. lookupTextureDimensions read the retired tcDimensions
-- TVar (debug-only display) — callers now read engine resolution directly.

-- | Snapshot the set of texture UUIDs that have FINISHED loading — either uploaded
-- (CEUploaded) or terminally failed (CEFailed). Excludes CEDownloading (still in
-- flight). Used by the draw loop's don't-show-untextured gate: an object is shown
-- once any of its textures is "resolved", so a failed/403 texture never permanently
-- hides the object (it just shows untextured once the download definitively gives up).
-- C0 (cache-lineage migration, 2026-06-17): the "resolved" half is now read
-- ENGINE-AUTHORITATIVE. The uploaded set comes from 'rendererSnapshotResolvedTextures'
-- (the engine m_textureMap = UUIDs with a resident GPU handle), NOT the lagging
-- tcEntries CEUploaded shadow (written at QUEUE time, before the GPU upload — the
-- "ghost" divergence class runTexBooksAudit exists to diagnose). The terminal-FAIL
-- set stays Haskell-side (CEFailed; the engine doesn't track fail reasons) and is
-- UNIONED in so a 403/broken texture still counts as "resolved" for the don't-show-
-- untextured gate (the failed-exemption — an object shows untextured once its
-- download definitively gives up). Reading the engine map directly makes a
-- resolved-set ghost (book says uploaded, engine has nothing) structurally
-- impossible. Cost: one bulk FFI shared-lock copy + a CEFailed fold (cheap; the
-- prior version did the full-map fold anyway).
snapshotResolvedTextures :: TextureCache -> IO (Set.Set LLUUID)
snapshotResolvedTextures _tc = do
  -- Engine-authoritative UPLOADED set (raw 16-byte UUIDs → LLUUID).
  uploadedBytes <- rendererSnapshotResolvedTextures
  let uploaded = Set.fromList (map LLUUID uploadedBytes)
  -- C4 cache-migration: the terminal-FAIL set (the failed-exemption) is now the engine
  -- terminal-FAILED set (rendererSnapshotFailedTextures), NOT the retired tcEntries
  -- CEFailed fold. UNIONED in so a 403/broken texture still counts as "resolved" for the
  -- don't-show-untextured gate (an object shows untextured once its download gives up).
  failedBytes <- rendererSnapshotFailedTextures
  let withFailed = Set.union uploaded (Set.fromList (map LLUUID failedBytes))
  pure $! withFailed

-- | Snapshot the set of texture UUIDs that have TERMINALLY FAILED (CEFailed) —
-- the download/decode definitively gave up. Used by the don't-show-untextured
-- gate as the FAILED-EXEMPTION: a 403/broken texture must never permanently hide
-- its object, so once it fails the object may show untextured. Deliberately
-- EXCLUDES CEUploaded — that signal means "the cache finished downloading" which
-- fires BEFORE the engine actually uploads the texture to the GPU (the 1bf2b9b
-- "too-early" trap). The gate's "is it actually visible" test uses
-- 'rendererLookupTexture' (engine GPU residency) instead; this set only answers
-- "has it terminally given up".
snapshotFailedTextures :: TextureCache -> IO (Set.Set LLUUID)
snapshotFailedTextures _tc = do
  -- C4 cache-migration: the terminal-FAILED set is engine-owned now (the retired
  -- tcEntries CEFailed map). One bulk FFI snapshot → LLUUID set.
  failedBytes <- rendererSnapshotFailedTextures
  pure $! Set.fromList (map LLUUID failedBytes)
