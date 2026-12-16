{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | OpenGirl-side geometry-export hook for the Firestorm-replay-oracle arc.
--
-- M2-B (skeleton): FFI smoke-test + per-mesh JSONL writer. Real Vulkan
-- readback ships in M2-C; the engine stub currently returns
-- width=height=0 (no data) and this module degrades to a no-op dump
-- that produces an empty metadata file. Hooked from OpenGirl.hs via
-- 'triggerOracleExport' against the @OPENGIRL_GEOMETRY_ORACLE_DIR@ env var.
--
-- Design memo: @memory/project_geometry_oracle_export_design_2026-05-18.md@.
module Viewer.GeometryOracle
  ( -- * Configuration
    OracleConfig(..)
  , OracleFormat(..)
  , defaultOracleConfig
  , readOracleConfigFromEnv
    -- * Data types
  , MeshOracleDump(..)
  , OracleExportResult(..)
  , HashResolver
    -- * Operations
  , exportVisibleMeshGeometry
  , triggerOracleExport
  , noResolver
    -- * Patch 35 (2026-05-19): vertex-mode emit (mesh-asset-static class)
  , OracleVertexEmit(..)
  , triggerOracleVertexExport
    -- * Phase 4 (2026-05-20): terrain heightmap emit
  , TerrainSnapshot(..)
  , triggerOracleTerrainExport
  ) where

import qualified Data.Map.Strict as Map
import LLCommon.UUID (LLUUID, uuidToString)

import Control.Exception (SomeException, catch, finally, try)
import Control.Monad (foldM, forM, forM_, when)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.List (foldl', sortOn)
import Data.Ord (Down(..))
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word32, Word64)
import Foreign.C.Types (CFloat(..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek, peekElemOff)
import qualified Data.Vector.Storable as VS
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (BufferMode(..), IOMode(..), hPutStrLn, hSetBuffering, stderr, withFile)
import System.IO.Unsafe (unsafePerformIO)

import qualified Renderer.FFI as RFFI

-- | Resolver from mesh-hash to (object UUID, mesh class). Supplied by
-- OpenGirl.hs at trigger time from the current scene snapshot. Phase 2
-- (2026-05-19): replaces the empty-uuid + unknown-class placeholders with
-- real values derived from soFullID + soPCode + soMeshID.
type HashResolver = Map.Map Word32 (LLUUID, String)

-- | A no-op resolver — emits empty UUID + "unknown" class. For paths that
-- can't easily get the scene snapshot (legacy callers, smoke tests).
noResolver :: HashResolver
noResolver = Map.empty

-- | Patch 13 (2026-05-19): world-frame origin offset added to every
-- emitted position. OpenGirl's G-buffer position is engine-frame
-- (slToEngine basis). When the caller passes the slToEngine'd
-- region-origin, every centroid / bbox / sample gets shifted to
-- world-global frame.
type WorldOrigin = (Float, Float, Float)

-- | Zero offset — pre-Patch-13 engine-frame output preserved.
zeroOrigin :: WorldOrigin
zeroOrigin = (0, 0, 0)

-- | Schema version emitted by this writer.
-- Patch 32 [BUGFIX-FROM-EMPIRICAL-PATCH26-FALSIFIER]: bump 0.1 → 0.2
-- bundling pcap_frame_num emit + (deferred) LOD-tagging per
-- C/+A/+AgentName joint ratification 2026-05-19. Patch 18 regex
-- on the consumer side already accepts v0.X for any 0.\d+; legacy
-- v0.1 dumps remain readable.
schemaVersion :: String
schemaVersion = "0.2"

-- | Source identifier baked into every schema header. Always "opengirl"
-- for this module; the Firestorm-side patch 06 emits "firestorm".
sourceTag :: String
sourceTag = "opengirl"

-- | Sampling primitive — opengirl uses per-pixel G-buffer readback.
-- The Firestorm-side patch emits "vertex" (CPU-transformed source vertices).
modeTag :: String
modeTag = "pixel"

-- | Wall-clock nanoseconds since UNIX epoch.
wallTsNanos :: IO Word64
wallTsNanos = do
  s <- getPOSIXTime
  pure (round (realToFrac s * 1.0e9 :: Double))

-- | Output serialization format for the dump file(s).
data OracleFormat
  = JsonLines  -- ^ One header + per-mesh records, line-delimited
  | Binary     -- ^ M2-C+ extension; not yet implemented
  deriving (Show, Eq)

-- | Where + how to dump.
data OracleConfig = OracleConfig
  { ocOutputDir  :: !FilePath
  , ocFormat     :: !OracleFormat
  , ocFilterHash :: !(Maybe Word32)
    -- ^ @Just h@ — export only mesh hash @h@. @Nothing@ — all visible.
  , ocMaxMeshes  :: !Int
    -- ^ Hard cap on per-trigger output count (prevents runaway dumps).
  }
  deriving (Show, Eq)

-- Fix 2 (2026-05-19 T1): raise ocMaxMeshes default 256 → 1024 to close
-- small-pixel-share coverage gaps surfaced via yeuph annotation workflow
-- (UUID 1aa8a067 'benchframe' fell below 256-cap threshold despite being
-- visible + yeuph-relevant). 4× dump size acceptable per A/ T1 plan.
-- Pure-prim coverage (soMeshID=Nothing) deferred to dedicated arc.
defaultOracleConfig :: FilePath -> OracleConfig
defaultOracleConfig dir = OracleConfig
  { ocOutputDir  = dir
  , ocFormat     = JsonLines
  , ocFilterHash = Nothing
  , ocMaxMeshes  = 1024
  }

-- | One mesh's geometry dump.
data MeshOracleDump = MeshOracleDump
  { modMeshHash   :: !Word32
  , modFrameNum   :: !Word64
  , modPixelCount :: !Int
  , modPositions  :: !(VS.Vector Float)
    -- ^ Flat XYZ XYZ XYZ ... ; length = pixelCount * 3
  , modAvgX       :: !Float
  , modAvgY       :: !Float
  , modAvgZ       :: !Float
  }
  deriving (Show, Eq)

-- | Result of a trigger event.
data OracleExportResult
  = OracleSuccess !Int !FilePath
    -- ^ @count, manifest-path@ — count meshes dumped, manifest file path
  | OracleNoData !String
    -- ^ Skeleton mode (engine stub returned width=0)
  | OracleFailed !String
    -- ^ Hard error (FFI return non-zero, write-failure, etc.)
  deriving (Show, Eq)

#ifndef BG_DEV_TOOLS
-- [DEVTOOLS] user flavor: the geometry oracle exists only in the dev flavor (cabal
-- -f +dev-tools -> BG_DEV_TOOLS). The config read answers Nothing (the dev build's answer
-- when OPENGIRL_GEOMETRY_ORACLE_DIR is unset), so no trigger is reached; the triggers are
-- no-op stubs so none of the readback / JSONL writer code is compiled in.
{-# INLINE readOracleConfigFromEnv #-}
readOracleConfigFromEnv :: IO (Maybe OracleConfig)
readOracleConfigFromEnv = pure Nothing

{-# INLINE exportVisibleMeshGeometry #-}
exportVisibleMeshGeometry :: OracleConfig -> Word64 -> HashResolver -> WorldOrigin
                          -> Maybe Word32 -> IO OracleExportResult
exportVisibleMeshGeometry _ _ _ _ _ = pure (OracleNoData "user build")

{-# INLINE triggerOracleExport #-}
triggerOracleExport :: IORef Word64 -> OracleConfig -> HashResolver -> WorldOrigin
                    -> Maybe Word32 -> IO ()
triggerOracleExport _ _ _ _ _ = pure ()
#else
-- | Read 'OracleConfig' from environment.
--
-- @OPENGIRL_GEOMETRY_ORACLE_DIR@ — output directory. If unset, returns Nothing.
readOracleConfigFromEnv :: IO (Maybe OracleConfig)
readOracleConfigFromEnv = do
  mDir <- lookupEnv "OPENGIRL_GEOMETRY_ORACLE_DIR"
  pure (defaultOracleConfig <$> mDir)

-- | Export the full visible-mesh-set's geometry per current 'OracleConfig'.
--
-- M2-B: calls FFI; engine stub returns w=h=0; this function detects that
-- and returns 'OracleNoData' with a clear reason. Real per-mesh dumps land
-- in M2-C once the engine readback is implemented.
exportVisibleMeshGeometry :: OracleConfig -> Word64 -> HashResolver -> WorldOrigin
                          -> Maybe Word32  -- Patch 32: pcap_frame_num
                          -> IO OracleExportResult
exportVisibleMeshGeometry cfg frameNum resolver worldOrigin mPcapFrame = do
  ioRes <- try $ alloca $ \widthPtr -> alloca $ \heightPtr -> do
    -- M2-B probe-only call: pass nullptr for the data buffers; engine stub
    -- ignores them and just reports dimensions.
    rc <- RFFI.rendererReadbackGBufferPositionHash nullPtr nullPtr widthPtr heightPtr
    w  <- peek widthPtr
    h  <- peek heightPtr
    pure (rc, w, h)
  case ioRes of
    Left (e :: SomeException) ->
      pure $ OracleFailed ("FFI exception: " <> show e)
    Right (rc, w, h)
      | rc /= 0 ->
          pure $ OracleFailed ("engine returned rc=" <> show (fromIntegral rc :: Int))
      | w == 0 || h == 0 ->
          pure $ OracleNoData "engine stub (M2-B): real readback ships in M2-C"
      | otherwise ->
          -- Future M2-C path: allocate w*h*12 + w*h*4 bytes, call FFI a
          -- second time with real pointers, decode per-mesh, write JSONL.
          performFullReadbackAndWrite cfg frameNum (fromIntegral w) (fromIntegral h) resolver worldOrigin mPcapFrame

-- | M2-C: allocate buffers, call FFI for real readback, census unique hashes,
-- write census line to manifest. Per-mesh dump files with full position lists
-- + bbox/avg are M2-D scope.
performFullReadbackAndWrite :: OracleConfig -> Word64 -> Int -> Int -> HashResolver
                            -> WorldOrigin
                            -> Maybe Word32  -- Patch 32: pcap_frame_num
                            -> IO OracleExportResult
performFullReadbackAndWrite cfg frameNum w h resolver worldOrigin mPcapFrame
  | w <= 0 || h <= 0 = pure $ OracleFailed ("invalid dims " <> show w <> "x" <> show h)
  | otherwise = do
      let pixelCount = w * h
          posBytes   = pixelCount * 12   -- 3 floats per pixel
          hashBytes  = pixelCount * 4    -- 1 uint32 per pixel
      ioRes <- try $
        allocaBytes posBytes  $ \posBufBytes ->
        allocaBytes hashBytes $ \hashBufBytes ->
        alloca $ \widthPtr -> alloca $ \heightPtr -> do
          let posBuf  = castPtr posBufBytes  :: Ptr CFloat
              hashBuf = castPtr hashBufBytes :: Ptr Word32
          rc <- RFFI.rendererReadbackGBufferPositionHash posBuf hashBuf widthPtr heightPtr
          if rc /= 0
            then pure $ Left ("FFI rc=" <> show (fromIntegral rc :: Int))
            else Right <$> processReadback cfg frameNum w h posBuf hashBuf resolver worldOrigin mPcapFrame
      case ioRes of
        Left (e :: SomeException) -> pure $ OracleFailed ("exception: " <> show e)
        Right (Left err)          -> pure $ OracleFailed err
        Right (Right result)      -> pure result

-- | Maximum positions sampled per mesh in the per-mesh dump file. Capping
-- bounds total disk write to ~ocMaxMeshes * 32KB even for highly-covered
-- viewports. Real meshes have ~10^4-10^6 pixels at 1920x1080; 1024 samples
-- give enough geometry for bbox/centroid signature without runaway file size.
maxSamplesPerMesh :: Int
maxSamplesPerMesh = 1024

-- | Census + per-mesh dump from the readback. M2-C/D scope.
--
-- v0.1 schema (Phase 1): emits @schema_version@, @source@, @mode@,
-- @wall_ts@, @pcap_frame_num@ (null), @baseline_correct@ (null
-- pre-Phase-5). Phase 2 (2026-05-19): emits real @uuid@ + @mesh_class@
-- from the supplied 'HashResolver' (built from the scene snapshot by
-- the OpenGirl.hs caller at trigger time).
processReadback :: OracleConfig -> Word64 -> Int -> Int
                -> Ptr CFloat -> Ptr Word32 -> HashResolver -> WorldOrigin
                -> Maybe Word32  -- Patch 32: pcap_frame_num from NetReplay.replayCurrentFrameIdx
                -> IO OracleExportResult
processReadback cfg frameNum w h posBuf hashBuf resolver worldOrigin mPcapFrame = do
  let pixelCount = w * h
  -- F5 [PERF-FROM-SWARM-WAVE-3] (2026-05-19): two-pass count-then-fill
  -- replaces the per-pixel IORef + IntMap.insertWith (cons-cell hot loop)
  -- that allocated ~50-100 MB of intermediate IntMap nodes + lists per
  -- tick. Pass 1 builds counts only; pass 2 builds index lists for the
  -- top-N hashes only — skipping the 90%+ of unique hashes that don't
  -- make the cut. Strict foldM accumulator avoids thunk buildup.
  let countStep :: IntMap.IntMap Int -> Int -> IO (IntMap.IntMap Int)
      countStep acc i = do
        rawH <- peekElemOff hashBuf i
        if rawH == 0
          then pure acc
          else pure $! IntMap.insertWith (+) (fromIntegral rawH) 1 acc
  counts <- foldM countStep IntMap.empty [0 .. pixelCount - 1]
  -- Wave 5b Finding #2 (HIGH-fragile, currently safe): force strictness
  -- on the cross-pass dataflow. foldM result is implicitly forced before
  -- the next monadic step, but the let-bound `sortedTopN`/`topLines`/
  -- `topHashes` are lazy and a future refactor moving them into a `where`
  -- block could break pass-2's implicit precondition. Bang-patterns make
  -- the strictness contract explicit + grep-able.
  let !uniqueCount = IntMap.size counts
      !sortedTopN  = take (ocMaxMeshes cfg)
                  $ sortOn (Down . snd)
                  $ IntMap.toList counts
      !topLines    = case ocFilterHash cfg of
                      Just h0 -> filter ((== fromIntegral h0) . fst) sortedTopN
                      Nothing -> sortedTopN
      !topHashes   = IntMap.fromList [(h0, ()) | (h0, _) <- topLines]
      -- F5 pass 2: collect indices for top-N hashes ONLY. Pre-cons into
      -- reversed [Int]; non-top hashes are skipped entirely.
      collectStep :: IntMap.IntMap [Int] -> Int -> IO (IntMap.IntMap [Int])
      collectStep acc i = do
        rawH <- peekElemOff hashBuf i
        if rawH == 0
          then pure acc
          else let hk = fromIntegral rawH
               in if IntMap.member hk topHashes
                    then pure $! IntMap.insertWith (\_n old -> let !xs = i : old in xs) hk [i] acc
                    else pure acc
  indexMap <- foldM collectStep IntMap.empty [0 .. pixelCount - 1]
  createDirectoryIfMissing True (ocOutputDir cfg)
  wallTs <- wallTsNanos
  let censusPath = ocOutputDir cfg </> "frame_" <> show frameNum <> "_census.jsonl"
      -- Patch 32: emit pcap_frame_num field with actual value when in replay-mode,
      -- null otherwise. Consumer-side Patch 30-followup uses this as PRIMARY
      -- match key (with wall_ts as Patch 30 secondary).
      pcapFrameField = case mPcapFrame of
        Just pf -> ",\"pcap_frame_num\":" <> show pf
        Nothing -> ",\"pcap_frame_num\":null"
  withFile censusPath WriteMode $ \fh -> do
    -- Patch 23-haskell [BUGFIX-FROM-SWARM-WAVE-7F] HIGH #4: line-buffer
    -- the JSONL output so a mid-emit crash produces a parseable prefix
    -- rather than a 0-byte / truncated-line file. Default text-mode
    -- buffering on Win32 is block-buffered for regular files.
    hSetBuffering fh LineBuffering
    hPutStrLn fh ("{\"schema\":\"geometry-oracle-census-v0.2\""
                  <> ",\"schema_version\":\"" <> schemaVersion <> "\""
                  <> ",\"source\":\"" <> sourceTag <> "\""
                  <> ",\"mode\":\"" <> modeTag <> "\""
                  <> ",\"frame\":" <> show frameNum
                  <> ",\"wall_ts\":" <> show wallTs
                  <> pcapFrameField
                  <> ",\"viewport\":[" <> show w <> "," <> show h <> "]"
                  <> ",\"unique_keys\":" <> show uniqueCount
                  <> ",\"reported\":" <> show (length topLines)
                  <> ",\"baseline_correct\":null}")
    mapM_ (\(h0, n) ->
            let (uuidStr, meshCls) = resolveHash (fromIntegral h0) resolver
            in hPutStrLn fh ("{\"uuid\":\"" <> uuidStr <> "\""
                             <> ",\"hash\":" <> show h0
                             <> ",\"pixel_count\":" <> show n
                             <> ",\"mesh_class\":\"" <> meshCls <> "\"}"))
          topLines
  -- Per-mesh dump: bbox + centroid + sampled positions for each top-N hash.
  forM_ topLines $ \(h0, pixelN) -> do
    let indices = IntMap.findWithDefault [] h0 indexMap
        (uuidStr, meshCls) = resolveHash (fromIntegral h0) resolver
    writeMeshDumpFile cfg frameNum w h h0 pixelN indices posBuf wallTs uuidStr meshCls worldOrigin mPcapFrame
  pure $ OracleSuccess uniqueCount censusPath

-- | Look up the (UUID string, mesh-class) for a mesh-hash via the resolver.
-- Returns ("", "unknown") if the hash isn't in the map.
resolveHash :: Word32 -> HashResolver -> (String, String)
resolveHash h r = case Map.lookup h r of
  Just (u, c) -> (uuidToString u, c)
  Nothing     -> ("", "unknown")

-- | Stride-sample a list down to N elements. Preserves order; deterministic.
strideSample :: Int -> [a] -> [a]
strideSample n xs
  | n <= 0 = []
  | len <= n = xs
  | otherwise = [x | (i, x) <- zip [0 :: Int ..] xs, i `mod` k == 0]
  where
    len = length xs
    k   = max 1 (len `div` n)

-- | Compute bbox + centroid sum over a full pixel-index list (no sampling —
-- statistics use all pixels for accuracy).
computeBboxCentroid :: Ptr CFloat -> [Int]
                    -> IO ((Float, Float, Float), (Float, Float, Float), (Float, Float, Float))
computeBboxCentroid posBuf indices = do
  let inf = 1.0 / 0.0 :: Float
      initial = ((inf, inf, inf), (-inf, -inf, -inf), (0.0, 0.0, 0.0))
  (mn, mx, sm) <- foldM step initial indices
  let n = max 1 (fromIntegral (length indices) :: Float)
      (sx, sy, sz) = sm
      centroid = (sx / n, sy / n, sz / n)
  pure (mn, mx, centroid)
  where
    step ((mnx, mny, mnz), (mxx, mxy, mxz), (sx, sy, sz)) i = do
      x <- realToFrac <$> peekElemOff posBuf (i * 3 + 0)
      y <- realToFrac <$> peekElemOff posBuf (i * 3 + 1)
      z <- realToFrac <$> peekElemOff posBuf (i * 3 + 2)
      pure ((min mnx x, min mny y, min mnz z),
            (max mxx x, max mxy y, max mxz z),
            (sx + x, sy + y, sz + z))

-- | Read a single (x, y, z) triple at pixel index i from the FFI position buffer.
readPosAt :: Ptr CFloat -> Int -> IO (Float, Float, Float)
readPosAt posBuf i = do
  x <- realToFrac <$> peekElemOff posBuf (i * 3 + 0)
  y <- realToFrac <$> peekElemOff posBuf (i * 3 + 1)
  z <- realToFrac <$> peekElemOff posBuf (i * 3 + 2)
  pure (x, y, z)

-- | Write per-mesh dump JSONL: header line with stats + N position lines.
--
-- v0.1 schema fields: @uuid@ + @mesh_class@ resolved at trigger time
-- via 'HashResolver' (Phase 2). @vertex_count@ null (pixel-mode does
-- not track source vertex count), @baseline_correct@ null (Phase-5
-- substrate).
writeMeshDumpFile :: OracleConfig -> Word64 -> Int -> Int -> Int -> Int -> [Int]
                  -> Ptr CFloat -> Word64 -> String -> String -> WorldOrigin
                  -> Maybe Word32  -- Patch 32: pcap_frame_num
                  -> IO ()
writeMeshDumpFile cfg frameNum w h hashVal pixelN indices posBuf wallTs uuidStr meshCls worldOrigin mPcapFrame = do
  ((mnx0, mny0, mnz0), (mxx0, mxy0, mxz0), (cx0, cy0, cz0)) <- computeBboxCentroid posBuf indices
  let (ox, oy, oz) = worldOrigin
      (mnx, mny, mnz) = (mnx0 + ox, mny0 + oy, mnz0 + oz)
      (mxx, mxy, mxz) = (mxx0 + ox, mxy0 + oy, mxz0 + oz)
      (cx, cy, cz)    = (cx0 + ox, cy0 + oy, cz0 + oz)
  let sampledIndices = strideSample maxSamplesPerMesh indices
      sampledN = length sampledIndices
  sampledPos0 <- forM sampledIndices (readPosAt posBuf)
  let sampledPos = [(x + ox, y + oy, z + oz) | (x, y, z) <- sampledPos0]
  let meshPath = ocOutputDir cfg
              </> ("mesh_" <> show hashVal <> "_frame_" <> show frameNum <> ".jsonl")
  -- Patch 32: pcap_frame_num emit value (same convention as census).
  let pcapFrameField = case mPcapFrame of
        Just pf -> ",\"pcap_frame_num\":" <> show pf
        Nothing -> ",\"pcap_frame_num\":null"
  withFile meshPath WriteMode $ \fh -> do
    -- Patch 23-haskell [BUGFIX-FROM-SWARM-WAVE-7F] HIGH #4: line-buffer.
    hSetBuffering fh LineBuffering
    hPutStrLn fh
      ("{\"schema\":\"geometry-oracle-mesh-v0.2\""
        <> ",\"schema_version\":\"" <> schemaVersion <> "\""
        <> ",\"source\":\"" <> sourceTag <> "\""
        <> ",\"mode\":\"" <> modeTag <> "\""
        <> ",\"frame\":" <> show frameNum
        <> ",\"wall_ts\":" <> show wallTs
        <> pcapFrameField
        <> ",\"uuid\":\"" <> uuidStr <> "\""
        <> ",\"hash\":" <> show hashVal
        <> ",\"viewport\":[" <> show w <> "," <> show h <> "]"
        <> ",\"pixel_count\":" <> show pixelN
        <> ",\"vertex_count\":null"
        <> ",\"sampled\":" <> show sampledN
        <> ",\"bbox_min\":[" <> show mnx <> "," <> show mny <> "," <> show mnz <> "]"
        <> ",\"bbox_max\":[" <> show mxx <> "," <> show mxy <> "," <> show mxz <> "]"
        <> ",\"centroid\":[" <> show cx <> "," <> show cy <> "," <> show cz <> "]"
        <> ",\"mesh_class\":\"" <> meshCls <> "\""
        <> ",\"baseline_correct\":null}")
    mapM_ (\(x, y, z) ->
            hPutStrLn fh
              ("[" <> show x <> "," <> show y <> "," <> show z <> "]"))
          sampledPos

-- | Fire-and-forget trigger. Idempotent-ish (per-frame counter via IORef).
--
-- v0.1 manifest schema: each line is a
-- @geometry-oracle-manifest-v0.1@ event.
--
-- Phase 2 (2026-05-19): takes a 'HashResolver' supplied by the caller from
-- the current scene snapshot. OpenGirl.hs builds this from @sceneCacheRef@
-- on each trigger via @uuidToMeshHash (soFullID so)@ for the visible set.
-- | Patch 13: trigger accepts a 'WorldOrigin' offset to add to every
-- emitted position. (0,0,0) preserves prior-frame (engine-relative)
-- output. Caller (OpenGirl.hs) supplies world-origin from current region
-- handle via fromRegionHandle + slToEngine basis swap.
-- | Patch 23-haskell [BUGFIX-FROM-SWARM-WAVE-7B] HIGH #4: re-entrancy
-- guard. Module-level IORef Bool guards triggerOracleExport against
-- concurrent invocation from the same thread (the synchronous readback
-- is ~30-100ms; if a future refactor moves the call off the render
-- thread or fires triggers faster than the readback completes, the
-- staging buffer would race). The atomic_flag-on-CPU mirror of the
-- engine-side InExportGuard pattern.
{-# NOINLINE oracleBusyRef #-}
oracleBusyRef :: IORef Bool
oracleBusyRef = unsafePerformIO (newIORef False)

triggerOracleExport :: IORef Word64 -> OracleConfig -> HashResolver -> WorldOrigin
                    -> Maybe Word32  -- Patch 32: pcap_frame_num at trigger-fire moment
                    -> IO ()
triggerOracleExport frameRef cfg resolver worldOrigin mPcapFrame = do
  -- Patch 23-haskell HIGH #4: skip if a previous trigger is mid-export.
  busy <- atomicModifyIORef' oracleBusyRef (\b -> (True, b))
  if busy
    then hPutStrLn stderr "[geometry-oracle] re-entrant trigger skipped"
    else (do
      runTrigger
     ) `finally` writeIORef oracleBusyRef False
  where
    logLine = putStrLn
    runTrigger = do
      frameNum <- atomicModifyIORef' frameRef (\n -> (n + 1, n + 1))
      result <- exportVisibleMeshGeometry cfg frameNum resolver worldOrigin mPcapFrame
      wallTs <- wallTsNanos
      -- Write manifest line. Always create the output dir on trigger so a
      -- consumer-side watcher can see new directories appear even before any
      -- per-mesh dumps land.
      createDirectoryIfMissing True (ocOutputDir cfg)
      let manifestPath = ocOutputDir cfg </> "manifest.jsonl"
      withFile manifestPath AppendMode $ \h -> do
        -- Patch 23-haskell [BUGFIX-FROM-SWARM-WAVE-7F] HIGH #4: line-buffer.
        hSetBuffering h LineBuffering
        hPutStrLn h (renderResultJson frameNum wallTs result)
      case result of
        OracleSuccess n path ->
          logLine ("[geometry-oracle] frame=" <> show frameNum
                   <> " dumped " <> show n <> " meshes -> " <> path)
        OracleNoData reason ->
          logLine ("[geometry-oracle] frame=" <> show frameNum
                   <> " no-data: " <> reason)
        OracleFailed err ->
          logLine ("[geometry-oracle] frame=" <> show frameNum
                   <> " FAILED: " <> err)

-- Trivial line-oriented JSON serializer (no Aeson dependency at the FFI
-- layer). v0.1 schema: includes schema/schema_version/source/wall_ts
-- header fields so the consumer can disambiguate cross-source manifests.
renderResultJson :: Word64 -> Word64 -> OracleExportResult -> String
renderResultJson f wallTs result = case result of
  OracleSuccess n p ->
    "{\"schema\":\"geometry-oracle-manifest-v0.1\""
    <> ",\"schema_version\":\"" <> schemaVersion <> "\""
    <> ",\"source\":\"" <> sourceTag <> "\""
    <> ",\"frame\":" <> show f
    <> ",\"wall_ts\":" <> show wallTs
    <> ",\"status\":\"success\""
    <> ",\"count\":" <> show n
    <> ",\"path\":\"" <> p <> "\"}"
  OracleNoData reason ->
    "{\"schema\":\"geometry-oracle-manifest-v0.1\""
    <> ",\"schema_version\":\"" <> schemaVersion <> "\""
    <> ",\"source\":\"" <> sourceTag <> "\""
    <> ",\"frame\":" <> show f
    <> ",\"wall_ts\":" <> show wallTs
    <> ",\"status\":\"no-data\""
    <> ",\"reason\":\"" <> reason <> "\"}"
  OracleFailed err ->
    "{\"schema\":\"geometry-oracle-manifest-v0.1\""
    <> ",\"schema_version\":\"" <> schemaVersion <> "\""
    <> ",\"source\":\"" <> sourceTag <> "\""
    <> ",\"frame\":" <> show f
    <> ",\"wall_ts\":" <> show wallTs
    <> ",\"status\":\"failed\""
    <> ",\"error\":\"" <> err <> "\"}"

-- ============================================================================
-- Patch 35 (2026-05-19): vertex-mode emit (mesh-asset-static class)
-- ============================================================================
--
-- Captures CPU-side source mesh vertices BEFORE the GPU pipeline. Scope
-- narrowed to mesh-asset-static class (soMeshID = Just _, dmIsRigged =
-- False) to avoid tessellation-divergence vs FS:
-- - Prim class: BG uses hardcoded 'cubeVertices' (24-vertex unit cube);
--   FS uses LLVolume tessellation per VolumeParams. Skipping.
-- - Rigged mesh: covered by Patch 34 separately.
-- - Avatar / Sculpt: deferred audit.
--
-- See <repo>/memory/feedback_vertex_mode_tessellation_divergence_class_2026-05-19.md
-- + feedback_vertex_mode_dump_is_pre_shader_not_pixel_truth_2026-05-19.md
-- for the methodology framing.
--
-- Caller (OpenGirl.hs) is responsible for applying per-object model
-- matrix (slToEngine basis + scale + rotation + position) + worldOrigin
-- offset to each vertex BEFORE handing to 'triggerOracleVertexExport'.
-- This module performs no further transform; it writes what it receives.

#endif

-- | A single mesh-object vertex-mode emit record. Caller pre-transforms
-- vertices to world-frame; this module emits as-is. Used by
-- 'triggerOracleVertexExport' to write per-mesh JSONL dumps in vertex
-- mode (one file per mesh per frame).
data OracleVertexEmit = OracleVertexEmit
  { oveUuid        :: !String                    -- ^ Mesh-object UUID hex (matches resolver)
  , oveHash        :: !Word32                    -- ^ Mesh hash (matches pixel-mode key)
  , oveMeshClass   :: !String                    -- ^ "static-mesh" / "rigged" / etc.
  , oveWorldVerts  :: ![(Float, Float, Float)]   -- ^ Per-vertex world-frame positions
  , oveVertexCount :: !Int                       -- ^ Source vertex count (pre-stride-sample)
  , oveLodLevel    :: !Float                     -- ^ Patch 16: LOD level emitted.
  , oveBsmApplied  :: !Bool                      -- ^ Patch 18 (2026-05-19): true if BSM
                                                 -- was applied to positions before
                                                 -- emit. BG: true for rigged class only
                                                 -- (MeshCache.hs:1215 applyBSMToVertex
                                                 -- to dmSkinnedVerts); false for static
                                                 -- class. FS: post-Patch-18 emits true
                                                 -- via mBindShapeMatrix.affineTransform.
                                                 -- diff_pipeline.py filters cross-bsm
                                                 -- pairs (--bsm-match-mandatory).
  , oveLodIndex    :: !Int                       -- ^ Patch 22 (2026-05-20): LOAD-LOD
                                                 -- index 0/1/2/3 of emitted verts.
                                                 -- BG V0: always 0 (cache stores
                                                 -- LOD0). FS: vol->getLOD(). Cross-
                                                 -- side match-mandatory via diff
                                                 -- --lod-index-match-mandatory.
  , oveLodFactor   :: !Float                     -- ^ Patch 22: lod_factor used in
                                                 -- selection (BG default 2.0 to
                                                 -- match FS sLODFactor).
  , oveCameraDistanceM :: !Float                 -- ^ Patch 22: camera-to-object
                                                 -- Euclidean dist (m) for empirical
                                                 -- drift detection vs FS.
  , oveNormalizedScale :: !(Float, Float, Float) -- ^ Path B (2026-05-20):
                                                 -- first-submesh NormalizedScale
                                                 -- parsed from LLM blob. Used for
                                                 -- cross-side blob-data-divergence
                                                 -- diagnosis. (1,1,1) means EITHER
                                                 -- absent OR explicitly default.
  , oveNormalizedScalePresent :: !Bool           -- ^ Path B: true if parsed value
                                                 -- non-(1,1,1) (definitely present);
                                                 -- false if (1,1,1) (ambiguous —
                                                 -- absent OR explicit-default).
  , oveLocalBboxMin :: !(Float, Float, Float)    -- ^ Path B-2 (2026-05-20):
                                                 -- pre-applyTransform local-frame
                                                 -- bbox min. Disambiguates κ
                                                 -- (decode-divergence) vs λ
                                                 -- (world-transform-divergence).
  , oveLocalBboxMax :: !(Float, Float, Float)    -- ^ Path B-2: pre-applyTransform
                                                 -- local-frame bbox max.
  , oveObjScale     :: !(Float, Float, Float)    -- ^ DIAGNOSTIC (2026-05-21):
                                                 -- soScaleX/Y/Z at emit time.
  , oveSoState      :: !Int                      -- ^ DIAGNOSTIC: SceneObject's
                                                 -- soState (attachment-point
                                                 -- ID for attached objects).
  , oveParentPCode  :: !Int                      -- ^ DIAGNOSTIC: parent's
                                                 -- pcode (47=avatar). If
                                                 -- parent_pcode=47 + so_state>0
                                                 -- → attachment branch fires
                                                 -- in resolveWorldTransform.
  , oveParentUUID   :: !String                   -- ^ DIAGNOSTIC: parent UUID
                                                 -- (empty for root prims).
  -- Patch 41 (autonomous-geodiff 2026-05-22): intermediate-state diagnostic
  -- for linkset-child ~10mm Z residual investigation per AgentName + C/
  -- Option-b empirical-probe. Captures intermediate state pre-world-
  -- transform so cross-side (BG vs FS) comparison can localize divergence
  -- step in per-child world composition. Companion to FS-side Patch 41
  -- (llviewerdisplay.cpp VolumeEntry additions).
  , oveChildPosLocal :: !(Float, Float, Float)   -- soPos: child's network-received
                                                 -- parent-local-frame position
  , oveParentPosWorld :: !(Float, Float, Float)  -- parent's network-received
                                                 -- world position (or 0 if root)
  , oveParentRotWorld :: !(Float, Float, Float, Float) -- parent's network-received
                                                 -- world rotation (qx, qy, qz, qw)
                                                 -- or (0,0,0,1) identity if root
  , oveParentAngVel  :: !(Float, Float, Float)   -- Patch 41-v2 (2026-05-22 post-
                                                 -- falsifier-test fail): parent's
                                                 -- angular velocity from network.
                                                 -- AV-application mechanism check
                                                 -- per C/ direction after terse-
                                                 -- update hypothesis REFUTED.
  } deriving (Show)

#ifndef BG_DEV_TOOLS
{-# INLINE triggerOracleVertexExport #-}
triggerOracleVertexExport :: OracleConfig -> Word64 -> Word64 -> Maybe Word32
                          -> Maybe (String, Word64) -> [OracleVertexEmit] -> IO ()
triggerOracleVertexExport _ _ _ _ _ _ = pure ()
#else
-- | Write a single per-mesh vertex-mode JSONL dump file.
--
-- Output: @<ocOutputDir>/mesh_<hash>_frame_<N>_vertex.jsonl@ (parallel to
-- the existing pixel-mode @mesh_<hash>_frame_<N>.jsonl@). Schema fields
-- mirror the pixel-mode mesh schema for diff_pipeline same_mode pairing,
-- with: mode="vertex", vertex_count = real source count, viewport/pixel_count
-- = null, baseline_correct = null.
writeMeshVertexDump :: OracleConfig -> Word64 -> Word64 -> Maybe Word32
                    -> Maybe (String, Word64)
                    -- ^ Path 4: marker that triggered this fire, if any.
                    -- (marker_uuid, marker_update_seq). When Just,
                    -- machine-verifiable falsifier #1 pairing works
                    -- across BG + FS dumps.
                    -> OracleVertexEmit -> IO ()
writeMeshVertexDump cfg frameNum wallTs mPcapFrame mMarkerInfo ove = do
  let inf = 1.0 / 0.0 :: Float
      step ((mnx, mny, mnz), (mxx, mxy, mxz), (sx, sy, sz), n) (x, y, z) =
        ((min mnx x, min mny y, min mnz z),
         (max mxx x, max mxy y, max mxz z),
         (sx + x, sy + y, sz + z),
         n + 1)
      initial = ((inf, inf, inf), (-inf, -inf, -inf), (0, 0, 0), 0 :: Int)
      (mn, mx, sm, nUsed) = foldl' step initial (oveWorldVerts ove)
      nFloat = max 1 (fromIntegral nUsed :: Float)
      (sxT, syT, szT) = sm
      centroid = (sxT / nFloat, syT / nFloat, szT / nFloat)
  let (mnx, mny, mnz) = mn
      (mxx, mxy, mxz) = mx
      (cx, cy, cz)    = centroid
  let sampled  = strideSample maxSamplesPerMesh (oveWorldVerts ove)
      sampledN = length sampled
  let meshPath = ocOutputDir cfg
              -- Patch 35: UUID-based filename matches FS-side Patch 07
              -- naming convention ('mesh_<UUID>_frame_<N>.jsonl').
              -- _vertex suffix distinguishes from BG pixel-mode files
              -- ('mesh_<HASH>_frame_<N>.jsonl') in the same output dir.
              </> ("mesh_" <> oveUuid ove <> "_frame_" <> show frameNum <> "_vertex.jsonl")
      pcapFrameField = case mPcapFrame of
        Just pf -> ",\"pcap_frame_num\":" <> show pf
        Nothing -> ",\"pcap_frame_num\":null"
      -- Path 4 K4-MS-4 v2 (autonomous-geodiff 2026-05-22): emit the
      -- (marker_uuid, marker_update_seq) tuple that caused this dump.
      -- Lets cross-pipeline pair on EXACT marker — bypassing BG's
      -- NetReplay.replayCurrentFrameIdx vs FS's read_sidecar_pcap_frame_num
      -- clock-skew. Falsifier #1 becomes machine-verifiable.
      markerFields = case mMarkerInfo of
        Just (u, s) -> ",\"marker_uuid\":\"" <> u <> "\""
                    <> ",\"marker_update_seq\":" <> show s
        Nothing     -> ",\"marker_uuid\":null"
                    <> ",\"marker_update_seq\":null"
  withFile meshPath WriteMode $ \fh -> do
    hSetBuffering fh LineBuffering
    hPutStrLn fh
      ("{\"schema\":\"geometry-oracle-mesh-v0.2\""
        <> ",\"schema_version\":\"" <> schemaVersion <> "\""
        <> ",\"source\":\"" <> sourceTag <> "\""
        <> ",\"mode\":\"vertex\""
        <> ",\"frame\":" <> show frameNum
        <> ",\"wall_ts\":" <> show wallTs
        <> pcapFrameField
        <> markerFields
        <> ",\"uuid\":\"" <> oveUuid ove <> "\""
        <> ",\"hash\":" <> show (oveHash ove)
        <> ",\"viewport\":null"
        <> ",\"pixel_count\":null"
        <> ",\"vertex_count\":" <> show (oveVertexCount ove)
        <> ",\"sampled\":" <> show sampledN
        <> ",\"lod_level\":" <> show (oveLodLevel ove)
        <> ",\"bsm_applied\":" <> (if oveBsmApplied ove then "true" else "false")
        <> ",\"lod_index\":" <> show (oveLodIndex ove)
        <> ",\"lod_factor\":" <> show (oveLodFactor ove)
        <> ",\"camera_distance_to_object_m\":" <> show (oveCameraDistanceM ove)
        <> (let (nx, ny, nz) = oveNormalizedScale ove
            in ",\"normalized_scale_parsed\":[" <> show nx <> "," <> show ny <> "," <> show nz <> "]")
        <> ",\"normalized_scale_present_in_blob\":" <> (if oveNormalizedScalePresent ove then "true" else "false")
        <> (let (lx, ly, lz) = oveLocalBboxMin ove
            in ",\"local_bbox_min\":[" <> show lx <> "," <> show ly <> "," <> show lz <> "]")
        <> (let (lx, ly, lz) = oveLocalBboxMax ove
            in ",\"local_bbox_max\":[" <> show lx <> "," <> show ly <> "," <> show lz <> "]")
        <> (let (osx, osy, osz) = oveObjScale ove
            in ",\"obj_scale_xyz\":[" <> show osx <> "," <> show osy <> "," <> show osz <> "]")
        <> ",\"so_state\":" <> show (oveSoState ove)
        <> ",\"parent_pcode\":" <> show (oveParentPCode ove)
        <> ",\"parent_uuid\":\"" <> oveParentUUID ove <> "\""
        -- Patch 41 (autonomous-geodiff 2026-05-22) intermediate-state diagnostic:
        <> (let (cx, cy, cz) = oveChildPosLocal ove
            in ",\"child_pos_local\":[" <> show cx <> "," <> show cy <> "," <> show cz <> "]")
        <> (let (px, py, pz) = oveParentPosWorld ove
            in ",\"parent_pos_world\":[" <> show px <> "," <> show py <> "," <> show pz <> "]")
        <> (let (qx, qy, qz, qw) = oveParentRotWorld ove
            in ",\"parent_rot_world\":[" <> show qx <> "," <> show qy <> "," <> show qz <> "," <> show qw <> "]")
        <> (let (avx, avy, avz) = oveParentAngVel ove
            in ",\"parent_angvel\":[" <> show avx <> "," <> show avy <> "," <> show avz <> "]")
        <> ",\"bbox_min\":[" <> show mnx <> "," <> show mny <> "," <> show mnz <> "]"
        <> ",\"bbox_max\":[" <> show mxx <> "," <> show mxy <> "," <> show mxz <> "]"
        <> ",\"centroid\":[" <> show cx <> "," <> show cy <> "," <> show cz <> "]"
        <> ",\"mesh_class\":\"" <> oveMeshClass ove <> "\""
        <> ",\"baseline_correct\":null}")
    mapM_ (\(x, y, z) ->
            hPutStrLn fh
              ("[" <> show x <> "," <> show y <> "," <> show z <> "]"))
          sampled

-- | Top-level vertex-mode trigger. Companion to 'triggerOracleExport';
-- caller should invoke this AFTER pixel-mode trigger with the SAME frame
-- number so consumer-side diff_pipeline pairs per-mesh files cleanly.
--
-- For each 'OracleVertexEmit' record, writes one
-- @mesh_<hash>_frame_<N>_vertex.jsonl@ file. Empty list = no-op.
--
-- Does NOT bump the frame counter (frameNum supplied by caller from
-- 'triggerOracleExport' return semantics — currently caller reads frameRef
-- after pixel-mode call). Does NOT write a separate manifest line; the
-- existing pixel-mode manifest entry covers the trigger fire.
triggerOracleVertexExport :: OracleConfig
                          -> Word64                -- ^ Frame number (must match pixel-mode call)
                          -> Word64                -- ^ wall_ts (must match pixel-mode call)
                          -> Maybe Word32          -- ^ pcap_frame_num
                          -> Maybe (String, Word64)
                          -- ^ Path 4: (marker_uuid, marker_update_seq)
                          -- when this fire was triggered by the marker
                          -- scheduler. Nothing for interval / rate fires.
                          -> [OracleVertexEmit]
                          -> IO ()
triggerOracleVertexExport _   _        _      _          _           []    = pure ()
triggerOracleVertexExport cfg frameNum wallTs mPcapFrame mMarkerInfo emits = do
  createDirectoryIfMissing True (ocOutputDir cfg)
  -- Sequential per-mesh write. Per-mesh I/O is small (~1KB-32KB), but
  -- forking N parallel writes risks file-handle pressure on Windows; the
  -- sequential pattern matches the existing pixel-mode forM_ loop.
  forM_ emits $ \ove ->
    -- Exception isolation: per-mesh write failure shouldn't poison
    -- the entire vertex-mode emit; log + continue, mirroring the
    -- pixel-mode 'finally' discipline.
    (writeMeshVertexDump cfg frameNum wallTs mPcapFrame mMarkerInfo ove)
      `catch` (\(e :: SomeException) ->
        hPutStrLn stderr ("[geometry-oracle vertex] mesh emit failed uuid="
                          <> oveUuid ove <> " err=" <> show e))


#endif

-- | Phase 4 (2026-05-20): terrain heightmap snapshot for oracle dump.
-- Mirrors FS LLSurface mSurfaceZ layout (257x257 row-major Float32),
-- index = row*257+col where row=Y(north), col=X(east).
data TerrainSnapshot = TerrainSnapshot
  { tsHeightmap     :: !(VS.Vector Float)       -- ^ 257*257 flat Float row-major
  , tsRegionHandle  :: !(Maybe Word64)          -- ^ SL region handle (nothing pre-login)
  , tsSessionId     :: !String                  -- ^ Session UUID hex
  , tsPatchCount    :: !Int                     -- ^ Unique 16x16 patches blitted
  , tsRealReady     :: !Bool                    -- ^ True if full-region blit shipped
  , tsSplatStart    :: !Float                   -- ^ Handshake splat-start-height (m)
  , tsSplatRange    :: !Float                   -- ^ Handshake splat-height-range (m)
  } deriving (Show)

#ifndef BG_DEV_TOOLS
{-# INLINE triggerOracleTerrainExport #-}
triggerOracleTerrainExport :: OracleConfig -> Word64 -> Word64 -> Maybe Word32
                           -> TerrainSnapshot -> IO ()
triggerOracleTerrainExport _ _ _ _ _ = pure ()
#else
-- | Phase 4 BG terrain dump. Writes JSONL with 1 header + 257 row arrays.
-- Per phase4_terrain_diff_scoping_2026-05-19.md §4 schema.
writeTerrainDump :: OracleConfig -> Word64 -> Word64 -> Maybe Word32
                 -> TerrainSnapshot -> IO ()
writeTerrainDump cfg frameNum wallTs mPcapFrame ts = do
  let n = 257 :: Int
      heightmap = tsHeightmap ts
      regionTag = case tsRegionHandle ts of
        Just h  -> show h
        Nothing -> "null"
      sumZ = VS.sum heightmap
      countZ = fromIntegral (VS.length heightmap) :: Float
      meanZ  = if countZ > 0 then sumZ / countZ else 0
      minZ = if VS.null heightmap then 0 else VS.minimum heightmap
      maxZ = if VS.null heightmap then 0 else VS.maximum heightmap
      regionHandleField = case tsRegionHandle ts of
        Just _  -> ",\"region_handle\":\"" <> regionTag <> "\""
        Nothing -> ",\"region_handle\":null"
      pcapFrameField = case mPcapFrame of
        Just pf -> ",\"pcap_frame_num\":" <> show pf
        Nothing -> ",\"pcap_frame_num\":null"
      terrainPath = ocOutputDir cfg
                 </> ("frame_" <> show frameNum <> "_terrain.jsonl")
  createDirectoryIfMissing True (ocOutputDir cfg)
  withFile terrainPath WriteMode $ \fh -> do
    hSetBuffering fh LineBuffering
    hPutStrLn fh
      ("{\"schema\":\"geometry-oracle-terrain-v0.1\""
        <> ",\"schema_version\":\"0.1\""
        <> ",\"source\":\"" <> sourceTag <> "\""
        <> ",\"frame\":" <> show frameNum
        <> ",\"wall_ts\":" <> show wallTs
        <> pcapFrameField
        <> ",\"session_id\":\"" <> tsSessionId ts <> "\""
        <> regionHandleField
        <> ",\"grids_per_edge\":257"
        <> ",\"patches_per_edge\":16"
        <> ",\"patch_size\":16"
        <> ",\"patch_coverage\":" <> show (tsPatchCount ts)
        <> ",\"min_z\":" <> show minZ
        <> ",\"max_z\":" <> show maxZ
        <> ",\"mean_z\":" <> show meanZ
        <> ",\"splat_start_height\":" <> show (tsSplatStart ts)
        <> ",\"splat_height_range\":" <> show (tsSplatRange ts)
        <> ",\"has_z_data\":" <> (if tsRealReady ts then "true" else "false")
        <> "}")
    -- 257 rows of 257 floats each, row j = heightmap[j*257..j*257+256]
    forM_ [0..n-1] $ \j -> do
      let row = [ heightmap VS.! (j * n + i) | i <- [0..n-1] ]
          rowStr = "[" <> commaJoin (map show row) <> "]"
      hPutStrLn fh rowStr
  where
    commaJoin :: [String] -> String
    commaJoin [] = ""
    commaJoin [x] = x
    commaJoin (x:xs) = x <> "," <> commaJoin xs

-- | Phase 4 trigger: write terrain dump if snapshot has real-Z data.
-- No-op for pre-login / synthetic-only state (tsRealReady=False).
triggerOracleTerrainExport :: OracleConfig
                           -> Word64                -- ^ Frame number
                           -> Word64                -- ^ wall_ts
                           -> Maybe Word32          -- ^ pcap_frame_num
                           -> TerrainSnapshot
                           -> IO ()
triggerOracleTerrainExport cfg frameNum wallTs mPcapFrame ts
  | not (tsRealReady ts) = pure ()  -- skip pre-handshake state
  | VS.null (tsHeightmap ts) = pure ()
  | otherwise = do
      writeTerrainDump cfg frameNum wallTs mPcapFrame ts
        `catch` (\(e :: SomeException) ->
          hPutStrLn stderr ("[geometry-oracle terrain] emit failed: "
                            <> show e))
#endif
