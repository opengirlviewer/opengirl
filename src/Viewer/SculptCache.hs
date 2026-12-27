{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
-- | Sculpt map download, decode, and mesh generation cache.
-- Downloads sculpt textures via GetTexture capability,
-- decodes J2K to RGBA, converts RGBA pixels to XYZ vertices,
-- builds mesh with proper topology per sculpt type, caches GPU buffers.
module Viewer.SculptCache
  ( SculptCache
  , SculptBuffers(..)
  , newSculptCache
  , requestSculpts
  , snapshotSculptCache
  , sculptCacheStats
  , sculptCacheKnownUuids
  -- object-reader-selftest: both generators, on a made-up picture
  , DecodedSculpt(..)
  , generateSculptBlobs
  , generateSculptMesh
  , sculptRetryBackoffFrames   -- MESH RE-DRIVE part 4: pure CEFailed-expiry budget
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Monad (unless, when)
import Control.Exception (SomeException, try)
import Data.Bits (testBit, (.&.))
import Data.Int (Int64)
import Data.IORef
import Data.Word (Word8, Word16, Word32)
import Foreign (ForeignPtr, withForeignPtr, castPtr, sizeOf, allocaBytes, pokeElemOff, peekByteOff)
import Foreign.ForeignPtr (mallocForeignPtrBytes)
import Foreign.Marshal.Array (copyArray)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (peekElemOff, pokeByteOff)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Viewer.Win32 (queryPerformanceCounter, queryPerformanceFrequency)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import System.IO (hFlush, stdout, putStrLn)

import LLCommon.UUID (LLUUID, uuidToString, isNull)
import LLImage.OpenJPEG (decodeJ2K)
import Renderer.Types (PBRVertex(..), BufferHandle)
import Renderer.FFI (rendererCreateBuffer)
import Viewer.HttpThrottle (HttpThrottle, withHttpSlot, httpLbsCaptured)
import Viewer.RetryBudget (sculptRetryBackoffFrames)
import qualified Viewer.NetworkReplay as NetReplay
import qualified Viewer.ReplayAssets as RA

-- ============================================================================
-- SCULPTCOST (2026-08-17) — SCULPTPROMOTE re-scoped as COST REDUCTION.
--
-- The deferral family is DEAD (`_SUNDAY_FABLE_QUEUE.md` R1 ANSWERED: the owner
-- rejected BOTH budget shapes — count-based and time-based — because both traded
-- one cliff for MORE >100 ms frames). The bar is "zero >100 ms setup frames after
-- the login window", met by making each promotion cheap, NOT by rationing it.
--
-- What was actually expensive: 'generateSculptMesh' ran on the download worker but
-- returned LAZY lists, and 'DecodedSculpt's bangs are WHNF-only — so publishing
-- 'CEDecoded' published THUNKS. The render thread's 'createGPUBuffers' then forced
-- the whole mesh generation inside its poke loop (poke on 'PBRVertex' matches every
-- field). And that generation was QUADRATIC: @getPos r c = stitched !! (r*cols+c)@
-- is O(N) list indexing called 8x per vertex over a 1089-element list
-- (~4.7 M list-cell traversals per sculpt), plus 'stitchPositions' own @!!@.
--
-- The fix, both halves of which are cost reduction and neither of which is deferral:
--   1. Flat @Ptr Float@ scratch arrays instead of lists => O(1) neighbour reads.
--   2. Write the vertex/index BYTES on the worker into pinned blobs, so nothing
--      lazy is ever published and the render thread only calls the FFI.
-- Every decoded sculpt still promotes in the SAME frame it becomes ready and the
-- batch is still unbounded. Only the per-promotion cost changed.
--
-- PIN TAXONOMY (CLAUDE.md rung D4):
--   * 'generateSculptBlobs' = FREE. POD in (the RGBA 'ForeignPtr Word8' solely owned
--     by this worker after 'decodeJ2K'), POD out (two byte blobs). NO sole-forcer
--     claim is required because NO THUNK IS PUBLISHED: the blobs are fully written
--     before 'Map.insert' makes the entry visible. This strictly REDUCES cross-thread
--     thunk exposure versus the old path, where the render thread forced thunks the
--     worker had built. No new thread — 'startDownload' already forkIO's per sculpt.
--   * 'rendererCreateBuffer' = PIN_RENDER. Unchanged: same call count, same frame,
--     still the render thread.
-- ============================================================================

-- | SCULPTCOST is ON by default (CLAUDE.md: features ship default-on; flags are
-- opt-OUT only). @OPENGIRL_SCULPTCOST=0@ is the NEGCTL: it restores the verbatim
-- list path so both arms can be witnessed from one binary.
{-# NOINLINE sculptCostOn #-}
sculptCostOn :: Bool
sculptCostOn = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SCULPTCOST"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

{-# NOINLINE sculptProfFreq #-}
sculptProfFreq :: Int64
sculptProfFreq = unsafePerformIO queryPerformanceFrequency

-- | QPC ticks -> ms.
spMs :: Int64 -> Double
spMs t = fromIntegral t / fromIntegral sculptProfFreq * 1000.0
{-# INLINE spMs #-}

-- | Strict counted loop, @[lo, hi)@. Replaces the list comprehensions that made
-- the old generator quadratic.
forLoop :: Int -> Int -> (Int -> IO ()) -> IO ()
forLoop lo hi f = go lo
  where
    go !i | i >= hi   = pure ()
          | otherwise = f i >> go (i + 1)
{-# INLINE forLoop #-}

-- | The sculpt grid is fixed: 32x32 quads => 33x33 vertices, 6144 indices.
sculptGridRows, sculptGridCols :: Int
sculptGridRows = 33
sculptGridCols = 33

-- | Intermediate decoded data (not yet uploaded to GPU).
data DecodedSculpt
  -- | SCULPTCOST path: vertex bytes + index bytes, fully materialised on the
  -- worker. @(vertBlob, vertBytes, idxBlob, idxBytes, idxCount)@.
  = DSBlob !(ForeignPtr Word8) !Int !(ForeignPtr Word8) !Int !Word32
  -- | NEGCTL path: the original lazy lists, kept verbatim so the old cost is
  -- reproducible from the same binary.
  | DSLists ![PBRVertex] ![Word16]

-- | Where the ms went inside one promotion ('[SCULPTPROF]', B3 sub-span pattern).
data PromoteSplit = PromoteSplit
  { psEvalMs   :: !Double  -- ^ forcing the lazy mesh (list path only)
  , psPokeMs   :: !Double  -- ^ writing bytes into the staging buffer (list path only)
  , psCreateMs :: !Double  -- ^ 'rendererCreateBuffer' x2 — the driver's share
  }

-- | Cached GPU buffers for a sculpt mesh.
data SculptBuffers = SculptBuffers
  { sbVertexBuffer  :: !BufferHandle
  , sbIndexBuffer   :: !BufferHandle
  , sbIndexCount    :: !Word32
  , sbFaceRanges    :: ![(Int, Int)]  -- ^ (startIndex, indexCount) per face
  } deriving (Show)

data CacheEntry
  = CEDownloading
  | CEDecoded !DecodedSculpt   -- ^ Decoded on background thread, awaiting GPU upload on main thread
  | CEReady !SculptBuffers
  | CEFailed !String

-- | Cache key: sculpt texture UUID + sculpt type.
type SculptKey = (LLUUID, Word8)

data SculptCache = SculptCache
  { scEntries   :: !(TVar (Map.Map SculptKey CacheEntry))
  , scManager   :: !HC.Manager
  , scDownloads :: !(TVar Int)
  , scDecoded   :: !(IORef Int)
  , scFailed    :: !(IORef Int)
  , scThrottle  :: !HttpThrottle  -- ^ Global HTTP connection limiter
    -- | MESH RE-DRIVE part 4 (2026-08-16): CEFailed EXPIRY ledger,
    -- @key -> (failure count, first request-pass it is eligible again)@.
    -- 'requestSculpts' filtered on @not (Map.member k entries)@, so ANY entry —
    -- including a 'CEFailed' from one transient 'rendererCreateBuffer' refusal under
    -- momentary atlas pressure — blocked that sculpt for the rest of the process.
    -- Same permanence class as the mesh lane's drop set, same fix: bounded backoff,
    -- never permanence. Written from the download worker threads, read on the render
    -- thread, so every mutation is 'atomicModifyIORef''.
  , scRetry     :: !(IORef (Map.Map SculptKey (Int, Int)))
    -- | 'requestSculpts' call counter — the clock the expiry backoff is measured in
    -- (one call per frame, so "M frames" needs no wall-clock import).
  , scPassCount :: !(IORef Int)
    -- | SCULPTCOST byte-identity oracle: sculpt types already checked. One check per
    -- DISTINCT sculpt type per process (so every stitching branch the session
    -- actually uses is proven, and none is proven twice).
  , scOracled   :: !(IORef (Set.Set Word8))
  }

-- ('sculptRetryBackoffFrames' — 180f doubling to a 3600f CEILING, never a cap —
-- lives in "Viewer.RetryBudget" with the mesh re-drive budget so
-- "Viewer.Properties" can QuickCheck it without importing this module. Re-exported
-- above, so call sites are unchanged.)

-- | Record a sculpt failure and stamp its re-eligibility pass. Called from the
-- download workers and from the render-thread GPU-upload promote.
noteSculptFailure :: SculptCache -> SculptKey -> IO ()
noteSculptFailure sc key = do
  pass <- readIORef (scPassCount sc)
  atomicModifyIORef' (scRetry sc) $ \m ->
    let n = maybe 0 fst (Map.lookup key m) + 1
    in (Map.insert key (n, pass + sculptRetryBackoffFrames n) m, ())

newSculptCache :: HttpThrottle -> IO SculptCache
newSculptCache throttle = do
  mgr <- HC.newManager (TLS.tlsManagerSettings { HC.managerConnCount = 16 })
  entries <- newTVarIO Map.empty
  downloads <- newTVarIO 0
  decoded <- newIORef 0
  failed <- newIORef 0
  retry_ <- newIORef Map.empty
  passes <- newIORef 0
  oracled <- newIORef Set.empty
  pure $ SculptCache entries mgr downloads decoded failed throttle retry_ passes oracled

-- | Snapshot all ready sculpt buffers for per-frame batch lookup.
-- Also finalizes any decoded-but-not-uploaded entries by creating GPU buffers
-- on the main thread (rendererCreateBuffer is not thread-safe).
snapshotSculptCache :: SculptCache -> IO (Map.Map SculptKey SculptBuffers)
snapshotSculptCache sc = do
  entries <- atomically $ readTVar (scEntries sc)
  -- Find entries that need GPU upload (decoded on background thread)
  let decoded = [(k, d) | (k, CEDecoded d) <- Map.toList entries]
  -- Create GPU buffers on main thread for each decoded entry.
  -- SCULPTCOST: timers are taken ONLY when a batch is actually promoted (~20 frames
  -- per leg), so the steady-state p50 of this span (0.0086 ms) pays nothing.
  promoted <-
    if null decoded
      then pure []
      else do
        tB0 <- queryPerformanceCounter
        rs <- mapM (\(k, d) -> do
                (mBufs, sp) <- promoteToGPU d
                pure (k, mBufs, sp)) decoded
        tB1 <- queryPerformanceCounter
        let splits = [sp | (_, _, sp) <- rs]
            sumOf f = sum (map f splits)
        Prelude.putStrLn $ "[SCULPTPROF] path=" ++ (if sculptCostOn then "blob" else "list")
          ++ " n=" ++ show (length decoded)
          ++ " batchMs=" ++ show (spMs (tB1 - tB0))
          ++ " eval=" ++ show (sumOf psEvalMs)
          ++ " poke=" ++ show (sumOf psPokeMs)
          ++ " create=" ++ show (sumOf psCreateMs)
        hFlush stdout
        pure [(k, mBufs) | (k, mBufs, _) <- rs]
  -- Update cache with promoted entries
  let updates = [(k, CEReady bufs) | (k, Just bufs) <- promoted]
      failures = [(k, CEFailed "GPU buffer creation failed") | (k, Nothing) <- promoted]
  unless (null updates && null failures) $
    atomically $ modifyTVar' (scEntries sc) $ \m ->
      foldl (\acc (k, v) -> Map.insert k v acc) m (updates ++ failures)
  -- MESH RE-DRIVE part 4: a refused 'rendererCreateBuffer' is a MOMENT of atlas
  -- pressure, not a property of the sculpt — stamp it for expiry so 'requestSculpts'
  -- re-admits it once the pressure passes. A success clears the ledger (the sculpt
  -- twin of the mesh success-heal: a success self-heals a prior failure).
  mapM_ (noteSculptFailure sc . fst) failures
  unless (null updates) $
    atomicModifyIORef' (scRetry sc) $ \m ->
      (foldl (flip Map.delete) m (map fst updates), ())
  -- Return all ready entries
  entries' <- if null decoded then pure entries
              else atomically $ readTVar (scEntries sc)
  pure $ Map.mapMaybe (\e -> case e of { CEReady b -> Just b; _ -> Nothing }) entries'

-- | Request sculpt meshes. Takes GetTexture cap URL and list of (sculptUUID, sculptType) pairs.
requestSculpts :: SculptCache -> String -> [(LLUUID, Word8)] -> Int -> IO Int
requestSculpts sc getTexCap keys maxConcurrent = do
  let validKeys = filter (\(u, _) -> not (isNull u)) keys
  (entries, activeDownloads) <- atomically $ do
    e <- readTVar (scEntries sc)
    d <- readTVar (scDownloads sc)
    pure (e, d)
  -- MESH RE-DRIVE part 4 — CEFailed EXPIRY. The filter below is @not (Map.member k
  -- entries)@, so before this change a single 'CEFailed' (a transient GPU-buffer
  -- refusal or one HTTP throw) removed that sculpt from consideration for the whole
  -- process — the sculpt sibling of the mesh drop-set permanence. Expire the failures
  -- whose backoff has elapsed by DELETING their entry, which re-opens the same filter
  -- with no other change to the request path.
  pass <- atomicModifyIORef' (scPassCount sc) (\p -> (p + 1, p + 1))
  retryLedger <- readIORef (scRetry sc)
  let expired = [ k | (k, CEFailed _) <- Map.toList entries
                , maybe False (\(_, next) -> pass >= next) (Map.lookup k retryLedger) ]
  unless (null expired) $ do
    atomically $ modifyTVar' (scEntries sc) $ \m -> foldl (flip Map.delete) m expired
    Prelude.putStrLn $ "[SCULPTREDRIVE] pass=" ++ show pass
      ++ " expired=" ++ show (length expired) ++ " failed-entries re-opened"
    hFlush stdout
  let entries' = foldl (flip Map.delete) entries expired
      needed = filter (\k -> not (Map.member k entries')) validKeys
      uniqueNeeded = Set.toList (Set.fromList needed)
      canStart = max 0 (maxConcurrent - activeDownloads)
      toFetch = take canStart uniqueNeeded
  atomically $ do
    modifyTVar' (scEntries sc) $ \m ->
      foldl (\acc k -> Map.insert k CEDownloading acc) m toFetch
    modifyTVar' (scDownloads sc) (+ length toFetch)
  mapM_ (startDownload sc getTexCap) toFetch
  pure (length toFetch)

startDownload :: SculptCache -> String -> SculptKey -> IO ()
startDownload sc getTexCap key@(uuid, sculptType) = do
  _ <- forkIO $ do
    result <- try (downloadAndDecode sc getTexCap key) :: IO (Either SomeException ())
    atomically $ modifyTVar' (scDownloads sc) (subtract 1)
    case result of
      Left e -> do
        atomically $ modifyTVar' (scEntries sc) $
          Map.insert key (CEFailed (show e))
        noteSculptFailure sc key   -- MESH RE-DRIVE part 4: stamp the expiry
        n <- atomicModifyIORef' (scFailed sc) (\x -> (x+1, x+1))
        Prelude.putStrLn $ "[SCULPT FAIL] " ++ uuidToString uuid
          ++ " type=" ++ show sculptType ++ " err=" ++ take 200 (show e)
        hFlush stdout
      Right () -> pure ()
  pure ()

downloadAndDecode :: SculptCache -> String -> SculptKey -> IO ()
downloadAndDecode sc getTexCap key@(uuid, sculptType) = do
  let url = getTexCap ++ "/?texture_id=" ++ uuidToString uuid
  replayActive <- NetReplay.isReplayActive
  (status, j2cData) <-
    if replayActive
      then do
        -- Replay consult order. SculptCache has no disk cache of its own, so the
        -- chain is canned → bundle → LOUD MISS. Resolved HERE rather than through
        -- 'httpLbsCaptured' purely so the witness reads @class=sculpt@: the URL is
        -- an ordinary @?texture_id=@ GetTexture fetch and would otherwise be
        -- indistinguishable from a plain texture, hiding WHICH consumer starved.
        let uuidStr = uuidToString uuid
        mBytes <- RA.resolveCapturedAsset RA.ACSculpt uuidStr url
        case mBytes of
          Just d  -> pure (200 :: Int, d)
          Nothing -> do
            RA.noteReplayMiss RA.ACSculpt uuidStr url
            pure (404, BS.empty)
      else do
        req <- HC.parseRequest url
        let req' = req { HC.requestHeaders = [("Accept", "image/x-j2c")] }
        -- httpLbsCaptured (2026-08-01): sculpt fetches were the last visual-asset
        -- path outside the capture wrapper (June GLTF-403 class) — a capture made
        -- without this replays sculpted prims as misses.
        resp <- withHttpSlot (scThrottle sc) httpLbsCaptured req' (scManager sc)
        pure ( HT.statusCode (HC.responseStatus resp)
             , LBS.toStrict (HC.responseBody resp) )
  if status < 200 || status >= 300
    then do
      atomically $ modifyTVar' (scEntries sc) $
        Map.insert key (CEFailed $ "HTTP " ++ show status)
      atomicModifyIORef' (scFailed sc) (\n -> (n + 1, ()))  -- B2: atomic counter (forkIO worker)
    else do
      if BS.length j2cData < 16
        then do
          atomically $ modifyTVar' (scEntries sc) $
            Map.insert key (CEFailed "Response too small")
          atomicModifyIORef' (scFailed sc) (\n -> (n + 1, ()))  -- B2: atomic counter (forkIO worker)
        else do
          mResult <- decodeJ2K j2cData
          case mResult of
            Nothing -> do
              atomically $ modifyTVar' (scEntries sc) $
                Map.insert key (CEFailed "J2K decode failed")
              atomicModifyIORef' (scFailed sc) (\n -> (n + 1, ()))  -- B2: atomic counter (forkIO worker)
            Just (w, h, rgbaFP) -> do
              -- SCULPTCOST: the mesh is BUILT here, on this worker, into byte blobs.
              -- The old path returned lazy lists whose evaluation was charged to the
              -- render thread inside 'createGPUBuffers'. genMs below is therefore
              -- expected to be ~0 on the NEGCTL arm (nothing is forced yet) and real
              -- on the SCULPTCOST arm — that shift, not genMs alone, is the honest
              -- accounting for "total work did not increase".
              tG0 <- queryPerformanceCounter
              mDec <-
                if sculptCostOn
                  then generateSculptBlobs w h rgbaFP sculptType
                  else do
                    (verts, idxs) <- generateSculptMesh w h rgbaFP sculptType
                    pure $ if null verts || null idxs
                             then Nothing
                             else Just (DSLists verts idxs)
              tG1 <- queryPerformanceCounter
              -- SCULPTCOST byte-identity oracle. Counters (62/62 promoted, identical
              -- batch shape) prove the PLUMBING is unchanged; they cannot prove the
              -- GEOMETRY is. This does: for the first sculpt of each distinct type it
              -- also runs the legacy list generator and memcmps the bytes. Cost is one
              -- legacy build per type per process (<=5), inside the login window the
              -- owner already carved out, and it is armed by default — an oracle that
              -- only runs when someone remembers to set a flag is not an oracle.
              case mDec of
                Just blob@(DSBlob _ _ _ _ _) -> sculptOracleCheck sc w h rgbaFP sculptType blob
                _                            -> pure ()
              case mDec of
                Nothing -> do
                  atomically $ modifyTVar' (scEntries sc) $
                    Map.insert key (CEFailed "Mesh generation failed")
                  atomicModifyIORef' (scFailed sc) (\n -> (n + 1, ()))  -- B2: atomic counter (forkIO worker)
                Just dec -> do
                  -- Store decoded data — GPU buffers created on main thread
                  atomically $ modifyTVar' (scEntries sc) $
                    Map.insert key (CEDecoded dec)
                  n <- atomicModifyIORef' (scDecoded sc) (\x -> (x+1, x+1))
                  Prelude.putStrLn $ "[SCULPT OK #" ++ show n ++ "] "
                    ++ uuidToString uuid ++ " " ++ show w ++ "x" ++ show h
                    ++ " type=" ++ show sculptType
                    ++ " genMs=" ++ show (spMs (tG1 - tG0))
                  hFlush stdout

-- | Upload one decoded sculpt to the GPU. MUST be called on the render thread
-- ('rendererCreateBuffer' is PIN_RENDER). Returns the B3 sub-span split so
-- '[SCULPTPROF]' can say WHERE the ms went — the gate that decides whether this
-- cost is ours (forcing lazy Haskell) or the driver's (buffer creation).
promoteToGPU :: DecodedSculpt -> IO (Maybe SculptBuffers, PromoteSplit)

-- SCULPTCOST path: the bytes already exist. Two FFI calls, nothing else.
promoteToGPU (DSBlob vfp vBytes ifp iBytes idxCount)
  | vBytes <= 0 || iBytes <= 0 = pure (Nothing, PromoteSplit 0 0 0)
  | otherwise = do
      tC0 <- queryPerformanceCounter
      vb <- withForeignPtr vfp $ \p -> rendererCreateBuffer 0 (fromIntegral vBytes) (castPtr p)
      ib <- withForeignPtr ifp $ \p -> rendererCreateBuffer 1 (fromIntegral iBytes) (castPtr p)
      tC1 <- queryPerformanceCounter
      pure ( Just $ SculptBuffers vb ib idxCount [(0, fromIntegral idxCount)]
           , PromoteSplit 0 0 (spMs (tC1 - tC0)) )

-- NEGCTL path: verbatim old behaviour, instrumented. 'forceMesh' does not add work
-- — poking already forced every field — it only makes the boundary observable, so
-- eval/poke/create sum to the same total the uninstrumented code spent.
promoteToGPU (DSLists verts idxs)
  | null verts || null idxs = pure (Nothing, PromoteSplit 0 0 0)
  | otherwise = do
      tE0 <- queryPerformanceCounter
      let !vertCount = forceVerts verts
          !idxCount  = forceIdxs idxs
      tE1 <- queryPerformanceCounter
      let vertByteSize = vertCount * sizeOf (undefined :: PBRVertex)
          idxByteSize  = idxCount * sizeOf (undefined :: Word16)
      (vb, ib, tP, tC) <- allocaBytes vertByteSize $ \pv -> allocaBytes idxByteSize $ \pi_ -> do
        mapM_ (\(i, v) -> pokeElemOff pv i v) (zip [0..] verts)
        mapM_ (\(i, v) -> pokeElemOff pi_ i v) (zip [0..] idxs)
        tP1 <- queryPerformanceCounter
        vb' <- rendererCreateBuffer 0 (fromIntegral vertByteSize) (castPtr pv)
        ib' <- rendererCreateBuffer 1 (fromIntegral idxByteSize) (castPtr pi_)
        tC1 <- queryPerformanceCounter
        pure (vb', ib', tP1, tC1)
      pure ( Just $ SculptBuffers vb ib (fromIntegral idxCount) [(0, idxCount)]
           , PromoteSplit (spMs (tE1 - tE0)) (spMs (tP - tE1)) (spMs (tC - tP)) )

-- | Force every field of the lazy vertex list and count it (instrument only).
forceVerts :: [PBRVertex] -> Int
forceVerts = go 0
  where
    go !n [] = n
    go !n (PBRVertex (x,y,z) (a,b,c) (u,v) (t1,t2,t3,t4) (r,g,bl,al) : rest) =
      x `seq` y `seq` z `seq` a `seq` b `seq` c `seq` u `seq` v `seq`
      t1 `seq` t2 `seq` t3 `seq` t4 `seq` r `seq` g `seq` bl `seq` al `seq`
      go (n + 1) rest

-- | Force the lazy index list and count it (instrument only).
forceIdxs :: [Word16] -> Int
forceIdxs = go 0
  where
    go !n []       = n
    go !n (x:rest) = x `seq` go (n + 1) rest

-- ============================================================================
-- SCULPTCOST — the flat generator. Same arithmetic as 'generateSculptMesh',
-- expression for expression (same stitch guard ORDER, same left-to-right pole
-- averaging, same row-major emission), but over @Ptr Float@ scratch instead of
-- lists — so the 8 neighbour lookups per vertex are O(1) array reads instead of
-- @!!@ walks, and the result is bytes, not thunks.
-- PIN class: FREE (POD in, POD out; runs on the pre-existing download worker).
-- ============================================================================

-- | Prove the flat generator is byte-identical to the list generator it replaced,
-- once per distinct sculpt type per process. Emits @[SCULPTORACLE] ... PASS@ or
-- @... MISMATCH@ with the first differing byte offset.
sculptOracleCheck :: SculptCache -> Int -> Int -> ForeignPtr Word8 -> Word8 -> DecodedSculpt -> IO ()
sculptOracleCheck sc w h rgbaFP sculptType (DSBlob vfp vBytes ifp iBytes idxCount) = do
  fresh <- atomicModifyIORef' (scOracled sc) $ \s ->
             if Set.member sculptType s then (s, False) else (Set.insert sculptType s, True)
  when fresh $ do
    (verts, idxs) <- generateSculptMesh w h rgbaFP sculptType
    let refVBytes = length verts * sizeOf (undefined :: PBRVertex)
        refIBytes = length idxs * sizeOf (undefined :: Word16)
    refV <- allocaBytes refVBytes $ \p -> do
              mapM_ (\(i, v) -> pokeElemOff p i v) (zip [0..] verts)
              BS.packCStringLen (castPtr p, refVBytes)
    refI <- allocaBytes refIBytes $ \p -> do
              mapM_ (\(i, v) -> pokeElemOff p i v) (zip [0..] idxs)
              BS.packCStringLen (castPtr p, refIBytes)
    gotV <- withForeignPtr vfp $ \p -> BS.packCStringLen (castPtr p, vBytes)
    gotI <- withForeignPtr ifp $ \p -> BS.packCStringLen (castPtr p, iBytes)
    let firstDiff a b = case [i | i <- [0 .. min (BS.length a) (BS.length b) - 1]
                                , BS.index a i /= BS.index b i] of
                          (i:_) -> i
                          []    -> -1
        vOk = refVBytes == vBytes && refV == gotV
        iOk = refIBytes == iBytes && refI == gotI && length idxs == fromIntegral idxCount
    Prelude.putStrLn $ "[SCULPTORACLE] type=" ++ show sculptType
      ++ " vBytes=" ++ show vBytes ++ "/" ++ show refVBytes
      ++ " iBytes=" ++ show iBytes ++ "/" ++ show refIBytes
      ++ (if vOk && iOk
            then " PASS"
            else " MISMATCH vFirstDiff=" ++ show (firstDiff refV gotV)
                 ++ " iFirstDiff=" ++ show (firstDiff refI gotI))
    hFlush stdout
sculptOracleCheck _ _ _ _ _ _ = pure ()

-- | Read one xyz triple out of a flat @Ptr Float@ position array.
readPos3 :: Ptr Float -> Int -> IO (Float, Float, Float)
readPos3 p i = do
  x <- peekElemOff p (i * 3)
  y <- peekElemOff p (i * 3 + 1)
  z <- peekElemOff p (i * 3 + 2)
  pure (x, y, z)
{-# INLINE readPos3 #-}

-- | Write one xyz triple into a flat @Ptr Float@ position array.
writePos3 :: Ptr Float -> Int -> (Float, Float, Float) -> IO ()
writePos3 p i (x, y, z) = do
  pokeElemOff p (i * 3)     x
  pokeElemOff p (i * 3 + 1) y
  pokeElemOff p (i * 3 + 2) z
{-# INLINE writePos3 #-}

-- | Average positions @(r, 0 .. n-1)@ accumulating LEFT TO RIGHT, matching
-- 'avgPositions'' @foldl@ order exactly so the Float sum is bit-identical.
avgRow :: Ptr Float -> Int -> Int -> Int -> IO (Float, Float, Float)
avgRow p cols r n = go 0 0 0 0
  where
    go !i !ax !ay !az
      | i >= n = pure $ if n == 0
                          then (0, 0, 0)
                          else let fn = fromIntegral n :: Float in (ax / fn, ay / fn, az / fn)
      | otherwise = do
          (x, y, z) <- readPos3 p (r * cols + i)
          go (i + 1) (ax + x) (ay + y) (az + z)

-- | Flat-array twin of 'stitchPositions'. Reads only from @srcP@ (never from the
-- partially written destination), which is what the list version did too.
stitchInto :: Word8 -> Int -> Int -> Ptr Float -> Ptr Float -> IO ()
stitchInto sculptType rows cols srcP dstP = case sculptType of
  -- Sphere: poles converge, left-right wrap. Guard order matters — the corner
  -- (0, cols-1) resolves to topAvg, exactly as the list version's guards do.
  1 -> do
    topAvg <- avgRow srcP cols 0 (cols - 1)
    botAvg <- avgRow srcP cols (rows - 1) (cols - 1)
    forLoop 0 rows $ \r -> forLoop 0 cols $ \c -> do
      v <- if r == 0             then pure topAvg
           else if r == rows - 1 then pure botAvg
           else if c == cols - 1 then readPos3 srcP (r * cols)
           else                       readPos3 srcP (r * cols + c)
      writePos3 dstP (r * cols + c) v
  -- Torus: both dimensions wrap.
  2 -> forLoop 0 rows $ \r -> forLoop 0 cols $ \c -> do
         v <- if r == rows - 1 && c == cols - 1 then readPos3 srcP 0
              else if r == rows - 1            then readPos3 srcP c
              else if c == cols - 1            then readPos3 srcP (r * cols)
              else                                  readPos3 srcP (r * cols + c)
         writePos3 dstP (r * cols + c) v
  -- Cylinder: left-right wrap only.
  4 -> forLoop 0 rows $ \r -> forLoop 0 cols $ \c -> do
         v <- if c == cols - 1 then readPos3 srcP (r * cols)
              else                  readPos3 srcP (r * cols + c)
         writePos3 dstP (r * cols + c) v
  -- Plane (3) and unknown: no stitching.
  _ -> copyArray dstP srcP (rows * cols * 3)

-- | The two marks of a sculpt type: (columns run the other way, X is negated). 0x80 = mirrored: X is negated, and the
-- columns turn with it so that the outside stays outside. 0x40 = inside-out: the columns turn alone. Both marks: the
-- two turns of the columns cancel. Normals and winding follow from the points. Where the columns turn, u turns too, so the
-- surface keeps its texture; the tangent (the way u grows) then runs against the columns and its w is -1, because the
-- normal has turned over and the bitangent has not. Rule compared with the Second Life Viewer,
-- indra/llmath/llvolume.cpp:3213-3296 (points) and :7098-7101 (u), commit 6ecec638.
sculptTurn :: Word8 -> (Bool, Bool)
sculptTurn sculptType = (insideOut /= mirrored, mirrored)
  where insideOut = testBit sculptType 6
        mirrored  = testBit sculptType 7

-- | Turn the STITCHED points (after stitching, so the seam keeps the picture's first column).
turnInto :: Bool -> Bool -> Int -> Int -> Ptr Float -> Ptr Float -> IO ()
turnInto turned negX rows cols srcP dstP =
  forLoop 0 rows $ \r -> forLoop 0 cols $ \c -> do
    (x, y, z) <- readPos3 srcP (r * cols + (if turned then cols - 1 - c else c))
    writePos3 dstP (r * cols + c) (if negX then negate x else x, y, z)

-- | List twin of 'turnInto'.
turnPositions :: Bool -> Bool -> Int -> [(Float, Float, Float)] -> [(Float, Float, Float)]
turnPositions turned negX cols =
  (if negX then map (\(x, y, z) -> (negate x, y, z)) else id) . (if turned then turnRows else id)
  where
    turnRows [] = []
    turnRows ps = let (row, rest) = splitAt cols ps in reverse row ++ turnRows rest

-- | Build the vertex and index BYTES for a sculpt directly, on the download
-- worker. Returns fully materialised pinned blobs — no thunk crosses to the
-- render thread, and nothing quadratic happens anywhere.
generateSculptBlobs :: Int -> Int -> ForeignPtr Word8 -> Word8 -> IO (Maybe DecodedSculpt)
generateSculptBlobs w h rgbaFP sculptType
  | w <= 0 || h <= 0 = pure Nothing
  | otherwise = withForeignPtr rgbaFP $ \src -> do
      let rows   = sculptGridRows
          cols   = sculptGridCols
          nV     = rows * cols
          nIdx   = (rows - 1) * (cols - 1) * 6
          vBytes = nV * sizeOf (undefined :: PBRVertex)
          iBytes = nIdx * sizeOf (undefined :: Word16)
      allocaBytes (nV * 3 * 4) $ \rawRaw -> allocaBytes (nV * 3 * 4) $ \stRaw -> do
        let rawP = castPtr rawRaw :: Ptr Float
            stP  = castPtr stRaw  :: Ptr Float
        -- 1. Sample the grid out of the decoded RGBA (same 'sampleCoord' mapping).
        forLoop 0 rows $ \row -> forLoop 0 cols $ \col -> do
          let sx  = sampleCoord col (cols - 1) (w - 1)
              sy  = sampleCoord row (rows - 1) (h - 1)
              off = (sy * w + sx) * 4
              ix  = row * cols + col
          r <- peekByteOff src off       :: IO Word8
          g <- peekByteOff src (off + 1) :: IO Word8
          b <- peekByteOff src (off + 2) :: IO Word8
          writePos3 rawP ix ( fromIntegral r / 255.0 - 0.5
                            , fromIntegral g / 255.0 - 0.5
                            , fromIntegral b / 255.0 - 0.5 )
        -- 2. Stitch seams per sculpt type.
        stitchInto (sculptType .&. 7) rows cols rawP stP
        -- 2b. Inside-out / mirrored: turn the stitched points ('rawP' is free again, it serves as scratch).
        let (turned, negX) = sculptTurn sculptType
        when (turned || negX) $ do
          turnInto turned negX rows cols stP rawP
          copyArray stP rawP (nV * 3)
        -- 3. Vertex bytes. This is the loop that used to be ~4.7 M list-cell
        --    traversals and is now 8 array reads per vertex.
        vfp <- mallocForeignPtrBytes vBytes
        withForeignPtr vfp $ \vp ->
          forLoop 0 rows $ \row -> forLoop 0 cols $ \col -> do
            let ix = row * cols + col
            (px, py, pz) <- readPos3 stP ix
            (lx, ly, lz) <- readPos3 stP (row * cols + max 0 (col - 1))
            (rx, ry, rz) <- readPos3 stP (row * cols + min (cols - 1) (col + 1))
            (ux, uy, uz) <- readPos3 stP (max 0 (row - 1) * cols + col)
            (dx, dy, dz) <- readPos3 stP (min (rows - 1) (row + 1) * cols + col)
            let dux = rx - lx; duy = ry - ly; duz = rz - lz
                dvx = dx - ux; dvy = dy - uy; dvz = dz - uz
                nx0 = dvy * duz - dvz * duy
                ny0 = dvz * dux - dvx * duz
                nz0 = dvx * duy - dvy * dux
                nLen = sqrt (nx0*nx0 + ny0*ny0 + nz0*nz0)
                (nx, ny, nz) = if nLen < 1e-10
                                 then (0, 0, 1)
                                 else (nx0 / nLen, ny0 / nLen, nz0 / nLen)
                u0 = fromIntegral col / fromIntegral (cols - 1) :: Float
                u = if turned then 1 - u0 else u0
                v = fromIntegral row / fromIntegral (rows - 1) :: Float
                tx = rx - lx; ty = ry - ly; tz = rz - lz
                tLen = sqrt (tx*tx + ty*ty + tz*tz)
                (tx', ty', tz') = if tLen < 1e-10
                                    then (1, 0, 0)
                                    else (tx / tLen, ty / tLen, tz / tLen)
            pokeByteOff vp (ix * sizeOf (undefined :: PBRVertex)) PBRVertex
              { pvPos      = (px, py, pz)
              , pvNormal   = (nx, ny, nz)
              , pvTexCoord = (u, v)
              , pvTangent  = if turned then (negate tx', negate ty', negate tz', -1.0) else (tx', ty', tz', 1.0)
              , pvColor    = (255, 255, 255, 255)
              }
        -- 4. Index bytes: 32x32 quads, 2 triangles each, same winding and order.
        ifp <- mallocForeignPtrBytes iBytes
        withForeignPtr ifp $ \ipRaw -> do
          let ip = castPtr ipRaw :: Ptr Word16
          forLoop 0 (rows - 1) $ \row -> forLoop 0 (cols - 1) $ \col -> do
            let k  = (row * (cols - 1) + col) * 6
                v0 = fromIntegral (row * cols + col) :: Word16
                v1 = v0 + 1
                v2 = v0 + fromIntegral cols
                v3 = v2 + 1
            pokeElemOff ip  k      v0
            pokeElemOff ip (k + 1) v2
            pokeElemOff ip (k + 2) v1
            pokeElemOff ip (k + 3) v1
            pokeElemOff ip (k + 4) v2
            pokeElemOff ip (k + 5) v3
        pure $ Just $ DSBlob vfp vBytes ifp iBytes (fromIntegral nIdx)

-- | Generate sculpt mesh vertices and indices from RGBA pixel data.
-- Samples a grid from the texture, converts RGB to XYZ positions,
-- computes normals from cross products, generates grid indices.
--
-- ⚠ NEGCTL PATH ONLY (@OPENGIRL_SCULPTCOST=0@). Retained verbatim so the old cost
-- is reproducible from the same binary. Its @!!@-based 'getPos' is the quadratic
-- this rung removed — do not route new code through it.
generateSculptMesh :: Int -> Int -> ForeignPtr Word8 -> Word8 -> IO ([PBRVertex], [Word16])
generateSculptMesh w h rgbaFP sculptType = withForeignPtr rgbaFP $ \ptr -> do
  -- Grid dimensions: 32×32 quads → 33×33 vertices
  let gridRows = 33
      gridCols = 33

  -- Sample vertex positions from RGBA texture
  positions <- sequence
    [ do let sx = sampleCoord col (gridCols - 1) (w - 1)
             sy = sampleCoord row (gridRows - 1) (h - 1)
             off = (sy * w + sx) * 4
         r <- peekByteOff ptr off :: IO Word8
         g <- peekByteOff ptr (off + 1) :: IO Word8
         b <- peekByteOff ptr (off + 2) :: IO Word8
         let x = fromIntegral r / 255.0 - 0.5 :: Float
             y = fromIntegral g / 255.0 - 0.5
             z = fromIntegral b / 255.0 - 0.5
         pure (x, y, z)
    | row <- [0 .. gridRows - 1]
    , col <- [0 .. gridCols - 1]
    ]

  -- Apply stitching based on sculpt type
  let (turned, negX) = sculptTurn sculptType
      stitched = turnPositions turned negX gridCols
                   (stitchPositions (sculptType .&. 7) gridRows gridCols positions)

  -- Build vertex array with normals and UVs
  let getPos r c = stitched !! (r * gridCols + c)

      computeNormal r c =
        let (px, py, pz) = getPos r c
            -- Tangent along U (column) direction
            (lx, ly, lz) = getPos r (max 0 (c - 1))
            (rx, ry, rz) = getPos r (min (gridCols - 1) (c + 1))
            dux = rx - lx; duy = ry - ly; duz = rz - lz
            -- Tangent along V (row) direction
            (ux, uy, uz) = getPos (max 0 (r - 1)) c
            (dx, dy, dz) = getPos (min (gridRows - 1) (r + 1)) c
            dvx = dx - ux; dvy = dy - uy; dvz = dz - uz
            -- Normal = cross(dv, du)
            nx = dvy * duz - dvz * duy
            ny = dvz * dux - dvx * duz
            nz = dvx * duy - dvy * dux
            len = sqrt (nx*nx + ny*ny + nz*nz)
        in if len < 1e-10
           then (0, 0, 1)
           else (nx / len, ny / len, nz / len)

      verts =
        [ let (px, py, pz) = getPos row col
              (nx, ny, nz) = computeNormal row col
              u0 = fromIntegral col / fromIntegral (gridCols - 1) :: Float
              u = if turned then 1 - u0 else u0
              v = fromIntegral row / fromIntegral (gridRows - 1)
              -- Tangent: along U direction
              (lx, ly, lz) = getPos row (max 0 (col - 1))
              (rx, ry, rz) = getPos row (min (gridCols - 1) (col + 1))
              tx = rx - lx; ty = ry - ly; tz = rz - lz
              tLen = sqrt (tx*tx + ty*ty + tz*tz)
              (tx', ty', tz') = if tLen < 1e-10
                                then (1, 0, 0)
                                else (tx / tLen, ty / tLen, tz / tLen)
          in PBRVertex
            { pvPos = (px, py, pz)
            , pvNormal = (nx, ny, nz)
            , pvTexCoord = (u, v)
            , pvTangent = if turned then (negate tx', negate ty', negate tz', -1.0) else (tx', ty', tz', 1.0)
            , pvColor = (255, 255, 255, 255)
            }
        | row <- [0 .. gridRows - 1]
        , col <- [0 .. gridCols - 1]
        ]

  -- Generate indices: 32×32 quads, 2 triangles each
  let idxs =
        [ idx
        | row <- [0 .. gridRows - 2]
        , col <- [0 .. gridCols - 2]
        , let v0 = fromIntegral (row * gridCols + col) :: Word16
              v1 = v0 + 1
              v2 = v0 + fromIntegral gridCols
              v3 = v2 + 1
        , idx <- [v0, v2, v1, v1, v2, v3]
        ]

  pure (verts, idxs)

-- | Compute sample coordinate: map grid index to texture pixel position.
sampleCoord :: Int -> Int -> Int -> Int
sampleCoord gridIdx gridMax texMax =
  if gridMax == 0 then 0
  else let f = fromIntegral gridIdx * fromIntegral texMax / fromIntegral gridMax :: Double
       in min texMax (round f)

-- | Apply stitching to vertex positions based on sculpt type.
-- Ensures proper seam closure for wrapping topologies.
stitchPositions :: Word8 -> Int -> Int -> [(Float, Float, Float)] -> [(Float, Float, Float)]
stitchPositions sculptType gridRows gridCols positions =
  let get r c = positions !! (r * gridCols + c)
      set r c v ps = take (r * gridCols + c) ps ++ [v] ++ drop (r * gridCols + c + 1) ps
  in case sculptType of
    -- Sphere: poles converge, left-right wrap
    1 -> let -- Average top pole (row 0)
             topPositions = [get 0 c | c <- [0 .. gridCols - 2]]  -- exclude wrap column
             topAvg = avgPositions topPositions
             -- Average bottom pole (last row)
             botPositions = [get (gridRows - 1) c | c <- [0 .. gridCols - 2]]
             botAvg = avgPositions botPositions
             -- Apply poles and left-right wrap
             applyStitch r c
               | r == 0 = topAvg
               | r == gridRows - 1 = botAvg
               | c == gridCols - 1 = get r 0  -- wrap last col to first
               | otherwise = get r c
         in [applyStitch r c | r <- [0 .. gridRows - 1], c <- [0 .. gridCols - 1]]

    -- Torus: both dimensions wrap
    2 -> let applyStitch r c
               | r == gridRows - 1 && c == gridCols - 1 = get 0 0
               | r == gridRows - 1 = get 0 c
               | c == gridCols - 1 = get r 0
               | otherwise = get r c
         in [applyStitch r c | r <- [0 .. gridRows - 1], c <- [0 .. gridCols - 1]]

    -- Plane: no stitching
    3 -> positions

    -- Cylinder: left-right wrap only
    4 -> let applyStitch r c
               | c == gridCols - 1 = get r 0  -- wrap last col to first
               | otherwise = get r c
         in [applyStitch r c | r <- [0 .. gridRows - 1], c <- [0 .. gridCols - 1]]

    -- Unknown: no stitching
    _ -> positions

-- | Average a list of (x,y,z) positions.
avgPositions :: [(Float, Float, Float)] -> (Float, Float, Float)
avgPositions [] = (0, 0, 0)
avgPositions ps =
  let n = fromIntegral (length ps) :: Float
      (sx, sy, sz) = foldl (\(ax, ay, az) (bx, by, bz) -> (ax+bx, ay+by, az+bz)) (0,0,0) ps
  in (sx / n, sy / n, sz / n)

-- | Every sculpt-map texture UUID this cache has an entry for, for the
-- asset-vacuum manifest. Includes CEFailed entries deliberately — a sculpt whose
-- fetch failed is exactly one the vacuum should try capless, and dropping it here
-- would leave the bundle short precisely where the capture is weakest.
--
-- Keyed by uuid alone: the sculpt TYPE is a decode parameter, not part of the
-- asset identity, and two prims sharing a map at different types are one download.
{-# INLINE sculptCacheKnownUuids #-}
sculptCacheKnownUuids :: SculptCache -> IO [LLUUID]
sculptCacheKnownUuids sc = do
  entries <- atomically $ readTVar (scEntries sc)
  pure $! Set.toList (Set.fromList (map fst (Map.keys entries)))

-- | Get cache stats: (decoded, failed, downloading).
sculptCacheStats :: SculptCache -> IO (Int, Int, Int)
sculptCacheStats sc = do
  d <- readIORef (scDecoded sc)
  f <- readIORef (scFailed sc)
  a <- atomically $ readTVar (scDownloads sc)
  pure (d, f, a)
