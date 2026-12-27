-- | Global HTTP connection throttle and off-heap HTTP response streaming.
-- All subsystem caches (texture, mesh, material, GLTF, animation, sound)
-- share this throttle. Per-subsystem pool sizes (managerConnCount = 16 each)
-- already cap the worst case from 360+ to ~74 connections.
-- The shared throttle is a per-host connection semaphore (Firestorm-matched):
-- it caps total concurrent connections to the single asset-CDN host across all
-- caches, since they all fetch from one host and LL/FS bound per-host connections.
module Viewer.HttpThrottle
  ( HttpThrottle
  , newHttpThrottle
  , newHttpThrottleWith
  , newHttpThrottleUnwatched
  , httpAbandonedCount
  , withHttpSlot
  , httpResponseToOffHeapBS
  , httpLbsCaptured
  , httpRenderMaterialsCaptured, captureGenericRequest, captureMaterialRequest
  , readFileOffHeap
  ) where

import Control.Concurrent (ThreadId, forkIO, forkIOWithUnmask, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Concurrent.QSem (QSem, newQSem, waitQSem, signalQSem)
import Control.DeepSeq (rnf)
import Control.Exception (SomeException, bracket_, evaluate, mask, mask_, onException, throwIO, try)
import Control.Monad (forM_, forever, void, when)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import Data.Word (Word8, Word64)
import Foreign (Ptr, mallocBytes, copyBytes, castPtr, plusPtr, reallocBytes)
import Foreign.Marshal.Alloc (free)
import LLCommon.OffHeapGauge (trackOffHeapSite, OffHeapSite(..))  -- task #20: off-heap live-byte gauge
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (withBinaryFile, IOMode(..), hFileSize, hGetBuf, hFlush, stdout)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Lazy as LBS
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Types as HT
import qualified Network.HTTP.Types.Header as HT
import qualified Network.HTTP.Types.Status as HT

import qualified Viewer.NetworkCapture as NetCap
import qualified Viewer.NetworkReplay as NetReplay
import qualified Viewer.ReplayAssets as RA

-- | Shared per-host connection throttle. All asset caches (texture, mesh,
-- material, GLTF, sculpt, animation, sound) hit the SAME asset-CDN host, so one
-- semaphore here caps total concurrent connections to that host — matching how
-- Firestorm/LL bound per-host connections (texture 8 + mesh2 8 + asset 12 per
-- host). Without it we open unboundedly many connections to one host and the
-- CDN rate-limits us with transient 403s.
data HttpThrottle = HttpThrottle
  { htSlots        :: !QSem
  , htIdleUs       :: !Int          -- ^ give up on a fetch after this long without a byte; 0 = never
  , htMaxAbandoned :: !Int          -- ^ stuck fetches that may be without a slot at once
  , htAbandoned    :: !(IORef Int)  -- ^ how many there are now
  , htStalls       :: !(IORef Int)  -- ^ stalls so far (log line)
  , htWatched      :: !(IORef WatchBook)
  }

-- | The fetches in progress, for the one thread that looks for stalled ones ('watchLoop').
data WatchBook = WatchBook !Int !(IntMap.IntMap Watched)   -- the next key, the entries

data Watched = Watched
  { wLastByteNs :: !(IORef Word64)
  , wStalled    :: !(IO ())          -- ^ tells the caller; never blocks, may run more than once
  }

-- | Default concurrent-connection cap to the asset-CDN host. 24 ≈ Firestorm's
-- steady-state to one host (texture 8 + mesh2 8 + asset 8). Override with
-- OPENGIRL_HTTP_HOST_LIMIT; drop to ~16 if transient 403s persist.
defaultHostLimit :: Int
defaultHostLimit = 24

-- | A download that brings no byte for this long has stalled: 30 s, http-client's own default for the headers.
-- OPENGIRL_HTTP_IDLE_BOUND_S overrides it; 0 turns the bound off (the behaviour before 2026-12-22).
defaultIdleBoundS :: Int
defaultIdleBoundS = 30

-- | Create the shared per-host throttle. Reads OPENGIRL_HTTP_HOST_LIMIT (>0) or
-- uses defaultHostLimit.
newHttpThrottle :: IO HttpThrottle
newHttpThrottle = do
  mEnv <- lookupEnv "OPENGIRL_HTTP_HOST_LIMIT"
  let n = case mEnv >>= readMaybe of
            Just k | k > 0 -> k
            _              -> defaultHostLimit
  putStrLn $ "[HTTP] per-host CDN throttle = " ++ show n
           ++ " concurrent connections (Firestorm-matched; env OPENGIRL_HTTP_HOST_LIMIT)"
  mIdle <- lookupEnv "OPENGIRL_HTTP_IDLE_BOUND_S"
  let idleS = case mIdle >>= readMaybe of
                Just k | k >= 0 -> min 3600 k
                _               -> defaultIdleBoundS
  putStrLn $ "[HTTP] stalled downloads give their slot back after " ++ show idleS
           ++ " s without a byte (env OPENGIRL_HTTP_IDLE_BOUND_S, 0 = off)"
  hFlush stdout
  newHttpThrottleWith n (idleS * 1000000) (4 * n)

-- | A throttle with explicit bounds: slots, idle bound (us, 0 = none), abandoned fetches allowed.
{-# INLINE newHttpThrottleWith #-}
newHttpThrottleWith :: Int -> Int -> Int -> IO HttpThrottle
newHttpThrottleWith n idleUs maxAbandoned = do
  t <- newHttpThrottleUnwatched n idleUs maxAbandoned
  when (idleUs > 0) $ void (forkIO (watchLoop idleUs (htWatched t)))
  pure t

-- | For the selftest's broken-mechanism run only: the bound is on, but nobody looks for stalled fetches.
newHttpThrottleUnwatched :: Int -> Int -> Int -> IO HttpThrottle
newHttpThrottleUnwatched n idleUs maxAbandoned = do
  slots <- newQSem n
  abandoned <- newIORef 0
  stalls <- newIORef 0
  watched <- newIORef (WatchBook 0 IntMap.empty)
  pure (HttpThrottle slots idleUs maxAbandoned abandoned stalls watched)

-- | One thread per throttle looks at the time of each fetch's last byte, every second (a quarter of a shorter bound),
-- so a stall is told at most that much late. Not a timer per fetch: on Windows each timer is a thread, a wake-up of
-- the runtime's delay thread and an entry in its list. FREE: clock values only.
watchLoop :: Int -> IORef WatchBook -> IO ()
watchLoop idleUs watched = forever $ do
  threadDelay (max 50000 (min 1000000 (idleUs `div` 4)))
  now <- getMonotonicTimeNSec
  WatchBook _ entries <- readIORef watched
  forM_ entries $ \w -> do
    seen <- readIORef (wLastByteNs w)
    when ((now - min now seen) `div` 1000 >= fromIntegral idleUs) (wStalled w)

watchStart :: HttpThrottle -> Watched -> IO Int
watchStart t w = atomicModifyIORef' (htWatched t) (\(WatchBook k m) -> (WatchBook (k + 1) (IntMap.insert k w m), k))

watchEnd :: HttpThrottle -> Int -> IO ()
watchEnd t k = atomicModifyIORef' (htWatched t) (\(WatchBook next m) -> (WatchBook next (IntMap.delete k m), ()))

-- | Fetches that gave their slot back while their thread is still stuck in its socket read.
{-# INLINE httpAbandonedCount #-}
httpAbandonedCount :: HttpThrottle -> IO Int
httpAbandonedCount = readIORef . htAbandoned

-- | Run one HTTP fetch while holding one per-host connection slot. Blocks when
-- the host is at its connection cap. A fetch that brings no byte for the idle
-- bound throws http-client's own 'HC.ResponseTimeout' at the caller, which every
-- caller already handles as a failed try ('withHttpSlotBounded').
-- Replay has no network: the fetch stays on the calling thread, as before.
withHttpSlot :: HttpThrottle -> (HC.Request -> HC.Manager -> IO a) -> HC.Request -> HC.Manager -> IO a
withHttpSlot t fetch req mgr = do
  replayActive <- NetReplay.isReplayActive
  if replayActive || htIdleUs t <= 0
    then bracket_ (waitQSem (htSlots t)) (signalQSem (htSlots t)) (fetch req mgr)
    else withHttpSlotBounded t fetch req mgr

-- | Who gives a slot back: the worker when it ends (Held), or the caller that gave up (Early).
data SlotState = SlotHeld | SlotEarly | SlotGone

-- | The live path of 'withHttpSlot' (audit S1-2: 24 stalled downloads held all 24 slots for good).
--
-- Why a worker: a Windows socket read is a blocking foreign call, and an exception thrown at the reading thread
-- (System.Timeout, http-client's responseTimeout, killThread) lands only when the read returns. 'takeMVar' is
-- interruptible, so the caller's wait does end. Same pattern as 'Viewer.Capabilities.requestCapabilitiesBounded'.
--
-- The bound is on IDLE time: the headers and every body chunk restart it, so a slow but moving download is never
-- cut. The caller waits for one box: the worker puts the answer in, or 'watchLoop' puts Nothing in.
--
-- Slot: given back exactly once, by the worker's end or by a caller that gives up ('SlotState'). A caller that is
-- itself killed gives up the same way.
--
-- Abandoned worker: a stalled BODY is ended by closing its connection from here. A stall before the headers gives
-- us no connection to close; that thread + socket stay until the server lets go. At most 'htMaxAbandoned' of them
-- are without a slot; past that a stuck fetch keeps its slot until its read returns, so the threads in fetches
-- never exceed slots + 'htMaxAbandoned'.
--
-- PIN_SOLE_FORCER(domain = this one fetch's response): the worker alone forces it until it hands it over, and it
-- is finished then. The request is forced here before the fork, and the box is this call's own, so an abandoned
-- worker shares no thunk with later code. The killer and the closer are FREE.
withHttpSlotBounded :: HttpThrottle -> (HC.Request -> HC.Manager -> IO a) -> HC.Request -> HC.Manager -> IO a
withHttpSlotBounded t fetch req0 mgr = do
  req <- evaluate (forceRequest req0)
  slot <- newIORef SlotHeld
  lastByteNs <- newIORef 0
  closeRef <- newIORef (pure ())
  box <- newEmptyMVar
  let tick = getMonotonicTimeNSec >>= writeIORef lastByteNs
      watched = HC.withBodyWatch tick (writeIORef closeRef) mgr
  -- Masked: the wait below is still interruptible, and an answer cannot be lost between two steps.
  mask_ $ do
    waitQSem (htSlots t)
    tick
    worker <- forkIOWithUnmask (\unmask -> do
                r <- try (unmask (fetch req watched))
                slotWorkerEnded t slot
                void (tryPutMVar box (Just r)))
              `onException` slotWorkerEnded t slot
    key <- watchStart t (Watched lastByteNs (void (tryPutMVar box Nothing)))
    answer <- takeMVar box `onException` (watchEnd t key >> abandonFetch t slot closeRef worker)
    watchEnd t key
    case answer of
      Just (Right a) -> pure a
      Just (Left ex) -> throwIO (ex :: SomeException)
      Nothing -> do
        abandonFetch t slot closeRef worker
        n <- atomicModifyIORef' (htStalls t) (\x -> (x + 1, x + 1))
        stuck <- readIORef (htAbandoned t)
        when (n <= 10 || n `mod` 50 == 0) $ do
          putStrLn $ "[HTTP] stalled download #" ++ show n ++ " given up: no byte for "
                   ++ show (htIdleUs t `div` 1000000) ++ " s, host=" ++ BS8.unpack (HC.host req)
                   ++ " abandoned=" ++ show stuck ++ "/" ++ show (htMaxAbandoned t)
          hFlush stdout
        throwIO (HC.HttpExceptionRequest req HC.ResponseTimeout)

-- | The worker is done with the network: give the slot back, unless the caller already did.
slotWorkerEnded :: HttpThrottle -> IORef SlotState -> IO ()
slotWorkerEnded t slot = do
  was <- atomicModifyIORef' slot (\st -> (SlotGone, st))
  case was of
    SlotHeld  -> signalQSem (htSlots t)
    SlotEarly -> atomicModifyIORef' (htAbandoned t) (\n -> (n - 1, ()))
    SlotGone  -> pure ()

-- | Give up on a worker: its slot goes back now if the allowance has room (else when it ends), then it is killed
-- and its connection closed. Never blocks: killThread waits for the kill to land, so it runs on its own thread.
abandonFetch :: HttpThrottle -> IORef SlotState -> IORef (IO ()) -> ThreadId -> IO ()
abandonFetch t slot closeRef worker = do
  room <- atomicModifyIORef' (htAbandoned t) (\n -> if n < htMaxAbandoned t then (n + 1, True) else (n, False))
  when room $ do
    mine <- atomicModifyIORef' slot (\st -> case st of
              SlotHeld -> (SlotEarly, True)
              _        -> (st, False))
    if mine then signalQSem (htSlots t)
            else atomicModifyIORef' (htAbandoned t) (\n -> (n - 1, ()))   -- it ended meanwhile
  _ <- forkIO (killThread worker)
  -- The kill must be pending BEFORE the close: it then lands as the read returns, so the worker cannot read again
  -- on a socket number Windows may already have given to a new connection.
  _ <- forkIO $ do
    threadDelay 200000
    closeConn <- readIORef closeRef
    _ <- try closeConn :: IO (Either SomeException ())
    pure ()
  pure ()

-- | Every field a fetch or its error text reads, forced.
forceRequest :: HC.Request -> HC.Request
forceRequest r =
  rnf ( HC.method r, HC.secure r, HC.host r, HC.port r, HC.path r, HC.queryString r, HC.requestHeaders r )
    `seq` HC.responseTimeout r `seq` HC.proxy r `seq` HC.redirectCount r
    `seq` forceBody (HC.requestBody r) `seq` r
  where
    forceBody b = case b of
      HC.RequestBodyBS x  -> rnf x
      HC.RequestBodyLBS x -> rnf x
      _                   -> ()

-- | Stream an HTTP response body into C-malloced memory, returning an off-heap ByteString.
-- Uses withResponse + brRead to avoid buffering the entire lazy ByteString on GHC heap.
-- The returned ByteString's backing store is C-malloced memory; GC only tracks the tiny
-- ForeignPtr wrapper. This removes download buffers from GHC's ARR_WORDS heap.
-- Returns (statusCode, body). Body is empty for non-2xx responses (not streamed).
-- Exception-safe: IORef tracks current buffer; freed on exception via onException.
--
-- Network-replay capture: when OPENGIRL_NETCAPTURE_PATH is set, request +
-- response are tee'd to the capture file. Zero-overhead when unset.
{-# INLINE httpResponseToOffHeapBS #-}
httpResponseToOffHeapBS :: HC.Request -> HC.Manager -> IO (Int, BS.ByteString)
httpResponseToOffHeapBS req mgr = do
  -- Network-replay hook (Phase 2a): when active, return canned response
  -- from the replay HTTP cache instead of hitting the network. The cache
  -- is keyed by URL (FIFO per URL) and was pre-built at replay startup.
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then replayServe req (\st _ct b -> (st, b)) (404, BS.empty)
    else httpResponseToOffHeapBSCaptured req mgr

-- | Original capture-side HTTP body streamer. Split out from
-- 'httpResponseToOffHeapBS' so the replay-mode bypass branch above stays
-- minimal. Behaviour unchanged from Phase 1.
{-# INLINE httpResponseToOffHeapBSCaptured #-}
httpResponseToOffHeapBSCaptured :: HC.Request -> HC.Manager -> IO (Int, BS.ByteString)
httpResponseToOffHeapBSCaptured req mgr = do
  reqId <- captureGenericRequest req
  HC.withResponse req mgr $ \resp -> do
    let status = HT.statusCode (HC.responseStatus resp)
        ctype = lookupContentType (HC.responseHeaders resp)
    if status < 200 || status >= 300
      then do
        NetCap.captureHttpResp reqId (fromIntegral status) ctype BS.empty
        pure (status, BS.empty)
      else do
        let initCap = 256 * 1024  -- 256KB initial buffer
        -- S1-2: masked except for the socket reads, because an abandoned fetch is killed. A kill between malloc /
        -- realloc / the ForeignPtr and the next step would leak the buffer or free it twice.
        body <- mask $ \restore -> do
          bufRef <- newIORef =<< (mallocBytes initCap :: IO (Ptr Word8))
          let freeBuf = readIORef bufRef >>= free
          -- 2026-07-26: streamChunks now also returns the final CAPACITY. The
          -- buffer floors at 256 KB and grows by doubling and is never shrunk, so
          -- charging the gauge finalLen under-reported the resident bytes on
          -- every single download (a 60 KB body against a 256 KB allocation).
          -- payload still feeds offHeapMB and the GC byte trigger unchanged;
          -- capacity is the honest resident figure, reported separately.
          (finalLen, finalCap) <- streamChunks (restore (HC.brRead (HC.responseBody resp))) bufRef 0 initCap
                                    `onException` freeBuf
          finalBuf <- readIORef bufRef
          fp <- trackOffHeapSite SiteHttpBody finalLen finalCap finalBuf
          pure $! BSI.fromForeignPtr fp 0 finalLen
        NetCap.captureHttpResp reqId (fromIntegral status) ctype body
        pure (status, body)
  where
    streamChunks readChunk bufRef off cap = do
      chunk <- readChunk
      if BS.null chunk
        then pure (off, cap)   -- (payload written, capacity malloc'd)
        else do
          let chunkLen = BS.length chunk
              needed = off + chunkLen
          cap' <- if needed > cap
            then do
              let newCap = max (cap * 2) needed
              curBuf <- readIORef bufRef
              newBuf <- reallocBytes curBuf newCap
              writeIORef bufRef newBuf
              pure newCap
            else pure cap
          curBuf <- readIORef bufRef
          BS.useAsCStringLen chunk $ \(src, len) ->
            copyBytes (curBuf `plusPtr` off) (castPtr src) len
          streamChunks readChunk bufRef (off + chunkLen) cap'

-- | Replay-mode service for BOTH HTTP intercepts: the capture's canned response,
-- then the pinned bundle, then a LOUD MISS.
--
-- This is the LAST tier for every fetch path that has no disk cache of its own
-- (sculpt, animation, GLTF material, legacy material, inventory). The paths that
-- DO have a disk cache — "Viewer.MeshCache" and "Viewer.TextureCache" — resolve
-- the same two tiers themselves and then try disk before witnessing, so they never
-- reach here in replay mode and the witness is never double-counted.
--
-- Serving a 404 SILENTLY is precisely the bug this arc exists to remove: a hole in
-- the bundle then presents as an unfixed visual defect, and the next person spends
-- a day bisecting a decode path that was never wrong.
{-# INLINE replayServe #-}
replayServe :: HC.Request
            -> (Int -> BS.ByteString -> BS.ByteString -> a)  -- ^ status, ctype, body
            -> a                                             -- ^ the miss value
            -> IO a
replayServe req mk miss = do
  let url = reqToUrl req
  case RA.classifyAssetUrl url of
    Just (cls, uuid) -> do
      mBytes <- RA.resolveCapturedAsset cls uuid url
      case mBytes of
        Just body -> pure (mk 200 (ctypeForClass cls) body)
        Nothing   -> RA.noteReplayMiss cls uuid url >> pure miss
    Nothing -> do
      -- Not an asset URL (seed-cap POST, inventory, EQG): canned-only, and the
      -- canned status is passed through verbatim so a captured failure replays
      -- as that failure rather than as a fabricated 200.
      mResp <- NetReplay.lookupReplayHttpResponse url
      case mResp of
        Just (status, ctype, body) -> pure (mk (fromIntegral status) ctype body)
        Nothing -> RA.noteReplayMiss RA.ACHttp "" url >> pure miss

-- | A bundle file carries bytes, not headers. Synthesize the content-type from
-- the asset class so a bundle-served response is indistinguishable from a
-- canned one to callers that inspect it.
{-# INLINE ctypeForClass #-}
ctypeForClass :: RA.AssetClass -> BS.ByteString
ctypeForClass c = case c of
  RA.ACMesh -> BS8.pack "application/vnd.ll.mesh"
  RA.ACAnim -> BS8.pack "application/vnd.ll.animation"
  RA.ACHttp -> BS.empty
  _         -> BS8.pack "image/x-j2c"

-- | Reconstruct URL from an http-client Request. Used for network-replay
-- capture so the per-cache callsites don't need to thread URL strings
-- through the existing API.
reqToUrl :: HC.Request -> String
reqToUrl req =
  let scheme = if HC.secure req then "https" else "http"
      hostStr = BS8.unpack (HC.host req)
      portN  = HC.port req
      defaultPort = if HC.secure req then 443 else 80
      portStr = if portN == defaultPort then "" else ":" ++ show portN
      pathStr = BS8.unpack (HC.path req)
      qsStr   = BS8.unpack (HC.queryString req)
  in scheme ++ "://" ++ hostStr ++ portStr ++ pathStr ++ qsStr

lookupContentType :: HT.ResponseHeaders -> BS.ByteString
lookupContentType hdrs = case lookup HT.hContentType hdrs of
  Just v  -> v
  Nothing -> BS.empty

-- | Wrapper around HC.httpLbs that tees request + response into the
-- network-replay capture (when active). Use this in place of HC.httpLbs
-- at callsites that participate in the Option C subset (see
-- memory/project_network_replay_capture_format_spec_v1.md).
--
-- Network-replay (Phase 2a HC#3): when active, returns a synthesized
-- 'HC.Response LBS.ByteString' built from the replay HTTP cache instead
-- of hitting the network. URLs not present in the capture get a synthetic
-- 404 so callers (e.g. AnimationCache) mark-failed-and-continue instead
-- of hanging on a live HTTP call.
{-# INLINE httpLbsCaptured #-}
httpLbsCaptured :: HC.Request -> HC.Manager -> IO (HC.Response LBS.ByteString)
httpLbsCaptured req mgr = do
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then replayServe req
           (synthReplayResponse req)
           (synthReplayResponse req 404 BS.empty BS.empty)
    else httpLbsCapturedReal req mgr

-- | Original capture-side HC.httpLbs wrapper. Split out so the replay
-- branch above stays minimal. Behaviour unchanged from Phase 1.
{-# INLINE httpLbsCapturedReal #-}
httpLbsCapturedReal :: HC.Request -> HC.Manager -> IO (HC.Response LBS.ByteString)
httpLbsCapturedReal req mgr = do
  reqId <- captureGenericRequest req
  resp <- HC.httpLbs req mgr
  let status = HT.statusCode (HC.responseStatus resp)
      ctype  = lookupContentType (HC.responseHeaders resp)
      body   = LBS.toStrict (HC.responseBody resp)
  NetCap.captureHttpResp reqId (fromIntegral status) ctype body
  pure resp

-- | Generic policy intentionally excludes all request bodies, including login.
{-# INLINE captureGenericRequest #-}
captureGenericRequest :: HC.Request -> IO NetCap.HttpReqId
captureGenericRequest req =
  NetCap.captureHttpReqAlloc (HC.method req) (reqToUrl req) BS.empty

-- | Only MaterialCache calls this narrower recorder. Read the exact Request
-- body that the transport will send; reject streamed/unexpected methods rather
-- than claiming an unobserved body. No generic header or credential recording.
{-# INLINE captureMaterialRequest #-}
captureMaterialRequest :: HC.Request -> IO NetCap.HttpReqId
captureMaterialRequest req = do
  body <- case HC.requestBody req of
    HC.RequestBodyBS b -> pure b
    HC.RequestBodyLBS b -> pure (LBS.toStrict b)
    _ -> fail "RenderMaterials recording requires a finite request body"
  let method = HC.method req
      ctype = lookupContentType (HC.requestHeaders req)
      valid = (method == BS8.pack "POST" && ctype == BS8.pack "application/llsd+xml")
           || (method == BS8.pack "GET" && BS.null body && BS.null ctype)
  if not valid then fail "RenderMaterials recording method/content-type refused"
  else NetCap.captureRenderMaterialsRequest method (reqToUrl req) ctype body

{-# INLINE httpRenderMaterialsCaptured #-}
httpRenderMaterialsCaptured :: HC.Request -> HC.Manager -> IO (HC.Response LBS.ByteString)
httpRenderMaterialsCaptured req mgr = do
  replayActive <- NetReplay.isReplayActive
  if replayActive
    then do
      body <- case HC.requestBody req of
        HC.RequestBodyBS b -> pure b
        HC.RequestBodyLBS b -> pure (LBS.toStrict b)
        _ -> fail "material replay requires finite body"
      found <- NetReplay.lookupReplayMaterialResponse (NetCap.httpMethodTag (HC.method req)) (reqToUrl req) body
      case found of
        Nothing -> do
          putStrLn "[MAT-REPLAY] exact method/body miss; no URL/FIFO fallback"
          pure (synthReplayResponse req 404 BS.empty BS.empty)
        Just (rid,code,ct,bytes) -> do
          putStrLn ("[MAT-REPLAY] captured-request="++show rid++" exact-method-body=1")
          pure (synthReplayResponse req (fromIntegral code) ct bytes)
    else do
      reqId <- captureMaterialRequest req
      resp <- HC.httpLbs req mgr
      NetCap.captureHttpResp reqId
        (fromIntegral (HT.statusCode (HC.responseStatus resp)))
        (lookupContentType (HC.responseHeaders resp))
        (LBS.toStrict (HC.responseBody resp))
      pure resp

-- | Synthesize an 'HC.Response' from cached bytes for replay-mode
-- httpLbsCaptured. Raw http-client internals remain owned by the guarded shim.
synthReplayResponse :: HC.Request
                    -> Int            -- ^ status code
                    -> BS.ByteString  -- ^ content type header value
                    -> BS.ByteString  -- ^ body
                    -> HC.Response LBS.ByteString
synthReplayResponse = HC.synthResponse

-- | Read a file into C-malloced memory, returning a ByteString backed by off-heap buffer.
-- GC only tracks the small ForeignPtr wrapper; actual data bytes live in C heap.
-- The malloced buffer is freed automatically when the ByteString is GC'd.
{-# INLINE readFileOffHeap #-}
readFileOffHeap :: FilePath -> IO BS.ByteString
readFileOffHeap path = withBinaryFile path ReadMode $ \h -> do
  size <- hFileSize h
  let n = fromIntegral size
  buf <- mallocBytes n :: IO (Ptr Word8)
  actual <- hGetBuf h buf n
  -- 2026-07-26: site-tagged. The malloc is exact (n == file size), so payload
  -- == capacity. NOTE the known exception-path hole recorded in the ownership
  -- inventory: if hGetBuf throws, buf leaks with NO finalizer installed and is
  -- never charged to the gauge at all. Fixing that is a behaviour change and is
  -- deliberately NOT bundled into this instrumentation-only commit.
  fp <- trackOffHeapSite SiteDiskRead n n buf
  pure $! BSI.fromForeignPtr fp 0 actual
