{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
-- | Network-replay tooling — capture writer (Phase 1).
--
-- Singleton capture handle activated by env var OPENGIRL_NETCAPTURE_PATH.
-- When unset, all capture* functions are zero-overhead no-ops. When set,
-- captures UDP recv + HTTP req/resp + EQG events + per-frame markers to a
-- binary file using format spec v1 (see
-- memory/project_network_replay_capture_format_spec_v1.md).
--
-- Thread-safety: a single MVar serializes handle writes. Hot paths
-- (handlePacket, dispatchOne, httpResponseToOffHeapBS) can call capture*
-- from any thread without further synchronization.
--
-- Phase 1 scope: capture-only. Replay engine is Phase 2.
--
-- [NETCAP-PRIVACY] (Duet item 69, 2026-12-13): every record passes through
-- 'Viewer.NetCapPrivacy' before it is written. Chat / IM text and avatar names in the known
-- carriers never reach the file; agent UUIDs become stable per-file stand-ins. Default ON;
-- OPENGIRL_NETCAP_PRIVACY=0 opts out (header reserved byte 24 = 1 marks a filtered file).
-- Filtering runs under csWriteLock, so stand-in numbering follows file order.
module Viewer.NetworkCapture
  ( -- * Lifecycle
    initCaptureFromEnv
  , closeCaptureSingleton
  , isCaptureActive
    -- * Frame marker
  , captureFrameMarker
    -- * Stream capture
  , captureUdpRecv
  , captureUdpSend
  , captureEqgEvent
    -- * HTTP req/resp pairing
  , HttpReqId
  , captureHttpReqAlloc
  , captureHttpResp
  , captureRenderMaterialsRequest
    -- * Independent mesh-fetch request ledger
  , captureMeshFetchEvent
    -- * HTTP method tag
  , httpMethodTag
  ) where

-- [DEVTOOLS] The capture WRITER exists only in the dev flavor (cabal -f +dev-tools ->
-- BG_DEV_TOOLS). The user flavor compiles the same exports as no-op stubs at the end of
-- this file: no capture file is ever opened, OPENGIRL_NETCAPTURE_PATH is not read here.
-- Every caller sees the "capture inactive" answers it already handles for ordinary sessions.

#ifndef BG_DEV_TOOLS
import Data.Word (Word8, Word16, Word32, Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified LLCommon.LLSD as LLSD
#else
import Control.Concurrent.MVar
import Control.Exception (SomeException, SomeAsyncException, try, mask_, evaluate, fromException, throwIO)
import Control.DeepSeq (rnf)
import Control.Monad (when, join)
import Data.IORef
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Aeson as Aeson
import System.Environment (lookupEnv)
import System.IO
  ( Handle, IOMode(WriteMode), openBinaryFile, hClose, hFlush
  , hSetBuffering, BufferMode(..), stdout
  )
import System.IO.Unsafe (unsafePerformIO)

import qualified LLCommon.LLSD as LLSD
import qualified LLCommon.LLSDSerialize as LLSDS
import qualified Viewer.NetCapPrivacy as Priv
#endif

#ifdef BG_DEV_TOOLS
-- ============================================================
-- Format constants
-- ============================================================

magic :: BS.ByteString
magic = BS8.pack "NRPCAP\0\0"

idxMagic :: BS.ByteString
idxMagic = BS8.pack "NRPIDX\0\0"

formatVersion :: Word32
formatVersion = 1

-- Tag bytes
tagFrameMarker, tagUdpRecv, tagUdpSend, tagHttpReq, tagHttpResp, tagEqgEvent :: Word8
tagFrameMarker = 0xFF
tagUdpRecv     = 0x00
tagUdpSend     = 0x01
tagHttpReq     = 0x02
tagHttpResp    = 0x03
tagEqgEvent    = 0x04
#endif

-- HTTP method tags
httpMethodTag :: BS.ByteString -> Word8
httpMethodTag m = case BS8.unpack m of
  "GET"    -> 0
  "POST"   -> 1
  "PUT"    -> 2
  "DELETE" -> 3
  "PATCH"  -> 4
  _        -> 255

-- ============================================================
-- Capture state
-- ============================================================

-- | Pairing token returned by 'captureHttpReqAlloc' and passed to
-- 'captureHttpResp' so request/response records can be correlated at
-- replay time even when responses arrive out of issue order.
type HttpReqId = Word32

#ifdef BG_DEV_TOOLS
data CaptureState = CaptureState
  { csHandle       :: !Handle
  , csIdxHandle    :: !Handle
  , csStartNs      :: !Word64
  , csByteOffset   :: !(IORef Word64)        -- monotonic write offset
  , csSeqUdpRecv   :: !(IORef Word32)
  , csSeqUdpSend   :: !(IORef Word32)
  , csSeqEqg       :: !(IORef Word32)
  , csSeqHttpReq   :: !(IORef Word32)
  , csSeqHttpResp  :: !(IORef Word32)
  , csNextReqId    :: !(IORef Word32)
  , csWriteLock    :: !(MVar ())             -- serializes handle writes
  , csMeshFetchHandle :: !Handle             -- independent request-side JSONL
  , csMeshFetchLock :: !(MVar ())             -- does not contend with nrpcap writes
  , csMeshFetchSinceFlush :: !(IORef Int)      -- bounded freeze-loss, low perturbation
  , csMaterialHandle :: !Handle            -- RenderMaterials request metadata only
  , csCapturePath  :: !FilePath              -- for log/diagnostic
  , csPrivacy      :: !(Maybe (IORef Priv.PrivState))  -- Nothing = OPENGIRL_NETCAP_PRIVACY=0
  }

-- | Global singleton. Nothing => capture inactive (all calls no-op).
{-# NOINLINE captureSingleton #-}
captureSingleton :: MVar (Maybe CaptureState)
captureSingleton = unsafePerformIO (newMVar Nothing)

-- ============================================================
-- Lifecycle
-- ============================================================

-- | Read OPENGIRL_NETCAPTURE_PATH; if set, open capture file and start
-- writing. Idempotent — second invocation with capture already open is
-- a no-op (logs a warning).
initCaptureFromEnv :: IO ()
initCaptureFromEnv = do
  mPath <- lookupEnv "OPENGIRL_NETCAPTURE_PATH"
  case mPath of
    Nothing   -> pure ()
    Just path -> do
      modifyMVar_ captureSingleton $ \cur -> case cur of
        Just _  -> do
          putStrLn "[NetCap] WARN: initCaptureFromEnv called twice; ignoring"
          hFlush stdout
          pure cur
        Nothing -> do
          result <- try (openCaptureImpl path)
          case result :: Either SomeException CaptureState of
            Left e  -> do
              putStrLn $ "[NetCap] FAILED to open " ++ path ++ ": " ++ show e
              hFlush stdout
              pure Nothing
            Right s -> do
              putStrLn $ "[NetCap] Active: writing to " ++ path
              hFlush stdout
              pure (Just s)

openCaptureImpl :: FilePath -> IO CaptureState
openCaptureImpl path = do
  h <- openBinaryFile path WriteMode
  hSetBuffering h (BlockBuffering (Just (1024 * 1024)))  -- 1 MB buffer
  hIdx <- openBinaryFile (path ++ ".idx") WriteMode
  hSetBuffering hIdx (BlockBuffering (Just (64 * 1024)))
  hMesh <- openBinaryFile (path ++ ".meshfetch.jsonl") WriteMode
  hSetBuffering hMesh (BlockBuffering (Just (64 * 1024)))
  hMaterial <- openBinaryFile (path ++ ".rendermaterials.jsonl") WriteMode
  hSetBuffering hMaterial LineBuffering
  startNs <- nowNs
  privOn <- Priv.privacyOnFromEnvValue <$> lookupEnv "OPENGIRL_NETCAP_PRIVACY"
  privRef <- if privOn then Just <$> newIORef Priv.emptyPrivState else pure Nothing
  putStrLn $ if privOn
    then "[NetCap] privacy filter ON: chat/IM text and names dropped, agent ids replaced (OPENGIRL_NETCAP_PRIVACY=0 opts out)"
    else "[NetCap] privacy filter OFF (OPENGIRL_NETCAP_PRIVACY=0): this capture holds chat, IM text, names and agent ids"
  hFlush stdout
  -- Write file header (32 bytes)
  let hdr = LBS.toStrict $ B.toLazyByteString $ mconcat
        [ B.byteString magic                          -- 8
        , B.word32LE formatVersion                    -- 4
        , B.word64LE startNs                          -- 8
        , B.word32LE 0                                -- 4 (CircuitFlags=0)
        , B.word8 (if privOn then 1 else 0)           -- reserved[0]: 1 = privacy-filtered (v1); replay ignores it
        , B.byteString (BS.replicate 7 0)             -- 7 reserved
        ]
  BS.hPut h hdr
  -- Write index header (16 bytes)
  let idxHdr = LBS.toStrict $ B.toLazyByteString $ mconcat
        [ B.byteString idxMagic                       -- 8
        , B.word32LE formatVersion                    -- 4
        , B.word32LE 0                                -- 4 reserved
        ]
  BS.hPut hIdx idxHdr
  off  <- newIORef (fromIntegral (BS.length hdr) :: Word64)
  s1 <- newIORef 0
  s2 <- newIORef 0
  s3 <- newIORef 0
  s4 <- newIORef 0
  s5 <- newIORef 0
  rid <- newIORef 1
  lk  <- newMVar ()
  meshLk <- newMVar ()
  meshSinceFlush <- newIORef 0
  LBS.hPutStr hMesh $ Aeson.encode (Aeson.object
    [ "record_type" Aeson..= ("mesh_fetch_ledger_header" :: String)
    , "schema" Aeson..= ("opengirl-mesh-fetch-ledger-v1" :: String)
    , "capture" Aeson..= path
    ]) <> "\n"
  hFlush hMesh
  pure $ CaptureState
    { csHandle      = h
    , csIdxHandle   = hIdx
    , csStartNs     = startNs
    , csByteOffset  = off
    , csSeqUdpRecv  = s1
    , csSeqUdpSend  = s2
    , csSeqEqg      = s3
    , csSeqHttpReq  = s4
    , csSeqHttpResp = s5
    , csNextReqId   = rid
    , csWriteLock   = lk
    , csMeshFetchHandle = hMesh
    , csMeshFetchLock = meshLk
    , csMeshFetchSinceFlush = meshSinceFlush
    , csMaterialHandle = hMaterial
    , csCapturePath = path
    , csPrivacy = privRef
    }

-- | Flush + close singleton. Safe to call on shutdown even if capture
-- was never active.
closeCaptureSingleton :: IO ()
closeCaptureSingleton = modifyMVar_ captureSingleton $ \cur -> case cur of
  Nothing -> pure Nothing
  Just s  -> do
    _ <- try (mask_ $ do
      hFlush (csHandle s)
      hClose (csHandle s)
      hFlush (csIdxHandle s)
      hClose (csIdxHandle s)
      hFlush (csMeshFetchHandle s)
      hClose (csMeshFetchHandle s)
      hClose (csMaterialHandle s)) :: IO (Either SomeException ())
    case csPrivacy s of
      Nothing  -> pure ()
      Just ref -> do
        st <- readIORef ref
        putStrLn $ "[NetCap] privacy: ids_replaced=" ++ show (Priv.psLearned st)
                ++ " values_redacted=" ++ show (Priv.psRedacted st)
                ++ " udp_dropped=" ++ show (Priv.psDropped st)
                ++ " bodies_cleared=" ++ show (Priv.psBodiesCleared st)
    putStrLn $ "[NetCap] Closed: " ++ csCapturePath s
    hFlush stdout
    pure Nothing

-- | Cheap check (read one MVar) — useful for callers that want to skip
-- expensive pre-capture work (e.g., LLSD re-serialization) when capture
-- is inactive.
isCaptureActive :: IO Bool
isCaptureActive = do
  m <- readMVar captureSingleton
  pure $! case m of { Nothing -> False; Just _ -> True }

-- ============================================================
-- Time
-- ============================================================

nowNs :: IO Word64
nowNs = do
  t <- getPOSIXTime
  pure $! round (realToFrac t * (1e9 :: Double) :: Double)

deltaNs :: Word64 -> IO Word64
deltaNs start = do
  n <- nowNs
  pure $! if n >= start then n - start else 0

-- ============================================================
-- Internal write primitive
-- ============================================================

-- | Serialize-write a record under the lock. Updates byte-offset counter.
-- Returns the byte offset at which the record begins (used for index
-- entries on frame markers).
withWrite :: CaptureState -> BS.ByteString -> IO Word64
withWrite s bs = withMVar (csWriteLock s) $ \_ -> do
  off <- readIORef (csByteOffset s)
  BS.hPut (csHandle s) bs
  writeIORef (csByteOffset s) (off + fromIntegral (BS.length bs))
  pure off

-- | 'withWrite' for a record that the privacy filter may change or drop. The builder runs
-- UNDER the write lock, so filter state (stand-in numbering) advances in file order.
-- 'Nothing' from the builder writes nothing.
withWriteM :: CaptureState -> IO (Maybe BS.ByteString) -> IO ()
withWriteM s build = withMVar (csWriteLock s) $ \_ -> do
  mb <- build
  case mb of
    Nothing -> pure ()
    Just bs -> do
      off <- readIORef (csByteOffset s)
      BS.hPut (csHandle s) bs
      writeIORef (csByteOffset s) (off + fromIntegral (BS.length bs))

-- | One privacy step (caller holds csWriteLock). Filter off: the input value unchanged. The
-- result is forced here, inside the lock; a filter exception drops the record (fail closed)
-- instead of escaping into the receive loop.
privStep :: CaptureState -> a -> (a -> ()) -> (Priv.PrivState -> (Priv.PrivState, a)) -> IO (Maybe a)
privStep s offVal forceA f = case csPrivacy s of
  Nothing  -> pure (Just offVal)
  Just ref -> do
    st <- readIORef ref
    r <- tryAny (evaluate (let (st', a) = f st in forceA a `seq` st' `seq` (st', a)))
    case r of
      Right (st', a) -> writeIORef ref st' >> pure (Just a)
      Left e -> do
        putStrLn ("[NetCap] privacy filter threw, record dropped: " ++ take 160 (show e))
        hFlush stdout
        pure Nothing

-- | 'try' for the filter's own failures. Asynchronous exceptions (ThreadKilled, timeouts,
-- UserInterrupt) are re-thrown: a kill that lands inside the filter must still kill the
-- thread, not turn into one "record dropped" line and a thread that never stops.
tryAny :: IO b -> IO (Either SomeException b)
tryAny act = do
  r <- try act
  case r of
    Left e | isAsyncEx e -> throwIO e
    _                    -> pure r

isAsyncEx :: SomeException -> Bool
isAsyncEx e = maybe False (const True) (fromException e :: Maybe SomeAsyncException)

forceBS :: BS.ByteString -> ()
forceBS b = BS.length b `seq` ()

writeIdxEntry :: CaptureState -> Word32 -> Word64 -> IO ()
writeIdxEntry s frameNum byteOffset =
  withMVar (csWriteLock s) $ \_ -> do
    let entry = LBS.toStrict $ B.toLazyByteString $ mconcat
          [ B.word32LE frameNum
          , B.word32LE 0                  -- reserved
          , B.word64LE byteOffset
          ]
    BS.hPut (csIdxHandle s) entry

-- | Helper: read+increment a per-stream sequence counter. Wraps at 2^32.
nextSeq :: IORef Word32 -> IO Word32
nextSeq ref = atomicModifyIORef' ref (\n -> (n + 1, n))

-- ============================================================
-- Frame marker
-- ============================================================

-- | Emit a frame marker for the given frame number. Should be called
-- once per opengirl frame, ideally before the frame's network work.
-- Also writes a sidecar .idx entry for random-access scrub.
captureFrameMarker :: Word32 -> IO ()
captureFrameMarker frameNum = do
  m <- readMVar captureSingleton
  case m of
    Nothing -> pure ()
    Just s  -> do
      d <- deltaNs (csStartNs s)
      let rec_ = LBS.toStrict $ B.toLazyByteString $ mconcat
            [ B.word8 tagFrameMarker
            , B.word8 0
            , B.word32LE frameNum
            , B.word64LE d
            ]
      off <- withWrite s rec_
      writeIdxEntry s frameNum off

-- ============================================================
-- UDP recv
-- ============================================================

captureUdpRecv :: BS.ByteString -> IO ()
captureUdpRecv = captureUdp tagUdpRecv csSeqUdpRecv

-- | Record a datagram only after the socket reports a successful send.  The
-- v1 format has always reserved tag 0x01 for this stream, but the production
-- send choke point was never wired to it.  Keeping receive and send recording
-- in the same helper makes their envelope and ordering contracts identical.
captureUdpSend :: BS.ByteString -> IO ()
captureUdpSend = captureUdp tagUdpSend csSeqUdpSend

captureUdp
  :: Word8
  -> (CaptureState -> IORef Word32)
  -> BS.ByteString
  -> IO ()
captureUdp tag selectSeq pkt = do
  m <- readMVar captureSingleton
  case m of
    Nothing -> pure ()
    Just s  -> withWriteM s $ do
      mPkt <- join <$> privStep s (Just pkt) (maybe () forceBS) (\st -> Priv.filterUdp st pkt)
      case mPkt of
        Nothing -> pure Nothing   -- dropped by the privacy filter (fail closed)
        Just pkt' -> do
          seqN <- nextSeq (selectSeq s)
          d    <- deltaNs (csStartNs s)
          pure $ Just $ LBS.toStrict $ B.toLazyByteString $ mconcat
            [ B.word8 tag
            , B.word32LE seqN
            , B.word64LE d
            , B.word16LE 0                               -- HeaderLen=0 for UDP
            , B.word32LE (fromIntegral (BS.length pkt')) -- PayloadLen
            , B.byteString pkt'                          -- Payload
            ]

-- ============================================================
-- EQG event
-- ============================================================

-- | Capture a single EQG event. msgName is the LLSD "message" field
-- value; eventBody is the LLSD "body" value.
--
-- Body is serialized via LLSD binary form (compact). msgName is kept as
-- a separate header field for replay-time message-type filtering without
-- requiring full LLSD parse.
captureEqgEvent :: String -> LLSD.LLSD -> IO ()
captureEqgEvent msgName body = do
  m <- readMVar captureSingleton
  case m of
    Nothing -> pure ()
    Just s  -> withWriteM s $ do
      mBody <- privStep s body rnf (\st -> Priv.filterEqg st msgName body)
      case mBody of
        Nothing -> pure Nothing
        Just body' -> do
          let nameBs = BS8.pack msgName
              bodyBs = LLSDS.serializeBinary body'
          seqN <- nextSeq (csSeqEqg s)
          d    <- deltaNs (csStartNs s)
          let hdrBs = LBS.toStrict $ B.toLazyByteString $ mconcat
                [ B.word16LE (fromIntegral (BS.length nameBs))
                , B.byteString nameBs
                ]
          pure $ Just $ LBS.toStrict $ B.toLazyByteString $ mconcat
            [ B.word8 tagEqgEvent
            , B.word32LE seqN
            , B.word64LE d
            , B.word16LE (fromIntegral (BS.length hdrBs))
            , B.byteString hdrBs
            , B.word32LE (fromIntegral (BS.length bodyBs))
            , B.byteString bodyBs
            ]

-- ============================================================
-- HTTP req / resp
-- ============================================================

-- | Allocate a request-id and write an HTTP_REQ record. Returns the
-- request-id, which the caller passes to 'captureHttpResp' once the
-- response arrives. When capture is inactive, returns 0 (sentinel; the
-- caller should still pass it to captureHttpResp, which is also a no-op).
captureHttpReqAlloc
  :: BS.ByteString  -- ^ HTTP method (e.g., "GET", "POST")
  -> String         -- ^ URL
  -> BS.ByteString  -- ^ Request body (empty for GET)
  -> IO HttpReqId
captureHttpReqAlloc method url body = do
  m <- readMVar captureSingleton
  case m of
    Nothing -> pure 0
    Just s  -> captureHttpReqOn s method url body

captureHttpReqOn :: CaptureState -> BS.ByteString -> String -> BS.ByteString -> IO HttpReqId
captureHttpReqOn s method url body = do
  reqId <- atomicModifyIORef' (csNextReqId s) (\n -> (n + 1, n))
  withWriteM s $ do
    -- The URL is filtered (agent ids in bake paths / ids= queries); a dropped request still
    -- returns its reqId, and its response then pairs with nothing at replay (same as a miss).
    -- rnf, not length: every Char of the filtered URL is forced inside the try, so the
    -- BS8.pack below cannot throw outside it.
    mUrlBody <- privStep s (url, body) (\(u, b) -> rnf u `seq` forceBS b) $ \st0 ->
      let (st1, url') = Priv.filterHttpUrl st0 url
          (st2, body') = Priv.filterHttpBody st1 BS.empty body
      in (st2, (url', body'))
    case mUrlBody of
      Nothing -> pure Nothing
      Just (url', body') -> do
        seqN  <- nextSeq (csSeqHttpReq s)
        d     <- deltaNs (csStartNs s)
        let urlBs = BS8.pack url'
            methodTag = httpMethodTag method
            hdrBs = LBS.toStrict $ B.toLazyByteString $ mconcat
              [ B.word8 methodTag
              , B.word32LE reqId
              , B.word16LE (fromIntegral (BS.length urlBs))
              , B.byteString urlBs
              ]
        pure $ Just $ LBS.toStrict $ B.toLazyByteString $ mconcat
          [ B.word8 tagHttpReq
          , B.word32LE seqN
          , B.word64LE d
          , B.word16LE (fromIntegral (BS.length hdrBs))
          , B.byteString hdrBs
          , B.word32LE (fromIntegral (BS.length body'))
          , B.byteString body'
          ]
  pure reqId

-- | Explicit RenderMaterials-only callsite. v1 request payload already supports
-- body bytes. Content-Type is a separate sidecar keyed by the SAME reqId; no
-- header/layout/version changes and no URL/credentials in the sidecar.
{-# INLINE captureRenderMaterialsRequest #-}
captureRenderMaterialsRequest :: BS.ByteString -> String -> BS.ByteString
                              -> BS.ByteString -> IO HttpReqId
captureRenderMaterialsRequest method url ctype body =
  withMVar captureSingleton $ \cur -> case cur of
    Nothing -> pure 0
    Just s -> do
      reqId <- captureHttpReqOn s method url body
      d <- deltaNs (csStartNs s)
      let row = Aeson.object
            [ "schema" Aeson..= ("render-materials-request-v1" :: String)
            , "req_id" Aeson..= reqId
            , "method" Aeson..= BS8.unpack method
            , "content_type" Aeson..= BS8.unpack ctype
            , "body_bytes" Aeson..= BS.length body
            , "wall_ns" Aeson..= d
            ]
      withMVar (csWriteLock s) $ \_ -> do
        LBS.hPutStr (csMaterialHandle s) (Aeson.encode row <> "\n")
        hFlush (csMaterialHandle s)
        -- The paired binary request is durable before issuing the HTTP call.
        hFlush (csHandle s)
      pure reqId

-- | Write an HTTP_RESP record paired with a previously-allocated reqId.
-- Pass 0 as reqId if the corresponding captureHttpReqAlloc returned 0
-- (capture was inactive at request time) — this call is then a no-op.
captureHttpResp
  :: HttpReqId      -- ^ Request id from captureHttpReqAlloc
  -> Word16         -- ^ HTTP status code
  -> BS.ByteString  -- ^ Content-Type (empty if unknown)
  -> BS.ByteString  -- ^ Response body
  -> IO ()
captureHttpResp reqId status ctype body
  | reqId == 0 = pure ()
  | otherwise  = do
      m <- readMVar captureSingleton
      case m of
        Nothing -> pure ()
        Just s  -> withWriteM s $ do
          mBody <- privStep s body forceBS (\st -> Priv.filterHttpBody st ctype body)
          case mBody of
            Nothing -> pure Nothing
            Just body' -> do
              seqN <- nextSeq (csSeqHttpResp s)
              d    <- deltaNs (csStartNs s)
              let hdrBs = LBS.toStrict $ B.toLazyByteString $ mconcat
                    [ B.word16LE status
                    , B.word32LE reqId
                    , B.word16LE (fromIntegral (BS.length ctype))
                    , B.byteString ctype
                    ]
              pure $ Just $ LBS.toStrict $ B.toLazyByteString $ mconcat
                [ B.word8 tagHttpResp
                , B.word32LE seqN
                , B.word64LE d
                , B.word16LE (fromIntegral (BS.length hdrBs))
                , B.byteString hdrBs
                , B.word32LE (fromIntegral (BS.length body'))
                , B.byteString body'
                ]

-- ============================================================
-- Independent mesh-fetch request ledger
-- ============================================================

-- | Record the mesh request-side lifecycle independently of the binary HTTP
-- stream.  This is deliberately a second file and writer: a fresh high-density
-- recording can distinguish "viewer got the reply" from "the nrpcap producer
-- failed to persist the reply".  It is active exactly when network capture is
-- active and carries no capability URL or exception text.
{-# INLINE captureMeshFetchEvent #-}
captureMeshFetchEvent
  :: String  -- ^ issued | reply_received | timed_out | failed
  -> String  -- ^ protocol mesh UUID
  -> Word64  -- ^ render frame at the request-side producer
  -> Int     -- ^ current protocol avatar-root population
  -> Int     -- ^ attempt number (1-based)
  -> String  -- ^ http | disk | unknown
  -> Int     -- ^ reply byte count, else zero
  -> IO ()
captureMeshFetchEvent event meshUuid renderFrame population attempt source byteCount = do
  m <- readMVar captureSingleton
  case m of
    Nothing -> pure ()
    Just s  -> do
      d <- deltaNs (csStartNs s)
      let row = Aeson.object
            [ "record_type" Aeson..= ("mesh_fetch_event" :: String)
            , "event" Aeson..= event
            , "mesh_uuid" Aeson..= meshUuid
            , "render_frame" Aeson..= renderFrame
            , "population_total" Aeson..= population
            , "attempt" Aeson..= attempt
            , "source" Aeson..= source
            , "byte_count" Aeson..= byteCount
            , "wall_ns" Aeson..= d
            ]
      withMVar (csMeshFetchLock s) $ \_ -> do
        LBS.hPutStr (csMeshFetchHandle s) (Aeson.encode row <> "\n")
        n <- atomicModifyIORef' (csMeshFetchSinceFlush s) (\x -> let y = x + 1 in (y, y))
        -- Decision transitions can be numerous during initial streaming. Flush
        -- terminal events immediately (persisting their preceding issue/decision)
        -- and otherwise every 32 lines: bounded freeze loss without a synchronous
        -- disk flush in every mesh-pump transition.
        when (n >= 32 || event `elem` ["reply_received", "timed_out", "failed"]) $ do
          hFlush (csMeshFetchHandle s)
          writeIORef (csMeshFetchSinceFlush s) 0

#else
-- ============================================================
-- [DEVTOOLS] user flavor: no capture writer. Same exports, same types; every call answers
-- exactly what the dev build answers when OPENGIRL_NETCAPTURE_PATH is unset.
-- ============================================================

{-# INLINE initCaptureFromEnv #-}
initCaptureFromEnv :: IO ()
initCaptureFromEnv = pure ()

{-# INLINE closeCaptureSingleton #-}
closeCaptureSingleton :: IO ()
closeCaptureSingleton = pure ()

{-# INLINE isCaptureActive #-}
isCaptureActive :: IO Bool
isCaptureActive = pure False

{-# INLINE captureFrameMarker #-}
captureFrameMarker :: Word32 -> IO ()
captureFrameMarker _ = pure ()

{-# INLINE captureUdpRecv #-}
captureUdpRecv :: BS.ByteString -> IO ()
captureUdpRecv _ = pure ()

{-# INLINE captureUdpSend #-}
captureUdpSend :: BS.ByteString -> IO ()
captureUdpSend _ = pure ()

{-# INLINE captureEqgEvent #-}
captureEqgEvent :: String -> LLSD.LLSD -> IO ()
captureEqgEvent _ _ = pure ()

{-# INLINE captureHttpReqAlloc #-}
captureHttpReqAlloc :: BS.ByteString -> String -> BS.ByteString -> IO HttpReqId
captureHttpReqAlloc _ _ _ = pure 0

{-# INLINE captureHttpResp #-}
captureHttpResp :: HttpReqId -> Word16 -> BS.ByteString -> BS.ByteString -> IO ()
captureHttpResp _ _ _ _ = pure ()

{-# INLINE captureRenderMaterialsRequest #-}
captureRenderMaterialsRequest :: BS.ByteString -> String -> BS.ByteString
                              -> BS.ByteString -> IO HttpReqId
captureRenderMaterialsRequest _ _ _ _ = pure 0

{-# INLINE captureMeshFetchEvent #-}
captureMeshFetchEvent :: String -> String -> Word64 -> Int -> Int -> String -> Int -> IO ()
captureMeshFetchEvent _ _ _ _ _ _ _ = pure ()
#endif
