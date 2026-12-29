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
  , captureBadge
  , captureRecordBlocked
  , captureKeyBlocked
  , captureSealKey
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
    -- * The files written beside a recording
  , captureAssetNames
    -- * HTTP method tag
  , httpMethodTag
  ) where

-- [DEVTOOLS] The capture WRITER exists only in the capture + dev flavors (cabal -f +capture or
-- -f +dev-tools -> BG_CAPTURE). The user flavor compiles the same exports as no-op stubs at the end of
-- this file: no capture file is ever opened, OPENGIRL_NETCAPTURE_PATH is not read here.
-- Every caller sees the "capture inactive" answers it already handles for ordinary sessions.
-- [CAPTURE] (Envy 2026-12-13) a capture-only build (OpenSuite) forces the privacy filter ON: no
-- opt-out env is read; OPENGIRL_NETCAP_PRIVACY stays a dev-flavor knob.

#if defined(BG_DEV_TOOLS) && !defined(BG_CAPTURE)
#error "dev-tools implies capture: opengirlH.cabal must define BG_CAPTURE whenever it defines BG_DEV_TOOLS"
#endif

#ifndef BG_CAPTURE
import Data.Word (Word8, Word16, Word32, Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified LLCommon.LLSD as LLSD
import qualified Viewer.CaptureSeal as CS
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
import Data.Bits ((.|.))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Viewer.CaptureSeal as CS
import Viewer.AssetUrlClass (isSealedAssetUrl)
#if defined(mingw32_HOST_OS)
import Foreign.C.String (CString, CWString, withCString, withCWString)
import Foreign.Ptr (FunPtr, Ptr, nullFunPtr, nullPtr)
#endif
#endif

#ifdef BG_CAPTURE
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

#ifdef BG_CAPTURE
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
    -- [SEAL] capture-only builds: the user's seal key (Nothing = dev build, clear bodies), the reqIds
    -- whose URL classifies as an asset (their response body is sealed), and counters for the close line.
  , csSeal         :: !(Maybe CS.SealKey)
  , csSealReqs     :: !(IORef (Set.Set Word32))
  , csSealCount    :: !(IORef (Int, Int))          -- (bodies sealed, plaintext bytes)
    -- [RELEASE-FILTER] datagrams the privacy filter dropped, per message number ("High 5", "Low 300",
    -- "undecodable"), for the close line. Message numbers only: no payload byte is kept.
  , csDropTypes    :: !(IORef (Map.Map String Int))
  }

-- | Global singleton. Nothing => capture inactive (all calls no-op).
{-# NOINLINE captureSingleton #-}
captureSingleton :: MVar (Maybe CaptureState)
captureSingleton = unsafePerformIO (newMVar Nothing)

-- | [CAPTURE] 2026-12-13 the REC badge's answer, kept OUTSIDE 'captureSingleton' so the render
-- thread never waits on a capture write ('captureRenderMaterialsRequest' holds the singleton
-- across a row write). Written only at open and close. Nothing = not recording; Just p =
-- a capture file is open, p = the privacy filter is on.
{-# NOINLINE captureBadgeRef #-}
captureBadgeRef :: IORef (Maybe Bool)
captureBadgeRef = unsafePerformIO (newIORef Nothing)

-- | [CAPTURE] REC badge state (one IORef read, never blocks): Nothing = not recording,
-- Just privacyOn while a capture file is open.
captureBadge :: IO (Maybe Bool)
captureBadge = readIORef captureBadgeRef

-- | [SEAL] the key this process seals with ("Viewer.CaptureSeal".writerSealKey, set at capture open,
-- never cleared). Nothing = not sealing (no capture opened, or a dev build). One IORef read.
captureSealKey :: IO (Maybe CS.SealKey)
captureSealKey = CS.writerSealKey

-- | [SEAL] True once a recording was asked for and refused because the seal key store could not
-- be opened (fail closed: a capture-only build never writes asset bodies in the clear).
{-# NOINLINE captureKeyBlockedRef #-}
captureKeyBlockedRef :: IORef Bool
captureKeyBlockedRef = unsafePerformIO (newIORef False)

-- | [SEAL] see 'captureKeyBlockedRef'. One IORef read (the REC badge).
captureKeyBlocked :: IO Bool
captureKeyBlocked = readIORef captureKeyBlockedRef

-- | [CAPTURE] 2026-12-13 part c (Envy; owner: block recording for Linux users for now). True once
-- 'initCaptureFromEnv' was asked to record (OPENGIRL_NETCAPTURE_PATH set) and refused because the
-- viewer runs under Wine. Written once, at init; read by the REC badge to say why nothing records.
{-# NOINLINE captureBlockedRef #-}
captureBlockedRef :: IORef Bool
captureBlockedRef = unsafePerformIO (newIORef False)

-- | [CAPTURE] True when a recording was asked for but refused under Wine (Linux). One IORef read.
captureRecordBlocked :: IO Bool
captureRecordBlocked = readIORef captureBlockedRef

-- | [CAPTURE] Is this process running under Wine? Wine identifies itself with an extra ntdll
-- export, @wine_get_version@ (its documented self-identification route); Windows' own ntdll has
-- no such export, and ntdll is mapped into every Windows process. Dev builds only: the test knob
-- OPENGIRL_NETCAP_FAKE_WINE=1 answers True, so the refusal path can be proven on a Windows box.
runningUnderWine :: IO Bool
runningUnderWine = do
#ifdef BG_DEV_TOOLS
  fake <- lookupEnv "OPENGIRL_NETCAP_FAKE_WINE"
  if fake == Just "1" then pure True else wineExportPresent
#else
  wineExportPresent
#endif

wineExportPresent :: IO Bool
#if defined(mingw32_HOST_OS)
wineExportPresent =
  withCWString "ntdll.dll" $ \dllName -> do
    hMod <- c_GetModuleHandleW dllName
    if hMod == nullPtr
      then pure False
      else withCString "wine_get_version" $ \procName -> do
        fn <- c_GetProcAddress hMod procName
        pure (fn /= nullFunPtr)

foreign import ccall unsafe "GetModuleHandleW"
  c_GetModuleHandleW :: CWString -> IO (Ptr ())

foreign import ccall unsafe "GetProcAddress"
  c_GetProcAddress :: Ptr () -> CString -> IO (FunPtr ())
#else
wineExportPresent = pure False
#endif

-- ============================================================
-- Lifecycle
-- ============================================================

-- | Read OPENGIRL_NETCAPTURE_PATH; if set, open capture file and start
-- writing. Idempotent — second invocation with capture already open is
-- a no-op (logs a warning). [CAPTURE] part c: under Wine (Linux) no file is opened at all; the
-- refusal is printed once and 'captureRecordBlocked' turns True for the REC badge.
initCaptureFromEnv :: IO ()
initCaptureFromEnv = do
  mPath <- lookupEnv "OPENGIRL_NETCAPTURE_PATH"
  case mPath of
    Nothing   -> pure ()
    Just path -> do
      wine <- runningUnderWine
      if wine
        then do
          putStrLn "[NetCap] Recording isn't supported on Linux yet (Wine detected): no capture file opened"
          hFlush stdout
          writeIORef captureBlockedRef True
        else modifyMVar_ captureSingleton $ \cur -> case cur of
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
              writeIORef captureBadgeRef (Just (maybe False (const True) (csPrivacy s)))
              pure (Just s)

openCaptureImpl :: FilePath -> IO CaptureState
openCaptureImpl path = do
  -- [SEAL] SEAL_SPEC r2 section 2: the key comes FIRST, before any file exists. A capture-only
  -- build that cannot get it refuses the whole recording (fail closed, never clear bodies);
  -- dev builds keep clear bodies (the fleet's replay oracles and audits read them).
#ifdef BG_DEV_TOOLS
  let mSeal = Nothing :: Maybe CS.SealKey
#else
  ek <- CS.loadOrCreateSealKey
  mSeal <- case ek of
    Right k -> pure (Just k)
    Left why -> do
      writeIORef captureKeyBlockedRef True
      throwIO (userError ("recording unavailable (" ++ why ++ "): sealed recordings need this Windows user's key, and nothing is ever recorded in the clear"))
#endif
  CS.setWriterSealKey mSeal   -- the badge + the record-end bundle (AssetVacuum -> storeBundleAsset) read it
  h <- openBinaryFile path WriteMode
  hSetBuffering h (BlockBuffering (Just (1024 * 1024)))  -- 1 MB buffer
  hIdx <- openBinaryFile (path ++ ".idx") WriteMode
  hSetBuffering hIdx (BlockBuffering (Just (64 * 1024)))
  hMesh <- openBinaryFile (path ++ ".meshfetch.jsonl") WriteMode
  hSetBuffering hMesh (BlockBuffering (Just (64 * 1024)))
  hMaterial <- openBinaryFile (path ++ ".rendermaterials.jsonl") WriteMode
  hSetBuffering hMaterial LineBuffering
  startNs <- nowNs
#ifdef BG_DEV_TOOLS
  privOn <- Priv.privacyOnFromEnvValue <$> lookupEnv "OPENGIRL_NETCAP_PRIVACY"
  privRef <- if privOn then Just <$> newIORef Priv.emptyPrivState else pure Nothing
  putStrLn $ if privOn
    then "[NetCap] privacy filter ON: chat/IM text and names dropped, agent ids replaced (OPENGIRL_NETCAP_PRIVACY=0 opts out)"
    else "[NetCap] privacy filter OFF (OPENGIRL_NETCAP_PRIVACY=0): this capture holds chat, IM text, names and agent ids"
#else
  -- [CAPTURE] capture-only build: privacy is FORCED on, no env is read (Envy 2026-12-13).
  let privOn = True
  privRef <- Just <$> newIORef Priv.emptyPrivState
  putStrLn "[NetCap] privacy filter ON (forced in this build): messages, fields, ids and words are written as they are only when a list names them; chat, IM text and hover text empty, names and other ids replaced by stand-ins, other text by tokens, unlisted messages dropped"
#endif
  case mSeal of
    Nothing -> pure ()
    Just k -> putStrLn ("[NetCap] seal ON: asset bodies + the asset bundle are encrypted to this Windows user (key "
                        ++ concatMap hex2 (BS.unpack (CS.sealKeyFingerprint k)) ++ "); another PC or user cannot open them")
  hFlush stdout
  -- Write file header (32 bytes)
  let hdr = LBS.toStrict $ B.toLazyByteString $ mconcat
        [ B.byteString magic                          -- 8
        , B.word32LE formatVersion                    -- 4
        , B.word64LE (writerStartNs startNs)          -- 8
        , B.word32LE 0                                -- 4 (CircuitFlags=0)
        , B.word8 (if privOn then 1 else 0)           -- reserved[0]: 1 = privacy-filtered (v1); replay ignores it
          -- [SEAL] bytes 25-31: seal flags (bit0 bodies, bit1 bundle), key fingerprint (4), 0, 0;
          -- a clear capture keeps 7 zero bytes (Viewer.CaptureSeal.sealHeaderTail)
        , B.byteString (CS.sealHeaderTail ((\k -> (CS.sealFlagBodies .|. CS.sealFlagBundle, k)) <$> mSeal))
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
  sealReqs <- newIORef Set.empty
  sealCount <- newIORef (0, 0)
  dropTypes <- newIORef Map.empty
  lk  <- newMVar ()
  meshLk <- newMVar ()
  meshSinceFlush <- newIORef 0
  LBS.hPutStr hMesh $ Aeson.encode (Aeson.object
    [ "record_type" Aeson..= ("mesh_fetch_ledger_header" :: String)
    , "schema" Aeson..= ("opengirl-mesh-fetch-ledger-v1" :: String)
    -- [SIDECAR-PATH] A fixed word: no file of a recording has its own name or its folder's in it.
    -- Only reader: tools/nrpcap_avatar_audit.py (record_type + schema).
    , "capture" Aeson..= ("recording" :: String)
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
    , csSeal = mSeal
    , csSealReqs = sealReqs
    , csSealCount = sealCount
    , csDropTypes = dropTypes
    }

hex2 :: Word8 -> String
hex2 w = [hexDigit (w `div` 16), hexDigit (w `mod` 16)]
  where hexDigit d = "0123456789abcdef" !! fromIntegral d

-- | Flush + close singleton. Safe to call on shutdown even if capture
-- was never active.
closeCaptureSingleton :: IO ()
closeCaptureSingleton = modifyMVar_ captureSingleton $ \cur -> case cur of
  Nothing -> pure Nothing
  Just s  -> do
    writeIORef captureBadgeRef Nothing
    writeIORef closedPrivacyRef (csPrivacy s)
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
                ++ " tokens_issued=" ++ show (Priv.psTokensIssued st)
                ++ " assets_stripped=" ++ show (Priv.psAssetsStripped st)
                ++ " filters=" ++ writerFilterSet
        dts <- readIORef (csDropTypes s)
        putStrLn $ "[NetCap] privacy: udp_dropped_types="
                ++ (if Map.null dts then "none"
                    else unwords [ k ++ "=" ++ show n | (k, n) <- Map.toList dts ])
        mapM_ (putStrLn . ("[NetCap] privacy: " ++)) (Priv.otherDaysLine st)
    case csSeal s of
      Nothing -> pure ()
      Just _ -> do
        (nSealed, nBytes) <- readIORef (csSealCount s)
        putStrLn $ "[NetCap] seal: bodies_sealed=" ++ show nSealed ++ " plaintext_bytes=" ++ show nBytes
    putStrLn $ "[NetCap] Closed: " ++ csCapturePath s
    hFlush stdout
    pure Nothing

-- | The filter's table of the recording that was closed last ('captureAssetNames').
{-# NOINLINE closedPrivacyRef #-}
closedPrivacyRef :: IORef (Maybe (IORef Priv.PrivState))
closedPrivacyRef = unsafePerformIO (newIORef Nothing)

-- | The names of assets in the files that are written when a recording has ended (the list and the folder beside it): the
-- stand-ins of the recording itself. The argument: the pictures of avatars' looks; each of them gets one. A development build
-- keeps every name.
captureAssetNames :: [String] -> IO (String -> String)
captureAssetNames looks = do
  mRef <- readIORef closedPrivacyRef
  case mRef of
    Nothing  -> pure (snd (writerAssetNames looks Priv.emptyPrivState))
    Just ref -> atomicModifyIORef' ref (writerAssetNames looks)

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

-- | [RELEASE-FILTER] 2026-12-19 (Envy GO 00:3x, lane-SUITE; sealG2 G4: the capture-only build
-- called the INTERNAL filters, allow-by-default, udp_dropped=0). Which privacy filters this
-- flavour's writer calls:
--   * capture-only build (OpenSuite record build, BG_CAPTURE without BG_DEV_TOOLS): the Duet-77
--     RELEASE filters, DENY BY DEFAULT (Viewer.NetCapPrivacy: no-layout datagrams off the allow list
--     dropped, kept text -> txt#N tokens, hover text empty, non-LLSD / non-asset HTTP bodies empty).
--     One exception, at the call site in 'captureHttpResp': a SEALED asset response keeps the
--     internal body filter (the bytes stay, then the seal encrypts them).
--   * dev flavour (fleet / dev-tools recordings): the INTERNAL filters, unchanged.
-- Proof: capture-release-selftest (compiled -DBG_CAPTURE only) writes the same planted input
-- through this writer and through the internal filters.
writerFilterUdp :: Priv.Way -> Priv.PrivState -> BS.ByteString -> (Priv.PrivState, Maybe BS.ByteString)
-- writerFilterEqg: Nothing = drop the event ([GROUP-ID] 12-19 / [EQ-ALLOW] 12-20: the release flavour
-- keeps only 'Priv.releaseEqgAllowNames' minus 'Priv.releaseEqgDropNames'; the internal flavour never
-- drops an event).
writerFilterEqg :: Priv.PrivState -> String -> LLSD.LLSD -> (Priv.PrivState, Maybe LLSD.LLSD)
writerFilterHttpBody :: Priv.PrivState -> BS.ByteString -> BS.ByteString -> (Priv.PrivState, BS.ByteString)
-- writerFilterHttpUrl: [ASSET-ID] 12-21 the release flavour also tokens a landmark_id= value (own inventory).
writerFilterHttpUrl :: Priv.PrivState -> String -> (Priv.PrivState, String)
-- writerFilterCtype: the release flavour writes a content type only as its list has it ('Priv.releaseCtypes').
writerFilterCtype :: BS.ByteString -> BS.ByteString
-- writerStartNs: the release flavour writes the day of the start only ('Priv.releaseStartNs').
writerStartNs :: Word64 -> Word64
writerFilterSet :: String
writerAssetNames :: [String] -> Priv.PrivState -> (Priv.PrivState, String -> String)
#ifdef BG_DEV_TOOLS
writerFilterUdp _    = Priv.filterUdp
writerFilterEqg st n b = fmap Just (Priv.filterEqg st n b)
writerFilterHttpBody = Priv.filterHttpBody
writerFilterHttpUrl  = Priv.filterHttpUrl
writerFilterCtype    = id
writerStartNs        = id
writerFilterSet      = "internal"
writerAssetNames _ st = (st, id)
#else
writerFilterUdp      = Priv.filterUdpReleaseOn
writerFilterEqg      = Priv.filterEqgReleaseM
writerFilterHttpBody = Priv.filterHttpBodyRelease
writerFilterHttpUrl  = Priv.filterHttpUrlRelease
writerFilterCtype    = Priv.filterCtypeRelease
writerStartNs        = Priv.releaseStartNs
writerFilterSet      = "release"
writerAssetNames looks st = let st' = Priv.learnLooks looks st in (st', Priv.assetNameOut st')
#endif

-- | [CHILD-REGION] 2026-12-19 (lane-SUITE; Envy GO 23:1x): one EQ record through this flavour's
-- filters. A child-region record (a neighbour region's raw datagram or child event, wrapped) first
-- has its payload filtered by the SAME UDP / EQ filters as a top-level record
-- ('Priv.filterChildRecordWith'); a payload the UDP filter drops drops the whole record. Then the
-- record itself goes through the EQ filter as before. Nothing = drop the record.
writerFilterEqgRecord :: Priv.PrivState -> String -> LLSD.LLSD -> (Priv.PrivState, Maybe LLSD.LLSD)
writerFilterEqgRecord st0 msgName body =
  case Priv.filterChildRecordWith writerFilterUdp writerFilterEqg st0 msgName body of
    (st1, Nothing)    -> (st1, Nothing)
    (st1, Just body1) -> writerFilterEqg st1 msgName body1

-- | [CHILD-REGION] Count a dropped child-region record: under "child_" + its datagram's message number
-- for "recv" / "sent", else "child_other" (caller holds the write lock).
noteDroppedChild :: CaptureState -> LLSD.LLSD -> IO ()
noteDroppedChild s body = case body of
  LLSD.LLSDMap m
    | Just (LLSD.LLSDString a) <- Map.lookup "action" m, a `elem` ["recv", "sent"]
    , Just (LLSD.LLSDBinary p) <- Map.lookup "payload" m -> noteDroppedUdpAs "child_" s p
  _ -> noteDroppedUdpAs "child_other_" s BS.empty

-- | [GROUP-ID] 2026-12-19: count a dropped top-level event-queue event under "eqg_" + its name (caller
-- holds the write lock). The release flavour drops every event off 'Priv.releaseEqgAllowNames' (and
-- 'Priv.releaseEqgDropNames'); the close line's
-- udp_dropped_types then shows e.g. eqg_AgentGroupDataUpdate=1 (the G4 mechanism witness on real data).
noteDroppedEqg :: CaptureState -> String -> IO ()
noteDroppedEqg s name = do
  let key = "eqg_" ++ map (\c -> if c == ' ' then '_' else c) name
  r <- tryAny (evaluate (length key))
  case r of
    Right _ -> atomicModifyIORef' (csDropTypes s) (\m -> (Map.insertWith (+) key 1 m, ()))
    Left _  -> pure ()

-- | [RELEASE-FILTER] Count one dropped datagram under its message number (caller holds the write
-- lock). Only the number is kept, so the close line can list the dropped TYPES.
noteDroppedUdp :: CaptureState -> BS.ByteString -> IO ()
noteDroppedUdp = noteDroppedUdpAs ""

noteDroppedUdpAs :: String -> CaptureState -> BS.ByteString -> IO ()
noteDroppedUdpAs pfx s pkt = do
  let key = (pfx ++) $ case Priv.splitUdp pkt >>= Priv.decodeMsgNum . Priv.upBody of
        Just (mn, _) -> map (\c -> if c == ' ' then '_' else c) (show mn)
        Nothing      -> "undecodable"
  r <- tryAny (evaluate (length key))
  case r of
    Right _ -> atomicModifyIORef' (csDropTypes s) (\m -> (Map.insertWith (+) key 1 m, ()))
    Left _  -> pure ()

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
      mPkt <- join <$> privStep s (Just pkt) (maybe () forceBS) (\st -> writerFilterUdp (Priv.Way (tag == tagUdpSend) BS.empty) st pkt)
      case mPkt of
        Nothing -> do             -- dropped by the privacy filter (fail closed)
          noteDroppedUdp s pkt
          pure Nothing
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
      mBody <- join <$> privStep s (Just body) (maybe () rnf) (\st -> writerFilterEqgRecord st msgName body)
      case mBody of
        Nothing -> do
          if msgName `elem` Priv.childRecordNames
            then noteDroppedChild s body
            else noteDroppedEqg s msgName   -- [GROUP-ID] close line: eqg_<name>=N
          pure Nothing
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
  -- [SEAL] SEAL_SPEC section 4 (+ r2 M1): an asset URL (texture / mesh / animation / bake, and every
  -- other ?<kind>_id= asset fetch: sound, material, landmark ...; AssetUrlClass.isSealedAssetUrl, read
  -- on the URL as issued) marks this reqId: its response body is sealed in 'captureHttpResp'.
  -- Caps / LLSD / event traffic stays clear.
  case csSeal s of
    Just _ | isSealedAssetUrl url ->
      atomicModifyIORef' (csSealReqs s) (\m -> (Set.insert reqId m, ()))
    _ -> pure ()
  withWriteM s $ do
    -- The URL is filtered (agent ids in bake paths / ids= queries); a dropped request still
    -- returns its reqId, and its response then pairs with nothing at replay (same as a miss).
    -- rnf, not length: every Char of the filtered URL is forced inside the try, so the
    -- BS8.pack below cannot throw outside it.
    mUrlBody <- privStep s (url, body) (\(u, b) -> rnf u `seq` forceBS b) $ \st0 ->
      let (st1, url') = writerFilterHttpUrl st0 url
          (st2, body') = writerFilterHttpBody st1 BS.empty body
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
          -- [SEAL] take this reqId out of the seal set FIRST, so a response the privacy filter drops
          -- does not leave it behind (r2 review L1).
          mKey <- case csSeal s of
            Nothing -> pure Nothing
            Just k -> atomicModifyIORef' (csSealReqs s) $ \m ->
              if Set.member reqId m then (Set.delete reqId m, Just k) else (m, Nothing)
          -- [RELEASE-FILTER] a SEALED asset response keeps its bytes (the internal filter leaves an asset
          -- body as it is) and is then encrypted below; every other response takes the writer's filter
          -- (capture-only build: release, which would EMPTY an asset body).
          let filt = case mKey of
                Just _  -> Priv.filterHttpBody
                Nothing -> writerFilterHttpBody
          mBody <- privStep s body forceBS (\st -> filt st ctype body)
          case mBody of
            Nothing -> pure Nothing
            Just body0 -> do
              -- [SEAL] after the privacy filter, inside the same write lock (SEAL_SPEC section 4/5):
              -- an asset response's body = nonce || ct || tag and its content type gains
              -- "; x-bg-sealed=1". The record layout is unchanged.
              (ctype', body') <- case mKey of
                Nothing -> pure (writerFilterCtype ctype, body0)
                Just k -> do
                  sealed <- CS.sealHttpBody k reqId status body0
                  atomicModifyIORef' (csSealCount s) (\(n, b) -> ((n + 1, b + BS.length body0), ()))
                  pure (CS.markSealedCtype (writerFilterCtype ctype), sealed)
              seqN <- nextSeq (csSeqHttpResp s)
              d    <- deltaNs (csStartNs s)
              let hdrBs = LBS.toStrict $ B.toLazyByteString $ mconcat
                    [ B.word16LE status
                    , B.word32LE reqId
                    , B.word16LE (fromIntegral (BS.length ctype'))
                    , B.byteString ctype'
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

{-# INLINE captureBadge #-}
captureBadge :: IO (Maybe Bool)
captureBadge = pure Nothing

{-# INLINE captureRecordBlocked #-}
captureRecordBlocked :: IO Bool
captureRecordBlocked = pure False

{-# INLINE captureKeyBlocked #-}
captureKeyBlocked :: IO Bool
captureKeyBlocked = pure False

{-# INLINE captureSealKey #-}
captureSealKey :: IO (Maybe CS.SealKey)
captureSealKey = pure Nothing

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

{-# INLINE captureAssetNames #-}
captureAssetNames :: [String] -> IO (String -> String)
captureAssetNames _ = pure id
#endif
