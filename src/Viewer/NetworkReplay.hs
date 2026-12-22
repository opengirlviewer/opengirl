{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
-- | Network-replay tooling — replay reader (Phase 2a).
--
-- Reads .nrpcap files written by 'Viewer.NetworkCapture' (format spec v1
-- in memory/project_network_replay_capture_format_spec_v1.md). Activated
-- via CLI flags --replay-mode + --replay-capture <path>.
--
-- Architecture (per project_network_replay_phase2_design.md §3):
--   * Pre-pass walks entire capture, builds:
--       - Record vector (in capture order)
--       - HTTP response cache, keyed by URL (consumed FIFO per URL)
--       - Frame-index vector (frameNum -> record-position)
--   * Consumer threads (runReceiveLoop, runEventQueue) check
--     'isReplayActive'; if true, they drain UDP/EQG queues this module
--     exposes instead of hitting the network.
--   * HTTP intercepts (httpResponseToOffHeapBS, httpLbsCaptured) call
--     'lookupReplayHttpResponse' to return a canned response.
--   * The render-loop calls 'advanceReplayToFrame' once per frame,
--     which walks the record stream up to the next FRAME_MARKER,
--     pushing UDP/EQG records into their consumer queues.
--
-- HC#1 deliverable: this module compiles; --replay-mode/--replay-capture
-- args parse. Runtime correctness verified incrementally toward HC#2/HC#3.
module Viewer.NetworkReplay
  ( -- * Lifecycle / activation
    initReplayFromArgs
  , closeReplaySingleton
  , isReplayActive
    -- * HC#3.3 synchronous-replay-processing — handler registry
    -- OpenGirl.hs registers UDP/EQG handlers AFTER newUdpConfig +
    -- makeEQCallback are constructed, BEFORE the frame loop starts.
    -- When set, advanceReplayToFrame calls them inline on the main
    -- thread instead of writing to consumer queues. Unset = HC#2
    -- runReplayTest backward-compat (queue-write path).
  , registerReplayHandlers
  , clearReplayHandlers
    -- * CLI flag accessors
  , getReplayDeterministicTime
  , getReplayForceTimeOfDay
  , getReplayHeadless
  , getReplayTPoseMode
  , getReplayCapturePath
  , getReplayFrameTarget
  , getReplayDurationTargetSec
  , getReplayRunElapsedNs
  , replayDurationReached
    -- * Synthesized session info (extracted from capture pre-pass)
  , ReplayedSessionInfo(..)
  , getReplayedSessionInfo
    -- * Per-frame driver
  , advanceReplayToFrame
  , resetReplayToFrame            -- replay-scrubbing-v1: backward seek
  , replayTotalFrames
  , replayCurrentFrameIdx
  , replayLastFrameNum
  , replayQueuesEmpty
  , replayPosAndCounts
    -- * replay-pacing-v1 — wall-clock schedule lookups (ReplayDriver)
  , replayCaptureOffsetNsOfFrame
  , replayFrameTargetForOffsetNs
    -- * Consumer queues — UDP/EQG
  , takeNextReplayUdp
  , takeNextReplayEqg
    -- * HTTP response cache
  , lookupReplayHttpResponse
  , lookupReplayMaterialResponse
    -- * [SEAL] replay unseal (SEAL_SPEC r2 section 8)
  , ReplaySeal(..)
  , clearReplaySeal
  , replaySealOf
  , openCannedBody
  , sealedBodyOffHeap
  , getReplaySeal
  , replayIsSealed
  , noteSealOutcome
  , replaySealCounts
  , replaySealSummary
  , otherPcSentence
  , replayCapturedUrlStatuses
    -- * Baked-avatar-texture (appearance service) base URL
  , bakeBaseOfUrl
  , replayBakeBaseFallback
    -- * Diagnostic
  , replayStatusSummary
    -- * HC#2 self-contained test driver
  , runReplayTest
  ) where

import Viewer.LaunchManifest (maskAvatarId)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (SomeException, try, evaluate)
import Control.Monad (when, unless)
import Data.Char (isHexDigit)
import Data.IORef
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Clock (getMonotonicTimeNSec)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import System.IO
  ( IOMode(ReadMode), withBinaryFile, hFileSize, hGetBuf, hFlush, stdout
  , stderr, hPutStrLn
  )
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Foreign.Marshal.Alloc (mallocBytes, finalizerFree)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Marshal.Utils (copyBytes)
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Unsafe as BSU
import Foreign.ForeignPtr (newForeignPtr)
import LLCommon.OffHeapGauge (trackOffHeapSite, OffHeapSite(..))

import Data.Bits (testBit, (.&.))
import qualified LLCommon.LLSD as LLSD
import qualified LLCommon.LLSDSerialize as LLSDS
import LLMessage.Circuit (pattern LL_ACK_FLAG, pattern LL_PACKET_ID_SIZE)
import LLMessage.ZeroCoding (zeroCodeDecode)
import Viewer.ReplayCounts (RecKind (..), PosCounts (..), zeroCounts, advanceCounts, prefixCounts)
import qualified Viewer.MaterialReplay as MR
import qualified Viewer.CaptureSeal as CS
import qualified Viewer.ReplaySealGuard as RSG

-- ============================================================
-- Format constants (mirror NetworkCapture v1)
-- ============================================================

magic :: BS.ByteString
magic = BS8.pack "NRPCAP\0\0"

formatVersion :: Word32
formatVersion = 1

tagFrameMarker, tagUdpRecv, tagUdpSend, tagHttpReq, tagHttpResp, tagEqgEvent :: Word8
tagFrameMarker = 0xFF
tagUdpRecv     = 0x00
tagUdpSend     = 0x01
tagHttpReq     = 0x02
tagHttpResp    = 0x03
tagEqgEvent    = 0x04

-- ============================================================
-- Record types (parsed in-memory)
-- ============================================================

data ReplayRecord
  = RrFrameMarker !Word32 !Word64                         -- frameNum, wallNs
  | RrUdpRecv !Word32 !Word64 !BS.ByteString              -- seqN, wallNs, payload
  | RrHttpReq !Word32 !Word64 !Word32 !Word8 !BS.ByteString !BS.ByteString
                                                          -- seqN, wallNs, reqId, method, url, body
  | RrHttpResp !Word32 !Word64 !Word32 !Word16 !BS.ByteString !BS.ByteString
                                                          -- seqN, wallNs, reqId, status, ctype, body
  | RrEqgEvent !Word32 !Word64 !BS.ByteString !BS.ByteString
                                                          -- seqN, wallNs, msgName, llsdBody

-- ============================================================
-- Replay state singleton
-- ============================================================

data ReplaySettings = ReplaySettings
  { rsCapturePath        :: !FilePath
  , rsDeterministicTime  :: !Bool
  , rsForceTimeOfDay     :: !(Maybe Int)
  , rsHeadless           :: !Bool
  , rsFrameTarget        :: !(Maybe Word32)
  , rsDurationTargetSec  :: !(Maybe Word64)
  } deriving (Show)

defaultSettings :: FilePath -> ReplaySettings
defaultSettings p = ReplaySettings
  { rsCapturePath       = p
  , rsDeterministicTime = False
  , rsForceTimeOfDay    = Nothing
  , rsHeadless          = False
  , rsFrameTarget       = Nothing
  , rsDurationTargetSec = Nothing
  }

-- | Synthesized session info extracted from the capture. Phase 2a only
-- populates fields that downstream code reads BEFORE first network event;
-- the AgentId/SessionId/CircuitCode are extracted from the first
-- UseCircuitCode-class UDP packet in the capture (best-effort heuristic).
-- Replay mode synthesizes a 'SimConnection'-equivalent for OpenGirl.hs
-- to skip login flow.
data ReplayedSessionInfo = ReplayedSessionInfo
  { rsiAgentId       :: !(Maybe BS.ByteString)  -- 16-byte UUID
  , rsiSessionId     :: !(Maybe BS.ByteString)  -- 16-byte UUID
  , rsiCircuitCode   :: !(Maybe Word32)
  , rsiCapsByName    :: !(Map.Map String String) -- cap name -> URL (best-effort from HTTP_REQ URLs)
  , rsiHeaderStartNs :: !Word64
  } deriving (Show)

emptyReplayedSessionInfo :: ReplayedSessionInfo
emptyReplayedSessionInfo = ReplayedSessionInfo
  { rsiAgentId       = Nothing
  , rsiSessionId     = Nothing
  , rsiCircuitCode   = Nothing
  , rsiCapsByName    = Map.empty
  , rsiHeaderStartNs = 0
  }

data ReplayState = ReplayState
  { replSettings        :: !ReplaySettings
  , replRecords         :: !(V.Vector ReplayRecord)
  , replFrameIndex      :: !(V.Vector (Word32, Int))   -- (frameNum, vector-idx)
  , replPosRef          :: !(IORef Int)                -- next record index to advance through
  , replPosCountsRef    :: !(IORef PosCounts)          -- (pos, udp, eqg, resp) running totals over [0, pos)
  , replCurrentFrameRef :: !(IORef Word32)             -- last-acknowledged-frame
  , replHttpByUrl       :: !(Map.Map String [(Word32, Word16, BS.ByteString, BS.ByteString)])
                                                       -- URL -> FIFO list of (reqId, status, ctype, body)
  , replHttpUrlConsumed :: !(IORef (Map.Map String Int))  -- per-URL position
  , replMaterialExact :: !MR.ExactIndex
  , replMaterialConsumed :: !(IORef (Map.Map MR.ExactKey Int))
  , replUdpQueue        :: !(TQueue BS.ByteString)
  , replEqgQueue        :: !(TQueue (String, LLSD.LLSD))
  , replSessionInfo     :: !ReplayedSessionInfo
  , replRunStartNsRef   :: !(IORef (Maybe Word64))
  , replSeal            :: !ReplaySeal                 -- [SEAL] header flags + the key, built once at load
  }

-- | [SEAL] What the capture header says (byte 25) and the key this replay opens with.
-- Built ONCE in 'loadCapture': DPAPI runs there, never at serve time. Fully forced before the
-- 'ReplayState' is published (strict fields), so serve threads only read evaluated values.
-- 'Left' 'CS.SealNoKey' / 'CS.SealFp' = this Windows user has no key / another key: every
-- sealed body of this replay is ABSENT.
data ReplaySeal = ReplaySeal
  { rsealBodies :: !Bool                              -- ^ header byte 25 bit0: asset bodies sealed
  , rsealBundle :: !Bool                              -- ^ header byte 25 bit1: vacuum bundle sealed
  , rsealKey    :: !(Either CS.SealErr CS.SealKey)
  }

-- | A clear capture: nothing sealed, no key ever loaded.
clearReplaySeal :: ReplaySeal
clearReplaySeal = ReplaySeal False False (Left CS.SealNoKey)

-- | Pure: the seal state for header flags + header fingerprint + this user's key. A key whose
-- fingerprint differs from the header's is 'CS.SealFp' (another PC / Windows account); the AEAD
-- tag would also refuse it, this only names the reason for the counter.
{-# INLINE replaySealOf #-}
replaySealOf :: Bool -> Bool -> BS.ByteString -> Either CS.SealErr CS.SealKey -> ReplaySeal
replaySealOf bodies bundle capFp ek = ReplaySeal bodies bundle $ case ek of
  Right k | CS.sealKeyFingerprint k /= capFp -> Left CS.SealFp
  _                                          -> ek

{-# NOINLINE replaySingleton #-}
replaySingleton :: MVar (Maybe ReplayState)
replaySingleton = unsafePerformIO (newMVar Nothing)

-- ============================================================
-- HC#3.3 synchronous-replay-processing handler registry
-- ============================================================
-- Two MVar singletons hold optional inline-dispatch handlers. The
-- pump (advanceReplayToFrame -> pumpUntilFrame) reads them once per
-- frame and, when set, calls them on the main thread instead of
-- writing UDP payloads / EQG events to consumer TQueues. The forked
-- recv-loop + EQG-poll threads continue running but see empty
-- queues (cheap idle). This eliminates the cross-thread interleave
-- race that prevented engine-state byte-identical determinism at
-- HC#3.2 close-out.
--
-- One-time-set discipline: registerReplayHandlers is called exactly
-- once at viewer startup (OpenGirl.hs after newUdpConfig +
-- makeEQCallback). Calling twice replaces handlers and logs a WARN
-- (defensive — the contract is "set once per replay activation").
-- clearReplayHandlers tears down on closeReplaySingleton for shutdown
-- symmetry and to support test-driver re-entry.
--
-- Backward compatibility: when handlers are unset, the pump falls
-- back to TQueue writes — preserves the HC#2 runReplayTest path
-- which drains queues itself + the HC#3.1 recv-loop / EQG-poll
-- queue-drain paths in --replay-mode prior to handler registration.

{-# NOINLINE replayUdpHandler #-}
replayUdpHandler :: MVar (Maybe (BS.ByteString -> IO ()))
replayUdpHandler = unsafePerformIO (newMVar Nothing)

{-# NOINLINE replayEqgHandler #-}
replayEqgHandler :: MVar (Maybe ((String, LLSD.LLSD) -> IO ()))
replayEqgHandler = unsafePerformIO (newMVar Nothing)

-- | Register UDP + EQG inline-dispatch handlers for synchronous-
-- replay-processing. OpenGirl.hs calls this once at startup. The
-- handlers run on whatever thread invokes 'advanceReplayToFrame'
-- (the main render thread, via ReplayDriver.tickReplayFrame).
--
-- Double-call is defensive-tolerated (replaces handlers + logs WARN).
registerReplayHandlers
  :: (BS.ByteString -> IO ())
  -> ((String, LLSD.LLSD) -> IO ())
  -> IO ()
registerReplayHandlers udpH eqgH = do
  prevUdp <- swapMVar replayUdpHandler (Just udpH)
  prevEqg <- swapMVar replayEqgHandler (Just eqgH)
  case (prevUdp, prevEqg) of
    (Nothing, Nothing) -> pure ()
    _ -> hPutStrLn stderr
      "[Replay] WARN: registerReplayHandlers called more than once; prior handlers replaced"

-- | Tear down inline-dispatch handlers. Called by closeReplaySingleton
-- for shutdown symmetry. After clearing, the pump falls back to
-- TQueue writes (HC#2 runReplayTest backward-compat path).
clearReplayHandlers :: IO ()
clearReplayHandlers = do
  _ <- swapMVar replayUdpHandler Nothing
  _ <- swapMVar replayEqgHandler Nothing
  pure ()

-- ============================================================
-- CLI flag parsing
-- ============================================================

-- | Parse Phase 2a replay flags from argv. Returns True if --replay-mode
-- was set (and capture-loading attempted). Logs to stdout.
--
-- Recognised flags:
--   --replay-mode
--   --replay-capture <path>
--   --replay-deterministic-time
--   --replay-force-time-of-day <0-4>   (0=Auto/passthrough, 1=Sunrise,
--                                       2=Midday, 3=Sunset, 4=Midnight)
--   --replay-headless
--   --replay-frame-target <N>
--   --replay-duration-seconds <N>
--
-- Returns False (and is a no-op) when --replay-mode absent. When
-- --replay-mode set but --replay-capture missing OR file unreadable,
-- prints diagnostic and returns False (caller decides whether to abort).
initReplayFromArgs :: [String] -> IO Bool
initReplayFromArgs args
  | not ("--replay-mode" `elem` args) = pure False
  | otherwise = do
      let mPath = lookupArg "--replay-capture" args
      case mPath of
        Nothing -> do
          putStrLn "[Replay] FAIL: --replay-mode set but --replay-capture <path> missing"
          hFlush stdout
          pure False
        Just p -> do
          let s0 = defaultSettings p
              s1 = s0 { rsDeterministicTime = "--replay-deterministic-time" `elem` args
                      , rsHeadless          = "--replay-headless" `elem` args
                      , rsForceTimeOfDay    = readArgInt "--replay-force-time-of-day" args
                      , rsFrameTarget       = fmap fromIntegral
                                              (readArgInt "--replay-frame-target" args)
                      , rsDurationTargetSec = fmap fromIntegral
                                              (readArgPositiveInt "--replay-duration-seconds" args)
                      }
          putStrLn $ "[Replay] activating with capture=" ++ p
          putStrLn $ "[Replay]   deterministic-time=" ++ show (rsDeterministicTime s1)
                  ++ " headless=" ++ show (rsHeadless s1)
                  ++ " force-time-of-day=" ++ show (rsForceTimeOfDay s1)
                  ++ " frame-target=" ++ show (rsFrameTarget s1)
                  ++ " duration-seconds=" ++ show (rsDurationTargetSec s1)
          hFlush stdout
          eRes <- try (loadCapture s1)
          case eRes :: Either SomeException ReplayState of
            Left exc -> do
              putStrLn $ "[Replay] FAIL: capture load error: " ++ show exc
              hFlush stdout
              pure False
            Right st -> do
              modifyMVar_ replaySingleton (\_ -> pure (Just st))
              putStrLn $ "[Replay] loaded "
                      ++ show (V.length (replRecords st)) ++ " records, "
                      ++ show (V.length (replFrameIndex st)) ++ " frames, "
                      ++ show (Map.size (replHttpByUrl st)) ++ " unique URLs in HTTP cache"
              let sInfo = replSessionInfo st
                  showHex16 mbs = case mbs of
                    Nothing -> "<none>"
                    Just bs -> concatMap (\b -> let h = showHexByte b in h)
                                         (BS.unpack bs)
                  showHexByte w =
                    let hi = w `div` 16; lo = w `mod` 16
                    in [hexDigit hi, hexDigit lo]
                  hexDigit n
                    | n < 10    = toEnum (fromEnum '0' + fromIntegral n)
                    | otherwise = toEnum (fromEnum 'a' + fromIntegral (n - 10))
              putStrLn $ "[Replay] session extracted: agentId="
                      ++ maskAvatarId (showHex16 (rsiAgentId sInfo))
                      ++ " sessionId=<redacted>"
              hFlush stdout
              pure True

lookupArg :: String -> [String] -> Maybe String
lookupArg key as = go as
  where
    go (k:v:rest) | k == key  = Just v
                  | otherwise = go (v:rest)
    go _ = Nothing

readArgInt :: String -> [String] -> Maybe Int
readArgInt key as = case lookupArg key as of
  Just s -> case reads s of
              [(n, "")] -> Just n
              _         -> Nothing
  Nothing -> Nothing

readArgPositiveInt :: String -> [String] -> Maybe Int
readArgPositiveInt key as = do
  n <- readArgInt key as
  if n > 0 then Just n else Nothing

-- ============================================================
-- Capture loading (single-pass)
-- ============================================================

loadCapture :: ReplaySettings -> IO ReplayState
loadCapture s = do
  bytes <- readFileBS (rsCapturePath s)
  -- Validate header (32 bytes)
  when (BS.length bytes < 32) $ ioError (userError "capture too short for header")
  let hdrMagic = BS.take 8 bytes
  unless (hdrMagic == magic) $
    ioError (userError $ "bad magic: got " ++ show hdrMagic)
  let ver       = readWord32LE bytes 8
      startNs   = readWord64LE bytes 12
      _circFlg  = readWord32LE bytes 20
  unless (ver == formatVersion) $
    ioError (userError $ "unsupported version " ++ show ver)
  seal <- loadReplaySeal bytes
  -- Walk records starting at offset 32
  recs <- walkRecords bytes 32
  let recVec   = V.fromList (reverse recs)
      pickFrame i (RrFrameMarker fn _) = Just (fn, i)
      pickFrame _ _                    = Nothing
      frameIdx = V.imapMaybe pickFrame recVec
      httpByUrl = buildHttpByUrl recVec
      sessInfo  = synthesizeSessionInfo recVec startNs
  posRef   <- newIORef 0
  cntRef   <- newIORef zeroCounts
  curFrame <- newIORef 0
  consumed <- newIORef Map.empty
  materialConsumed <- newIORef Map.empty
  let exactResult=MR.buildExactIndex
        [(rid,method,url,body)|RrHttpReq _ _ rid method url body<-V.toList recVec]
        -- [SEAL] a sealed body is never a material reply: kept out of the exact index, so this
        -- path can never hand out ciphertext either.
        [(rid,st,ct,body)|RrHttpResp _ _ rid st ct body<-V.toList recVec, not (CS.isSealedCtype ct)]
  exact <- case exactResult of
    Right index -> pure index
    Left why -> putStrLn ("[MAT-REPLAY] exact index refused: "++why) >> pure Map.empty
  udpQ     <- newTQueueIO
  eqgQ     <- newTQueueIO
  runStart <- newIORef Nothing
  pure $ ReplayState
    { replSettings        = s
    , replRecords         = recVec
    , replFrameIndex      = frameIdx
    , replPosRef          = posRef
    , replPosCountsRef    = cntRef
    , replCurrentFrameRef = curFrame
    , replHttpByUrl       = httpByUrl
    , replHttpUrlConsumed = consumed
    , replMaterialExact = exact
    , replMaterialConsumed = materialConsumed
    , replUdpQueue        = udpQ
    , replEqgQueue        = eqgQ
    , replSessionInfo     = sessInfo
    , replRunStartNsRef   = runStart
    , replSeal            = seal
    }

-- | [SEAL] Header bytes 25-29 -> the seal state. A clear capture never touches the key store.
-- A sealed one loads this user's key ONCE ('CS.cachedSealKey' False: replay never creates a
-- key) and prints one line, with the plain other-PC sentence when the key is missing / foreign.
--
-- Any flag set (r3, lane-GUI 2026-12-19, Envy 23:5x + DEVTOOLS L1 / L3):
--   * L1: bits 2-7 are a layout this build does not know: everything counts as sealed and the key
--     reads as 'CS.SealShort' (nothing opens, counted as tag), named on the load line.
--   * L3: 'CS.markLoadedBundleSealed' (bit0 OR bit1: a bodies-only capture's dev vacuum would
--     otherwise store the opened HTTP bodies clear into the new bundle).
--   * (1) the engine's disk caches that store opened data are switched OFF in the C runtime's
--     environment, and read back through the C runtime's getenv; any mismatch REFUSES the replay
--     (the caller exits: a sealed replay never runs with those caches on).
--   * (1b) the viewer's HUD cache (OPENGIRL_HUDCACHE=0) is switched OFF in the PROCESS environment
--     (GHC setEnv, the block Viewer.HudCache reads with lookupEnv) and read back the same way; any
--     mismatch REFUSES the replay (Envy 12-19 01:3x, DEVTOOLS G5 POS on e8969965: 2 hudcache .bin
--     written during a sealed replay). OpenGirl.hs then forces HudCache.hudCacheEnabled (witness).
--   * (2) the disk guard is armed: files new under cache\\ + hudcache\\ are deleted at the end.
-- PIN class: FREE (replay open, before the frame loop; the result is forced here).
loadReplaySeal :: BS.ByteString -> IO ReplaySeal
loadReplaySeal bytes = case CS.sealHeader bytes of
  Just (bodies0, bundle0, capFp) | flags /= 0 -> do
    let unknown = flags .&. 0xFC
        bodies = bodies0 || unknown /= 0
        bundle = bundle0 || unknown /= 0
    ek <- if unknown /= 0 then pure (Left CS.SealShort) else CS.cachedSealKey False
    rs <- evaluate (replaySealOf bodies bundle capFp ek)
    putStrLn $ "[REPLAY-SEAL] capture sealed: bodies=" ++ b01 bodies ++ " bundle=" ++ b01 bundle
            ++ " key=" ++ (if unknown /= 0 then "refused" else either sealErrWord (const "ok") (rsealKey rs))
            ++ (if unknown /= 0
                  then "  <-- header flags 0x" ++ hex2 flags ++ ": bits 2-7 are a layout this build"
                       ++ " cannot open; nothing sealed is served"
                  else either (const ("  <-- " ++ otherPcSentence)) (const "") (rsealKey rs))
    CS.markLoadedBundleSealed
    backs <- RSG.applySealCacheOffEnv (RSG.sealCacheOffEnv True)
    let bad = RSG.sealReadBackBad backs     -- the refuse decision; selftest R0 / R1 drive it
    unless (null bad) $ do
      putStrLn $ "[REPLAY-SEAL] REFUSED: the engine disk caches could not be switched off for this sealed"
              ++ " replay (C runtime read-back: " ++ unwords bad ++ "); it does not run with them on"
      hFlush stdout
      ioError (userError "sealed replay refused: engine disk caches not off (see [REPLAY-SEAL] REFUSED)")
    putStrLn $ "[REPLAY-SEAL] engine disk caches off for this replay: "
            ++ unwords [k ++ "=" ++ v | (k, v, _) <- backs] ++ " (C runtime read-back ok)"
    pbacks <- RSG.applySealProcOffEnv (RSG.sealProcOffEnv True)
    let badP = RSG.sealReadBackBad pbacks   -- the refuse decision; selftest R0 / R1 drive it
    unless (null badP) $ do
      putStrLn $ "[REPLAY-SEAL] REFUSED: the viewer disk caches could not be switched off for this sealed"
              ++ " replay (process env read-back: " ++ unwords badP ++ "); it does not run with them on"
      hFlush stdout
      ioError (userError "sealed replay refused: viewer disk caches not off (see [REPLAY-SEAL] REFUSED)")
    putStrLn $ "[REPLAY-SEAL] viewer disk caches off for this replay: "
            ++ unwords [k ++ "=" ++ v | (k, v, _) <- pbacks] ++ " (process env read-back ok)"
    guardLine <- RSG.replaySealDiskBegin
    putStrLn guardLine
    hFlush stdout
    pure rs
  _ -> pure clearReplaySeal
  where
    flags = if BS.length bytes > 25 then BS.index bytes 25 else 0
    b01 b = if b then "1" else "0"
    hex2 w = [hexC (w `div` 16), hexC (w `mod` 16)]
    hexC n = "0123456789abcdef" !! fromIntegral n

sealErrWord :: CS.SealErr -> String
sealErrWord e = case e of
  CS.SealNoKey -> "nokey"
  CS.SealFp    -> "fp"
  CS.SealTag   -> "tag"
  CS.SealShort -> "short"

-- | The plain sentence Envy's condition (1) requires on the replay's own output (12-18).
otherPcSentence :: String
otherPcSentence =
  "this recording was made on another PC or Windows account: its textures and meshes are sealed"
  ++ " to that account, so it plays WITHOUT them. Expected, not a bug."

readFileBS :: FilePath -> IO BS.ByteString
readFileBS path = withBinaryFile path ReadMode $ \h -> do
  sz <- hFileSize h
  let n = fromIntegral sz
  buf <- mallocBytes n :: IO (Ptr Word8)
  actual <- hGetBuf h buf n
  fp <- newForeignPtr finalizerFree buf
  pure $! BSI.fromForeignPtr fp 0 actual

-- | Walk record stream, accumulating reversed list. Stops at end of bytes
-- or on first parse failure (logged + truncated).
walkRecords :: BS.ByteString -> Int -> IO [ReplayRecord]
walkRecords !bs !off0 = go off0 0 []
  where
    !len = BS.length bs
    finish :: Int -> [ReplayRecord] -> IO [ReplayRecord]
    finish !skipped acc = do
      when (skipped > 0) $ do
        putStrLn $ "[Replay] skipped " ++ show skipped ++ " UDP_SEND records (outbound log, inert in replay)"
        hFlush stdout
      pure acc
    go !p !skipped !acc
      | p >= len = finish skipped acc
      -- UDP_SEND (0x01) documents the viewer's OUTBOUND traffic for capture
      -- analysis; replay has nothing to resend. Same framing as UdpRecv. Skip
      -- it -- treating it as malformed truncated the first UDP_SEND-bearing
      -- capture to 3 records and replayed an empty world (2026-08-16).
      | BS.index bs p == tagUdpSend = case skipUdpFrame bs p of
          Just p' -> go p' (skipped + 1) acc
          Nothing -> do
            putStrLn $ "[Replay] WARN: malformed record at offset " ++ show p
                    ++ " (truncating " ++ show (length acc) ++ " records loaded)"
            hFlush stdout
            finish skipped acc
      | otherwise = case parseOne bs p of
          Just (rec_, p') -> go p' skipped (rec_ : acc)
          Nothing -> do
            putStrLn $ "[Replay] WARN: malformed record at offset " ++ show p
                    ++ " (truncating " ++ show (length acc) ++ " records loaded)"
            hFlush stdout
            finish skipped acc

-- | Advance past one UDP-framed record ([tag][seq:4][wallNs:8][hdrLen:2][hdr][plLen:4][payload])
-- without materializing it. Offset math mirrors parseUdp exactly.
skipUdpFrame :: BS.ByteString -> Int -> Maybe Int
skipUdpFrame bs off
  | off + 19 > BS.length bs = Nothing
  | otherwise =
      let hdrLen = readWord16LE bs (off + 13)
          plOff  = off + 15 + fromIntegral hdrLen
      in if plOff + 4 > BS.length bs
           then Nothing
           else
             let plLen  = fromIntegral (readWord32LE bs plOff)
                 payOff = plOff + 4
             in if payOff + plLen > BS.length bs
                  then Nothing
                  else Just (payOff + plLen)

-- | Parse one record at the given offset. Returns (record, next-offset).
parseOne :: BS.ByteString -> Int -> Maybe (ReplayRecord, Int)
parseOne bs off
  | off >= BS.length bs = Nothing
  | tag == tagFrameMarker = parseFrameMarker bs off
  | tag == tagUdpRecv     = parseUdp bs off
  | tag == tagHttpReq     = parseHttpReq bs off
  | tag == tagHttpResp    = parseHttpResp bs off
  | tag == tagEqgEvent    = parseEqg bs off
  | otherwise             = Nothing
  where
    tag = BS.index bs off

parseFrameMarker :: BS.ByteString -> Int -> Maybe (ReplayRecord, Int)
parseFrameMarker bs off
  | off + 14 > BS.length bs = Nothing
  | otherwise = Just
      ( RrFrameMarker (readWord32LE bs (off + 2)) (readWord64LE bs (off + 6))
      , off + 14
      )

parseUdp :: BS.ByteString -> Int -> Maybe (ReplayRecord, Int)
parseUdp bs off
  | off + 19 > BS.length bs = Nothing
  | otherwise =
      let seqN     = readWord32LE bs (off + 1)
          wallNs   = readWord64LE bs (off + 5)
          hdrLen   = readWord16LE bs (off + 13)
          plOff    = off + 15 + fromIntegral hdrLen
      in if plOff + 4 > BS.length bs
           then Nothing
           else
             let plLen  = fromIntegral (readWord32LE bs plOff)
                 payOff = plOff + 4
             in if payOff + plLen > BS.length bs
                  then Nothing
                  else Just (RrUdpRecv seqN wallNs
                                       (BS.take plLen (BS.drop payOff bs)),
                             payOff + plLen)

parseHttpReq :: BS.ByteString -> Int -> Maybe (ReplayRecord, Int)
parseHttpReq bs off
  | off + 15 > BS.length bs = Nothing
  | otherwise =
      let seqN     = readWord32LE bs (off + 1)
          wallNs   = readWord64LE bs (off + 5)
          hdrLen   = fromIntegral (readWord16LE bs (off + 13))
          hdrOff   = off + 15
          plOff    = hdrOff + hdrLen
      in if hdrOff + hdrLen > BS.length bs || hdrLen < 7
           then Nothing
           else
             let method  = BS.index bs hdrOff
                 reqId   = readWord32LE bs (hdrOff + 1)
                 urlLen  = fromIntegral (readWord16LE bs (hdrOff + 5))
                 urlOff  = hdrOff + 7
                 urlBs   = BS.take urlLen (BS.drop urlOff bs)
             in if urlLen + 7 /= hdrLen || plOff + 4 > BS.length bs
                  then Nothing
                  else
                    let plLen  = fromIntegral (readWord32LE bs plOff)
                        payOff = plOff + 4
                    in if payOff + plLen > BS.length bs
                         then Nothing
                         else Just (RrHttpReq seqN wallNs reqId method urlBs
                                              (BS.take plLen (BS.drop payOff bs)),
                                    payOff + plLen)

parseHttpResp :: BS.ByteString -> Int -> Maybe (ReplayRecord, Int)
parseHttpResp bs off
  | off + 15 > BS.length bs = Nothing
  | otherwise =
      let seqN     = readWord32LE bs (off + 1)
          wallNs   = readWord64LE bs (off + 5)
          hdrLen   = fromIntegral (readWord16LE bs (off + 13))
          hdrOff   = off + 15
          plOff    = hdrOff + hdrLen
      in if hdrOff + hdrLen > BS.length bs || hdrLen < 8
           then Nothing
           else
             let status   = readWord16LE bs hdrOff
                 reqId    = readWord32LE bs (hdrOff + 2)
                 ctypeLen = fromIntegral (readWord16LE bs (hdrOff + 6))
                 ctypeOff = hdrOff + 8
                 ctypeBs  = BS.take ctypeLen (BS.drop ctypeOff bs)
             in if plOff + 4 > BS.length bs
                  then Nothing
                  else
                    let plLen  = fromIntegral (readWord32LE bs plOff)
                        payOff = plOff + 4
                    in if payOff + plLen > BS.length bs
                         then Nothing
                         else Just (RrHttpResp seqN wallNs reqId status ctypeBs
                                               (BS.take plLen (BS.drop payOff bs)),
                                    payOff + plLen)

parseEqg :: BS.ByteString -> Int -> Maybe (ReplayRecord, Int)
parseEqg bs off
  | off + 15 > BS.length bs = Nothing
  | otherwise =
      let seqN     = readWord32LE bs (off + 1)
          wallNs   = readWord64LE bs (off + 5)
          hdrLen   = fromIntegral (readWord16LE bs (off + 13))
          hdrOff   = off + 15
          plOff    = hdrOff + hdrLen
      in if hdrOff + hdrLen > BS.length bs || hdrLen < 2
           then Nothing
           else
             let nameLen = fromIntegral (readWord16LE bs hdrOff)
                 nameOff = hdrOff + 2
                 nameBs  = BS.take nameLen (BS.drop nameOff bs)
             in if plOff + 4 > BS.length bs
                  then Nothing
                  else
                    let plLen  = fromIntegral (readWord32LE bs plOff)
                        payOff = plOff + 4
                    in if payOff + plLen > BS.length bs
                         then Nothing
                         else Just (RrEqgEvent seqN wallNs nameBs
                                               (BS.take plLen (BS.drop payOff bs)),
                                    payOff + plLen)

-- ============================================================
-- HTTP cache build (URL-keyed FIFO)
-- ============================================================

-- | Build URL -> ordered list of (reqId, status, ctype, body).
-- Pairs HTTP_REQ records (which carry the URL) with HTTP_RESP records
-- (which carry only reqId). On replay, callers query by URL; consumed
-- entries are tracked in 'replHttpUrlConsumed' so multiple requests to
-- the same URL get distinct cached responses in capture order.
buildHttpByUrl :: V.Vector ReplayRecord
               -> Map.Map String [(Word32, Word16, BS.ByteString, BS.ByteString)]
buildHttpByUrl recs =
  let reqUrls = V.foldl' collectReqs Map.empty recs
        where
          collectReqs m (RrHttpReq _ _ rid _ url _) = Map.insert rid (BS8.unpack url) m
          collectReqs m _                          = m
      pairs = V.foldl' collectResps [] recs
        where
          collectResps xs (RrHttpResp _ _ rid st ct body) =
            case Map.lookup rid reqUrls of
              Just url -> (url, (rid, st, ct, body)) : xs
              Nothing  -> xs
          collectResps xs _ = xs
  in foldr (\(u, e) m -> Map.insertWith (++) u [e] m) Map.empty (reverse pairs)

-- ============================================================
-- Session info synthesis (best-effort)
-- ============================================================

-- | HC#3.2 enrichment: parse the first AgentMovementComplete (Low #250)
-- record's payload to extract AgentID + SessionID. The captured stream
-- only carries UDP_RECV records (Phase 1 limitation; UDP_SEND deferred),
-- so the viewer's outgoing UseCircuitCode packet (which carries
-- AgentID/SessionID/CircuitCode) isn't in the capture. AgentMovementComplete
-- is the first incoming packet that echoes both AgentID and SessionID
-- (offsets 0-15 + 16-31 of its payload), so it's the best "UseCircuitCode-
-- class" stand-in.
--
-- CircuitCode isn't carried in any incoming packet (it's a viewer→sim
-- identifier the sim uses to demux connections); replay never sends, so
-- 0 is fine.
--
-- HC#1+HC#2: returned empty info. HC#3.1: still empty (sufficient for
-- "initiates without crash" gate). HC#3.2: enriched here.
synthesizeSessionInfo :: V.Vector ReplayRecord -> Word64 -> ReplayedSessionInfo
synthesizeSessionInfo recs startNs =
  let baseInfo  = emptyReplayedSessionInfo { rsiHeaderStartNs = startNs }
      udpRecords = [ payload | RrUdpRecv _ _ payload <- V.toList recs ]
      mFirstAMC = firstAgentMovementComplete udpRecords
      -- Path A: harvest cap base URLs by URL-pattern match. Asset-fetch URLs
      -- follow `<cap>/?mesh_id=<UUID>` or `<cap>/?texture_id=<UUID>` patterns
      -- per MeshCache.hs:946 / TextureCache.hs:241 / SculptCache.hs:138.
      -- Caps are stable per-session — first observed URL per cap-name wins.
      -- Replay-mode OpenGirl.hs:synthReplaySimConn consumes rsiCapsByName
      -- so AssetCollect.hs gates pass + requestMeshes/requestTextures fire.
      capsMap   = harvestCapsByName recs
      withCaps b = b { rsiCapsByName = capsMap }
  in case mFirstAMC of
       Nothing -> withCaps baseInfo
       Just (agentId, sessId) -> withCaps baseInfo
         { rsiAgentId   = Just agentId
         , rsiSessionId = Just sessId
         }

-- | Path A: walk HTTP_REQ records to harvest cap base URLs by pattern. SL
-- viewer constructs asset-fetch URLs as @<cap>/?{mesh,texture}_id=<UUID>@
-- (one path per asset class). The first such URL observed in capture order
-- gives us the cap base URL; we strip everything from @/?@ onward.
--
-- Returns Map.Map "GetMesh2"/"GetTexture" -> URL. Missing keys mean the
-- capture did not contain any HTTP_REQ matching that pattern (e.g., a
-- session with no mesh fetches would lack GetMesh2). Replay-mode caller
-- treats missing keys the same as live-mode "cap not advertised by sim"
-- (empty URL, asset-fetch gates fail silently — see AssetCollect.hs:189
-- @unless (null getTexCap || frameCount < 30)@ semantics).
--
-- This populates the existing @rsiCapsByName@ field-stub that was added
-- in HC#1 ReplayedSessionInfo design but never consumed until Path A.
--
-- Path B (Sub-problem B fix 2026-05-25): in addition to URL-pattern harvest
-- of GetMesh2/GetTexture, scan HTTP_RESP bodies for the LLSD map response
-- to the seed-cap POST. That POST returns the full Map.Map String String of
-- cap-name -> URL for every cap the sim advertises (incl. ExtEnvironment +
-- EnvironmentSettings, which CallbackWiring.fetchAndApplyEEP consults). The
-- Capabilities.requestCapabilities POST now uses httpLbsCaptured so the
-- response body lands in the .nrpcap. Seed-cap-response merge runs AFTER
-- URL-pattern harvest so the LLSD-derived URLs win on collision (more
-- complete shape — full base URL with no query suffix).
harvestCapsByName :: V.Vector ReplayRecord -> Map.Map String String
harvestCapsByName recs =
  let !urlHarvested = V.foldl' step Map.empty recs
      !seedHarvested = V.foldl' harvestSeedCapResp Map.empty recs
  in Map.union seedHarvested urlHarvested  -- seed-cap LLSD wins on collision
  where
    step !m (RrHttpReq _ _ _ _ urlBs _) =
      let m'   = tryAdd "GetMesh2"    "/?mesh_id="    m   urlBs
          m''  = tryAdd "GetTexture"   "/?texture_id=" m'  urlBs
          -- Animations fetch via the ViewerAsset cap (<base>/?animatn_id=<uuid>,
          -- AnimationCache.hs:146). The seed-cap LLSD response that normally
          -- carries ViewerAsset is ABSENT from some captures (e.g. fsi-busy.cap
          -- has 0 EventQueueGet/ViewerAsset but 425 animatn_id fetch URLs), so
          -- harvest the cap base URL from the captured animatn_id fetch URLs the
          -- same way GetMesh2/GetTexture are harvested. Without this,
          -- viewerAssetCapRef stays empty -> "no cap URL" -> asPlaying never
          -- populates -> palMs reads ~0 (skinning unexercised in replay).
          m''' = tryAdd "ViewerAsset" "/?animatn_id=" m'' urlBs
          -- Baked avatar textures do NOT use the query form. They are a PATH
          -- form on a different host entirely
          -- (@http://bake-texture.glb.agni.lindenlab.com/texture/<agent>/<slot>/<uuid>@),
          -- and the base is not a seed cap at all — live it comes from the
          -- LOGIN response field @agent_appearance_service@ (Login.hs:290),
          -- which a replay never performs. Harvesting it from the capture's own
          -- bake fetches is the only way a replay can populate it; without it
          -- 'Viewer.AssetCollect' 's @unless (null appearanceUrl ...)@ gate keeps
          -- the whole baked-texture lane dark and every avatar renders skinless.
          m4   = tryAddBake m''' urlBs
      in m4
    step !m _ = m

    -- Only unpack the URL when it could possibly be a bake path — the pre-pass
    -- walks every HTTP_REQ in a multi-GB capture and unpacking each one to
    -- String would be pure waste on the ~99% that are query-form asset fetches.
    tryAddBake mm urlBs
      | Map.member "AppearanceService" mm = mm
      | BS.null (snd (BS.breakSubstring (BS8.pack "/texture/") urlBs)) = mm
      | otherwise = case bakeBaseOfUrl (BS8.unpack urlBs) of
          Just base -> Map.insert "AppearanceService" base mm
          Nothing   -> mm
    tryAdd capName markerStr mm urlBs
      | Map.member capName mm = mm
      | otherwise =
          let marker = BS8.pack markerStr
              (base, suffix) = BS.breakSubstring marker urlBs
          in if BS.null suffix
               then mm
               else Map.insert capName (BS8.unpack base) mm

-- | The appearance-service base of a baked-avatar-texture URL, or 'Nothing' when
-- the URL is not one.
--
-- Bake URLs are @\<base\>\/texture\/\<agentUuid\>\/\<slot\>\/\<textureUuid\>@.
-- The 3-segment shape is CHECKED, not assumed, for the same reason
-- 'Viewer.ReplayAssets.classifyAssetUrl' checks it: any other URL that happens to
-- contain @\/texture\/@ would otherwise install a bogus appearance base, and every
-- bake request for the rest of the replay would be built on it.
--
-- Scans for the first @\/texture\/@ whose tail has the valid 3-segment shape. On
-- a real bake URL that is the first occurrence, which is also where
-- 'Viewer.ReplayAssets.classifyAssetUrl' splits — so the base harvested here and
-- the uuid the bundle is keyed by come from the same segmentation of the same
-- string. (This one keeps scanning past a malformed occurrence where
-- 'classifyAssetUrl' gives up; being more permissive about where the base STARTS
-- cannot mis-key a bundle entry, which is keyed by the asset uuid alone.)
--
-- The MEASURED shape on Agni (2026-08-02, bluemoon_fogbound capture, 129 distinct
-- bake URLs across 30 agents):
--
-- > http://bake-texture.glb.agni.lindenlab.com/texture/ae6a20d6-.../head/f9cdaa3b-...
--
-- Returns the base with NO trailing slash ("http://bake-texture.glb.agni.lindenlab.com"),
-- which is the shape 'Viewer.AssetCollect.requestAssetDownloads' expects (it
-- appends the slash itself).
bakeBaseOfUrl :: String -> Maybe String
bakeBaseOfUrl url = go "" url
  where
    marker = "/texture/"
    go _   [] = Nothing
    go acc s@(c : rest)
      | marker `isPrefixOf` s
      , segs <- splitSlash (takeWhile (/= '?') (drop (length marker) s))
      , [agent, slot, assetId] <- segs
      , looksLikeUuidStr agent
      , not (null slot)
      , looksLikeUuidStr assetId
      = Just (reverse acc)
      | otherwise = go (c : acc) rest

    splitSlash s = case break (== '/') s of
      (a, [])       -> [a]
      (a, _ : rest) -> a : splitSlash rest

-- | Canonical 8-4-4-4-12 hex UUID text form. Local to this module so the replay
-- pre-pass does not have to depend on "Viewer.ReplayAssets" — that module already
-- imports THIS one, and taking the dependency back would close a cycle.
looksLikeUuidStr :: String -> Bool
looksLikeUuidStr s =
  length s == 36 && all okAt (zip [0 :: Int ..] s)
  where
    okAt (i, ch)
      | i == 8 || i == 13 || i == 18 || i == 23 = ch == '-'
      | otherwise                               = isHexDigit ch

-- | Appearance-service base used in replay when the capture recorded no bake
-- fetch of its own.
--
-- That case is COMMON, not exotic: a capture session whose disk cache was already
-- warm for every avatar present never issues a single bake HTTP request, so there
-- is nothing to harvest — and until the bake lane has SOME non-empty base it stays
-- switched off entirely and the replay renders skinless avatars forever.
--
-- Being wrong here is cheap and loud, which is why a constant is acceptable:
-- replay never reaches the network, so this string is only (a) the truthiness the
-- 'Viewer.AssetCollect' gate tests and (b) a canned-response lookup key. The bytes
-- themselves come out of the bundle keyed by UUID ALONE
-- ('Viewer.ReplayAssets.lookupBundleAsset'), so a mismatched host costs one failed
-- map lookup and nothing else. If the bundle also lacks the asset the result is an
-- honest @[REPLAY-MISS]@ line, not a silent hole.
--
-- Every capture in this project is Agni; this is Agni's bake host, verified
-- capless-servable 2026-08-02 (200 + 628601 bytes for a head bake).
replayBakeBaseFallback :: String
replayBakeBaseFallback = "http://bake-texture.glb.agni.lindenlab.com"

-- | Path B: scan a single HTTP_RESP record body for an LLSD map shaped like
-- the seed-cap response (Map.Map String String containing canonical cap
-- keys such as "EventQueueGet"). If matched, merge the entire cap map.
-- Non-2xx responses + non-LLSD bodies + non-map LLSD + LLSDMaps lacking
-- "EventQueueGet" are skipped.
--
-- The "EventQueueGet" sentinel was chosen because (a) it is the first cap
-- requested in app/OpenGirl.hs:564 capNames list, (b) it is always present
-- in any working SL seed-cap response, and (c) no other LLSD payload in
-- the capture (texture, mesh, USM, environment-settings, etc.) contains
-- that exact string as a top-level map key.
{-# INLINE harvestSeedCapResp #-}
harvestSeedCapResp
  :: Map.Map String String
  -> ReplayRecord
  -> Map.Map String String
harvestSeedCapResp !acc (RrHttpResp _ _ _ status _ctype body)
  | status < 200 || status >= 300 = acc
  | BS.length body < 64           = acc  -- too small to be a caps map
  | not (BS8.pack "EventQueueGet" `BS.isInfixOf` body) = acc
  | otherwise = case LLSDS.deserialize body of
      Left _ -> acc
      Right (LLSD.LLSDMap m) ->
        let extractStr (LLSD.LLSDString s) = Just s
            extractStr _                   = Nothing
            capMap = Map.mapMaybe extractStr m
        in if Map.member "EventQueueGet" capMap
             then Map.union acc capMap  -- prefer earliest seed-cap on collision
             else acc
      Right _ -> acc
harvestSeedCapResp !acc _ = acc

-- | Walk the UDP record bodies looking for the first AgentMovementComplete
-- (Low #250 = 0xFF 0xFF 0x00 0xFA after header decode). Returns the
-- 16-byte AgentID + 16-byte SessionID from its payload.
firstAgentMovementComplete :: [BS.ByteString] -> Maybe (BS.ByteString, BS.ByteString)
firstAgentMovementComplete = go
  where
    go [] = Nothing
    go (raw:rest) = case parseAgentMovementComplete raw of
      Just ids -> Just ids
      Nothing  -> go rest

-- | Decode a raw SL UDP packet exactly like 'handlePacket' does: strip
-- appended acks (if ACK_APPENDED flag set), zero-code decode (if bit 7
-- set), drop the 6-byte packet header. Then check if the message ID is
-- Low #250 (AgentMovementComplete) and extract AgentID + SessionID.
parseAgentMovementComplete :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
parseAgentMovementComplete raw
  | BS.length raw < LL_PACKET_ID_SIZE = Nothing
  | otherwise =
      let flags    = BS.index raw 0
          stripped = stripAcks flags raw
          decoded  = if testBit flags 7 then zeroCodeDecode stripped else stripped
          body     = BS.drop LL_PACKET_ID_SIZE decoded
      in if BS.length body >= 4
           && BS.index body 0 == 0xFF
           && BS.index body 1 == 0xFF
           && BS.index body 2 == 0x00
           && BS.index body 3 == 0xFA  -- Low #250
         then
           let payload = BS.drop 4 body
           in if BS.length payload >= 32
                then Just (BS.take 16 payload, BS.take 16 (BS.drop 16 payload))
                else Nothing
         else Nothing

-- | Local copy of UdpCircuit.stripAppendedAcks (not exported there).
-- Strips trailing ack list from a packet whose ACK_APPENDED flag is set.
stripAcks :: Word8 -> BS.ByteString -> BS.ByteString
stripAcks flags pkt
  | (flags .&. LL_ACK_FLAG) == 0 = pkt
  | BS.length pkt < LL_PACKET_ID_SIZE + 1 = pkt
  | otherwise =
      let len = BS.length pkt
          ackCount = fromIntegral (BS.index pkt (len - 1)) :: Int
          ackBytes = ackCount * 4
          ackStart = len - 1 - ackBytes
      in if ackStart < LL_PACKET_ID_SIZE
           then pkt
           else BS.take ackStart pkt

-- ============================================================
-- Public API: lifecycle / queries
-- ============================================================

closeReplaySingleton :: IO ()
closeReplaySingleton = do
  -- HC#3.3 symmetry: tear down inline-dispatch handlers before
  -- clearing the singleton so re-entry (e.g., test driver) starts
  -- with a clean handler slate.
  clearReplayHandlers
  modifyMVar_ replaySingleton $ \_ -> pure Nothing

isReplayActive :: IO Bool
isReplayActive = do
  m <- readMVar replaySingleton
  pure $! case m of { Nothing -> False; Just _ -> True }

withReplayState :: a -> (ReplayState -> IO a) -> IO a
withReplayState dflt action = do
  m <- readMVar replaySingleton
  case m of
    Nothing -> pure dflt
    Just s  -> action s

getReplayDeterministicTime :: IO Bool
getReplayDeterministicTime = withReplayState False (pure . rsDeterministicTime . replSettings)

getReplayForceTimeOfDay :: IO (Maybe Int)
getReplayForceTimeOfDay = withReplayState Nothing (pure . rsForceTimeOfDay . replSettings)

getReplayHeadless :: IO Bool
getReplayHeadless = withReplayState False (pure . rsHeadless . replSettings)

-- | Patch 93 [AgentName V0.6+ T-pose oracle]: env-driven flag
-- OPENGIRL_REPLAY_TPOSE=1 forces all avatars to bind-pose (T-pose) by
-- gating animation processing in CallbackWiring and resolveJointPoses.
-- Symmetric with FS-side OraclePrivateForceTPose (Patch 92).
-- Cached in IORef at first lookup; subsequent reads are O(1).
{-# NOINLINE replayTPoseModeRef #-}
replayTPoseModeRef :: IORef (Maybe Bool)
replayTPoseModeRef = unsafePerformIO (newIORef Nothing)

getReplayTPoseMode :: IO Bool
getReplayTPoseMode = do
  cached <- readIORef replayTPoseModeRef
  case cached of
    Just b  -> pure b
    Nothing -> do
      envVar <- lookupEnv "OPENGIRL_REPLAY_TPOSE"
      let !b = case envVar of { Just "1" -> True; _ -> False }
      writeIORef replayTPoseModeRef (Just b)
      pure b

getReplayCapturePath :: IO (Maybe FilePath)
getReplayCapturePath = withReplayState Nothing (pure . Just . rsCapturePath . replSettings)

getReplayFrameTarget :: IO (Maybe Word32)
getReplayFrameTarget = withReplayState Nothing (pure . rsFrameTarget . replSettings)

getReplayDurationTargetSec :: IO (Maybe Word64)
getReplayDurationTargetSec =
  withReplayState Nothing (pure . rsDurationTargetSec . replSettings)

-- | Monotonic elapsed time since the first completed replay frame checked the
-- endpoint. Capture loading and viewer/engine startup are deliberately outside
-- the timed arm; every later rendered frame and replay event is inside it.
getReplayRunElapsedNs :: IO (Maybe Word64)
getReplayRunElapsedNs = withReplayState Nothing $ \s -> do
  now <- getMonotonicTimeNSec
  mStart <- readIORef (replRunStartNsRef s)
  case mStart of
    Nothing -> do
      writeIORef (replRunStartNsRef s) (Just now)
      pure (Just 0)
    Just start -> pure $ Just (if now >= start then now - start else 0)

-- | Pure duration endpoint used by the replay driver and properties. Division
-- avoids overflow for an operator-supplied target near the Word64 limit.
replayDurationReached :: Maybe Word64 -> Word64 -> Bool
replayDurationReached Nothing _ = False
replayDurationReached (Just seconds) elapsedNs =
  seconds > 0 && elapsedNs `div` 1000000000 >= seconds

getReplayedSessionInfo :: IO (Maybe ReplayedSessionInfo)
getReplayedSessionInfo = withReplayState Nothing (pure . Just . replSessionInfo)

replayTotalFrames :: IO Int
replayTotalFrames = withReplayState 0 (pure . V.length . replFrameIndex)

replayCurrentFrameIdx :: IO Word32
replayCurrentFrameIdx = withReplayState 0 (\s -> readIORef (replCurrentFrameRef s))

-- | The frame number of the last FRAME_MARKER in the capture, or
-- Nothing if the capture has no frame markers. Used by ReplayDriver to
-- detect end-of-stream so the viewer can exit cleanly.
replayLastFrameNum :: IO (Maybe Word32)
replayLastFrameNum = withReplayState Nothing $ \s ->
  pure $ case V.length (replFrameIndex s) of
    0 -> Nothing
    n -> Just (fst (V.unsafeIndex (replFrameIndex s) (n - 1)))

-- | replay-pacing-v1 (2026-07-01, yeuph verify round: replay ran at less than
-- half live speed): the wallNs of a frame-index entry's FRAME_MARKER record.
-- Total function over valid indices — the frame index is built exclusively
-- from RrFrameMarker records (pickFrame in the pre-pass), so the fallback 0
-- is unreachable under the construction invariant.
markerWallNsAt :: ReplayState -> Int -> Word64
markerWallNsAt s i =
  case replRecords s V.! snd (replFrameIndex s V.! i) of
    RrFrameMarker _ w -> w
    _                 -> 0

-- | replay-pacing-v1: capture wall-clock offset (ns since the FIRST frame
-- marker) of the last marker with frameNum <= fn. 0 when replay is inactive,
-- the index is empty, or fn precedes the first marker. Used by ReplayDriver
-- to re-anchor its schedule after a scrub.
replayCaptureOffsetNsOfFrame :: Word32 -> IO Word64
replayCaptureOffsetNsOfFrame fn = withReplayState 0 $ \s -> do
  let fidx = replFrameIndex s
      n    = V.length fidx
  if n == 0 || fst (V.unsafeIndex fidx 0) > fn
    then pure 0
    else do
      let w0 = markerWallNsAt s 0
          -- largest i with frameNum(i) <= fn (frame index is capture-ordered
          -- and frame numbers are monotonic).
          go lo hi | lo >= hi  = lo
                   | otherwise =
                       let mid = (lo + hi + 1) `div` 2
                       in if fst (V.unsafeIndex fidx mid) <= fn
                            then go mid hi else go lo (mid - 1)
          i = go 0 (n - 1)
          w = markerWallNsAt s i
      pure (if w >= w0 then w - w0 else 0)

-- | replay-pacing-v1: the largest captured frameNum whose marker's capture
-- wall-clock offset (ns since the first marker) is <= the given deadline.
-- Nothing when replay is inactive or the index is empty; the first frame
-- when the deadline precedes the first marker. Marker wallNs is monotonic
-- by construction (the capture appends in wall order), so binary search.
replayFrameTargetForOffsetNs :: Word64 -> IO (Maybe Word32)
replayFrameTargetForOffsetNs offsetNs = withReplayState Nothing $ \s -> do
  let fidx = replFrameIndex s
      n    = V.length fidx
  if n == 0
    then pure Nothing
    else do
      let w0 = markerWallNsAt s 0
          deadline = w0 + offsetNs
          go lo hi | lo >= hi  = lo
                   | otherwise =
                       let mid = (lo + hi + 1) `div` 2
                       in if markerWallNsAt s mid <= deadline
                            then go mid hi else go lo (mid - 1)
      pure (Just (fst (V.unsafeIndex fidx (go 0 (n - 1)))))

-- | True iff replay is inactive OR both UDP and EQG consumer queues
-- are empty. Caller pairs this with 'replayLastFrameNum' to detect
-- "stream consumed + all events drained" for replay-done detection.
replayQueuesEmpty :: IO Bool
replayQueuesEmpty = withReplayState True $ \s -> atomically $ do
  uEmpty <- isEmptyTQueue (replUdpQueue s)
  eEmpty <- isEmptyTQueue (replEqgQueue s)
  pure (uEmpty && eEmpty)

-- | Replay-engine deterministic state at this point: the current
-- record-stream position + cumulative UDP / EQG / HTTP record counts
-- in the consumed prefix. Used by 'ReplayDriver.emitTelemetryFrame'
-- as the byte-identical-across-N-runs trajectory signal.
--
-- Returns (pos, udpCount, eqgCount, httpRespCount). The trajectory
-- is fully deterministic-by-construction because everything here is
-- a property of the replay state, not consumer-thread timing.
-- MEASUREMENT FIX (laneBox 2026-10-30, Envy ruling on page A175C829): an O(1) read of the running totals that
-- 'advanceReplayToFrame' keeps. The old body re-counted the whole consumed prefix with three @V.filter@ passes every
-- frame (40,115 records after EOF on TestVenue rmat2, ~1.2 ms/frame on BoxName; replay legs only, live play never gets here).
-- One IORef read = a consistent (pos, counts) snapshot even when the stream-mode pump thread advances.
-- OPENGIRL_REPLAY_COUNTS_ORACLE=1: every call also runs the OLD definition and compares the whole tuple.
replayPosAndCounts :: IO (Int, Int, Int, Int)
replayPosAndCounts = withReplayState (0, 0, 0, 0) $ \s -> do
  c@(PosCounts pos u e r) <- readIORef (replPosCountsRef s)
  when replayCountsOracleOn $ replayCountsOracle s c
  pure (pos, u, e, r)

-- | What a record contributes to the [TRAJECTORY] counts (UDP_RECV / EQG_EVENT / HTTP_RESP; the rest count nothing).
recKind :: ReplayRecord -> RecKind
recKind rr = case rr of
  RrUdpRecv {}  -> KUdp
  RrEqgEvent {} -> KEqg
  RrHttpResp {} -> KResp
  _             -> KOther
{-# INLINE recKind #-}

-- | OPENGIRL_REPLAY_COUNTS_ORACLE=1 (diagnostic, default OFF): compare the running totals with the old per-frame
-- definition (three filters over @V.take pos@ of the raw cursor) on every call. Exact under the bench recipe
-- (REPLAY_SYNC, render-thread advance). In stream mode a call can race the pump thread (raw cursor read after the
-- snapshot), so a mismatch there is not evidence by itself; run the oracle on sync legs.
{-# NOINLINE replayCountsOracleOn #-}
replayCountsOracleOn :: Bool
replayCountsOracleOn = unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_REPLAY_COUNTS_ORACLE")

-- | OPENGIRL_REPLAY_COUNTS_NEGCTL=1 (negative control, default OFF): drop ONE udp increment, once, on the first
-- advance to a target frame >= 300 that walks a UDP record. The oracle must report mismCum > 0 from that frame on.
{-# NOINLINE replayCountsNegctlOn #-}
replayCountsNegctlOn :: Bool
replayCountsNegctlOn = unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_REPLAY_COUNTS_NEGCTL")

-- | (calls, mismCum) for the oracle; whether the negative control has fired.
{-# NOINLINE replayCountsOracleRef #-}
replayCountsOracleRef :: IORef (Int, Int)
replayCountsOracleRef = unsafePerformIO (newIORef (0, 0))

{-# NOINLINE replayCountsNegctlFiredRef #-}
replayCountsNegctlFiredRef :: IORef Bool
replayCountsNegctlFiredRef = unsafePerformIO (newIORef False)

replayCountsOracle :: ReplayState -> PosCounts -> IO ()
replayCountsOracle s running = do
  posRaw <- readIORef (replPosRef s)
  let PosCounts _ ru re rr = prefixCounts recKind (replRecords s) posRaw
      reference = PosCounts posRaw ru re rr          -- the old tuple exactly: raw cursor + the three filter counts
      bad = reference /= running
  (calls, mism) <- readIORef replayCountsOracleRef
  let !calls' = calls + 1
      !mism'  = if bad then mism + 1 else mism
  writeIORef replayCountsOracleRef (calls', mism')
  when (bad && mism' <= 10) $ do
    putStrLn $ "[REPLAY-COUNTS-MISM] call=" ++ show calls' ++ " running=" ++ show running
            ++ " reference=" ++ show reference
    hFlush stdout
  when (calls' `mod` 600 == 0) $ do
    putStrLn $ "[REPLAY-COUNTS-ORACLE] calls=" ++ show calls' ++ " cmp=" ++ show calls' ++ " mismCum=" ++ show mism'
            ++ " pos=" ++ show posRaw ++ " negctl=" ++ (if replayCountsNegctlOn then "1" else "0")
    hFlush stdout

-- | The negative control's single dropped increment (see 'replayCountsNegctlOn').
replayCountsNegctl :: Word32 -> PosCounts -> PosCounts -> IO PosCounts
replayCountsNegctl targetFrame (PosCounts _ u0 _ _) c1@(PosCounts p u e r) = do
  fired <- readIORef replayCountsNegctlFiredRef
  if fired || targetFrame < 300 || u <= u0
    then pure c1
    else do
      writeIORef replayCountsNegctlFiredRef True
      putStrLn $ "[REPLAY-COUNTS-NEGCTL] dropped one udp increment at target frame " ++ show targetFrame
              ++ " pos=" ++ show p ++ " (the oracle must report mismatches from here)"
      hFlush stdout
      pure (PosCounts p (u - 1) e r)

-- ============================================================
-- Per-frame driver — render-loop calls this once per frame
-- ============================================================

-- | Walk the record stream from the current position up to (and
-- including) the FRAME_MARKER for the given target frame number,
-- pushing UDP/EQG records into their consumer queues. HTTP_REQ /
-- HTTP_RESP records are no-ops here (already cached at load).
--
-- If the capture has no FRAME_MARKER for 'targetFrame' (e.g., we're
-- past the end), this advances to the END of the stream and is then
-- a no-op on subsequent calls.
advanceReplayToFrame :: Word32 -> IO ()
advanceReplayToFrame targetFrame = do
  m <- readMVar replaySingleton
  case m of
    Nothing -> pure ()
    Just s  -> do
      pos <- readIORef (replPosRef s)
      let recs = replRecords s
          n    = V.length recs
          udpQ = replUdpQueue s
          eqgQ = replEqgQueue s
      -- HC#3.3 synchronous-replay-processing: snapshot handlers once
      -- per advance call. If registered, the pump dispatches inline
      -- on the calling thread (main render thread) and queues stay
      -- empty by construction. If unset, the pump writes to consumer
      -- queues (HC#2 runReplayTest backward-compat path).
      mUdpH <- readMVar replayUdpHandler
      mEqgH <- readMVar replayEqgHandler
      pos' <- pumpUntilFrame recs udpQ eqgQ mUdpH mEqgH pos n targetFrame
      writeIORef (replPosRef s) pos'
      -- MEASUREMENT FIX: advance the [TRAJECTORY] running totals over exactly the slice just walked
      -- ([pos, pos'): 0 records after EOF), so replayPosAndCounts is one read instead of three full filters.
      c0 <- readIORef (replPosCountsRef s)
      let !c1 = advanceCounts recKind recs c0 pos'
      c2 <- if replayCountsNegctlOn then replayCountsNegctl targetFrame c0 c1 else pure c1
      writeIORef (replPosCountsRef s) c2
      writeIORef (replCurrentFrameRef s) targetFrame

-- | replay-scrubbing-v1: reset replay record-stream cursor to 0 and re-advance
-- forward to @targetFrame@. Used for backward seeks where the cursor is past
-- the target. Side effects on engine state (scene mutation, atlas allocations)
-- are NOT rewound here — re-delivery of the same records in the same order
-- produces the same outcome only for idempotent ops (positional ObjectUpdate,
-- texture-handle binds, material params). Engine-side cumulative state
-- (mesh-cache, palette manager, texture atlas residency) may drift vs a clean
-- "start replay from scratch" run; for the bug-class inspection workflow this
-- is acceptable (we want the same VISIBLE scene at the target frame, not a
-- byte-identical replay-engine snapshot).
--
-- Drains consumer queues before re-pumping so leftover events from the
-- pre-reset position don't survive into the new advance.
--
-- **TELEMETRY-DETERMINISM WARNING (A/ B4):** the @[TRAJECTORY]@ JSONL stream
-- emitted by 'Viewer.ReplayDriver.emitTelemetryFrame' contains engine-state
-- fields ('cacheSz', 'atlasV', 'primCount', 'visible', 'culled', etc.) that
-- depend on cumulative engine state. Post-rewind, these fields WILL drift
-- vs the pre-rewind trajectory at the same replay frame. The capture-cursor
-- fields ('replPos', 'replCur', 'udpCum', 'eqgCum', 'respCum') stay
-- byte-identical-by-construction because they're properties of the
-- replay-engine state, not the rendering engine.
--
-- Any HC-arc determinism gate that consumes @[TRAJECTORY]@ must filter out
-- frames after the first 'resetReplayToFrame' call — otherwise the gate
-- will flag false determinism failures attributable to the rewind itself,
-- not to the code change under bisect. See
-- @\<repo\>/memory/feedback_common_baseline_bisect_blind_spot.md@: don't run
-- a determinism check inside a known-non-deterministic baseline.
resetReplayToFrame :: Word32 -> IO ()
resetReplayToFrame targetFrame = do
  m <- readMVar replaySingleton
  case m of
    Nothing -> pure ()
    Just s  -> do
      -- Drain UDP/EQG consumer queues
      atomically $ do
        let drainUdp = do
              x <- tryReadTQueue (replUdpQueue s)
              case x of Just _ -> drainUdp; Nothing -> pure ()
            drainEqg = do
              x <- tryReadTQueue (replEqgQueue s)
              case x of Just _ -> drainEqg; Nothing -> pure ()
        drainUdp
        drainEqg
      -- Rewind cursor + HTTP-per-URL consumed map
      writeIORef (replPosRef s) 0
      writeIORef (replPosCountsRef s) zeroCounts
      writeIORef (replCurrentFrameRef s) 0
      writeIORef (replHttpUrlConsumed s) Map.empty
      writeIORef (replMaterialConsumed s) Map.empty
      -- Replay forward to the target frame, re-dispatching every record
      advanceReplayToFrame targetFrame

pumpUntilFrame
  :: V.Vector ReplayRecord
  -> TQueue BS.ByteString
  -> TQueue (String, LLSD.LLSD)
  -> Maybe (BS.ByteString -> IO ())
  -> Maybe ((String, LLSD.LLSD) -> IO ())
  -> Int
  -> Int
  -> Word32
  -> IO Int
pumpUntilFrame !recs !udpQ !eqgQ !mUdpH !mEqgH !pos0 !n !targetFrame = go pos0
  where
    go !i
      | i >= n = pure i
      | otherwise = case V.unsafeIndex recs i of
          RrFrameMarker fn _
            | fn > targetFrame -> pure i
            | otherwise        -> go (i + 1)
          RrUdpRecv _ _ payload -> do
            case mUdpH of
              Just h  -> h payload
              Nothing -> atomically (writeTQueue udpQ payload)
            go (i + 1)
          RrEqgEvent _ _ nameBs llsdBs -> do
            case decodeReplayEqgBody llsdBs of
              Right val -> case mEqgH of
                Just h  -> h (BS8.unpack nameBs, val)
                Nothing -> atomically (writeTQueue eqgQ (BS8.unpack nameBs, val))
              Left err  ->
                -- Route to stderr so JSONL trajectory on stdout stays
                -- machine-parseable; warnings remain deterministic across
                -- runs but live in their own stream.
                hPutStrLn stderr $ "[Replay] WARN: EQG body parse failed (" ++ err
                                ++ "; msgName=" ++ BS8.unpack nameBs
                                ++ "); skipping"
            -- F1 TP barrier (lane A 2026-09-29): a live viewer tears the old region down BEFORE the new sim's first
            -- packet can arrive, but a capture stamps TeleportFinish and the new region's first UDP with the same
            -- frame. With inline handlers, stop this tick right after TeleportFinish so the frame-start teleport
            -- handler runs the local teardown first; the rest of the records follow on the next tick. Without it
            -- the teardown wiped the new region's RegionHandshake-era objects (fF0: 294 [LIDCOLLIDE] hits).
            -- Off with the teardown itself (OPENGIRL_REPLAY_TP_TEARDOWN=0, the NEGCTL arm).
            case mEqgH of
              Just _ | replayTpBarrierOn && nameBs == BS8.pack "TeleportFinish" -> do
                putStrLn "[REPLAY-TP] barrier: TeleportFinish delivered; the rest of this tick waits for the teardown"
                hFlush stdout
                pure (i + 1)
              _ -> go (i + 1)
          _ -> go (i + 1)

-- | F1: the replay teleport barrier is on whenever the replay TP teardown is (default ON).
{-# NOINLINE replayTpBarrierOn #-}
replayTpBarrierOn :: Bool
replayTpBarrierOn = unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_REPLAY_TP_TEARDOWN")

-- | Decode a captured EQG body back to LLSD.
--
-- EQG bodies are written by 'Viewer.NetworkCapture.captureEqgEvent' via
-- 'LLSDS.serializeBinary', which PREPENDS the @"<?llsd/binary?>\n"@ stream
-- header (LLSDSerialize.binaryHeader). The raw 'LLSDS.deserializeBinary' reader
-- this module used originally consumed the leading @'<'@ (0x3C) as a binary
-- type tag and failed with @"Unknown binary LLSD tag: 60"@, silently dropping
-- EVERY EQG event on real captures. Latent since the replay arc landed
-- 2026-05-10 — masked because the byte-identical gates used synthetic
-- *header-less* captures and the scene is UDP-driven, so the trajectory never
-- depended on EQG decode success.
--
-- Fix: strip the header when present, then binary-decode. Synthetic captures
-- (tools/nrpcap_synth_*.py) write header-less binary, so the otherwise-branch
-- keeps them decoding unchanged. (The header strip mirrors 'LLSDS.deserialize'
-- but stays binary-only — EQG bodies are always binary, never notation/XML —
-- avoiding the R2-13 headerless→notation routing that would mis-decode the
-- synthetic header-less binary bodies.)
decodeReplayEqgBody :: BS.ByteString -> Either String LLSD.LLSD
decodeReplayEqgBody bs
  | binaryLlsdHeaderPrefix `BS.isPrefixOf` bs =
      LLSDS.deserializeBinary (BS.drop 1 (BS8.dropWhile (/= '\n') bs))
  | otherwise = LLSDS.deserializeBinary bs

binaryLlsdHeaderPrefix :: BS.ByteString
binaryLlsdHeaderPrefix = BS8.pack "<?llsd/binary?>"

-- ============================================================
-- Consumer queues (UDP / EQG)
-- ============================================================

-- | Non-blocking dequeue of next replayed UDP packet. Returns Nothing
-- when queue is empty (replay-mode caller should treat as "no traffic
-- this poll cycle" and continue).
{-# INLINE takeNextReplayUdp #-}
takeNextReplayUdp :: IO (Maybe BS.ByteString)
takeNextReplayUdp = do
  m <- readMVar replaySingleton
  case m of
    Nothing -> pure Nothing
    Just s  -> atomically $ tryReadTQueue (replUdpQueue s)

-- | Non-blocking dequeue of next replayed EQG event.
{-# INLINE takeNextReplayEqg #-}
takeNextReplayEqg :: IO (Maybe (String, LLSD.LLSD))
takeNextReplayEqg = do
  m <- readMVar replaySingleton
  case m of
    Nothing -> pure Nothing
    Just s  -> atomically $ tryReadTQueue (replEqgQueue s)

-- ============================================================
-- HTTP response cache lookup
-- ============================================================

-- | Look up a canned HTTP response by URL. Returns Nothing if the URL
-- was never observed in the capture OR all queued responses for it have
-- been consumed. Otherwise returns the next FIFO response.
--
-- Replay-mode httpResponseToOffHeapBS / httpLbsCaptured intercepts call
-- this BEFORE attempting any real HTTP call.
lookupReplayHttpResponse :: String
                         -> IO (Maybe (Word16, BS.ByteString, BS.ByteString))
lookupReplayHttpResponse url = do
  m <- readMVar replaySingleton
  case m of
    Nothing -> pure Nothing
    Just s  -> case Map.lookup url (replHttpByUrl s) of
      Nothing -> pure Nothing
      Just entries -> do
        let nEntries = length entries
        -- B2 M2: atomically read-and-bump the per-URL consumed index so two
        -- concurrent in-process fetch workers never claim the same cached
        -- response; and use a total lookup (drop/uncons) instead of (!!).
        idx <- atomicModifyIORef' (replHttpUrlConsumed s) $ \consumed ->
                 let i = fromMaybe 0 (Map.lookup url consumed)
                 in if i >= nEntries
                      then (consumed, i)                          -- past end: don't bump
                      else (Map.insert url (i + 1) consumed, i)
        -- [SEAL] the ONE place a canned body leaves the capture, and the only one holding the
        -- reqId the AAD needs: a sealed body comes out opened (marker stripped) or not at all.
        case drop idx entries of
          ((rid, status, ctype, body) : _) -> case openCannedBody (replSeal s) rid status ctype body of
            Nothing -> pure (Just (status, ctype, body))
            Just (Right (!ct', !pt)) -> do
              pt' <- sealedBodyOffHeap SiteHttpBody pt
              noteSealOutcome (Right ())
              pure (Just (status, ct', pt'))
            Just (Left e) -> noteSealOutcome (Left e) >> pure Nothing
          [] -> pure Nothing

-- | [SEAL] One canned response through the seal (pure; the selftest's seam).
--   * 'Nothing': no @x-bg-sealed=1@ marker, a clear body: serve it exactly as stored.
--   * @Just (Right (ctype, plaintext))@: opened with the record's reqId + status, marker stripped.
--   * @Just (Left e)@: ABSENT. Ciphertext is never returned. A marker in a capture whose header
--     does not say "bodies sealed" is malformed ('CS.SealShort').
-- PIN class: FREE (strict bytes in and out; forcing the 'Either' runs the AEAD).
{-# INLINE openCannedBody #-}
openCannedBody :: ReplaySeal -> Word32 -> Word16 -> BS.ByteString -> BS.ByteString
               -> Maybe (Either CS.SealErr (BS.ByteString, BS.ByteString))
openCannedBody rs rid status ctype body
  | not (CS.isSealedCtype ctype) = Nothing
  | not (rsealBodies rs)         = Just (Left CS.SealShort)
  | otherwise = Just $ case rsealKey rs of
      Left e  -> Left e
      Right k -> fmap (\pt -> (CS.stripSealedCtype ctype, pt)) (CS.openHttpBody k rid status body)

-- | [SEAL] An opened body comes out of crypton pinned on the GHC heap, while every clear canned
-- body is a slice of the off-heap capture buffer and every bundle read is off-heap too. Copy the
-- plaintext into C malloc, charged to the gauge, so a sealed replay keeps the same heap profile
-- as a clear one. PIN class: FREE (serve threads; one malloc + memcpy).
sealedBodyOffHeap :: OffHeapSite -> BS.ByteString -> IO BS.ByteString
sealedBodyOffHeap site b
  | BS.null b = pure BS.empty
  | otherwise = do
      let n = BS.length b
      buf <- mallocBytes n :: IO (Ptr Word8)
      BSU.unsafeUseAsCString b $ \src -> copyBytes buf (castPtr src) n
      fp <- trackOffHeapSite site n n buf
      pure $! BSI.fromForeignPtr fp 0 n

-- | [SEAL] Counters, per SERVE ATTEMPT (a uuid asked twice counts twice), so the proof bars are
-- identities: POS opened == sealed, NEG absent == sealed. absent = nokey + fp + tag; a malformed
-- body ('CS.SealShort') counts as tag.
data SealCounts = SealCounts !Int !Int !Int !Int !Int   -- sealed opened nokey fp tag

{-# NOINLINE sealCountsRef #-}
sealCountsRef :: IORef SealCounts
sealCountsRef = unsafePerformIO (newIORef (SealCounts 0 0 0 0 0))

-- | Count one sealed body: 'Right' = opened, 'Left' = absent for that reason.
noteSealOutcome :: Either CS.SealErr () -> IO ()
noteSealOutcome r = atomicModifyIORef' sealCountsRef $ \(SealCounts s o n f t) ->
  let c' = case r of
        Right ()          -> SealCounts (s + 1) (o + 1) n f t
        Left CS.SealNoKey -> SealCounts (s + 1) o (n + 1) f t
        Left CS.SealFp    -> SealCounts (s + 1) o n (f + 1) t
        Left _            -> SealCounts (s + 1) o n f (t + 1)
  in (c', ())

-- | (sealed, opened, nokey, fp, tag).
replaySealCounts :: IO (Int, Int, Int, Int, Int)
replaySealCounts = do
  SealCounts s o n f t <- readIORef sealCountsRef
  pure (s, o, n, f, t)

-- | The end-of-run line, and whether the other-PC case happened (nokey + fp > 0). A clear
-- capture prints @sealed=0@. The other-PC sentence rides the line itself (Envy condition 1).
replaySealSummary :: IO (String, Bool)
replaySealSummary = do
  (s, o, n, f, t) <- replaySealCounts
  let otherPc = n + f > 0
  pure ( "[REPLAY-SEAL] sealed=" ++ show s ++ " opened=" ++ show o ++ " absent=" ++ show (n + f + t)
           ++ " (nokey=" ++ show n ++ " fp=" ++ show f ++ " tag=" ++ show t ++ ")"
           ++ (if otherPc then "  <-- " ++ otherPcSentence else "")
       , otherPc )

-- | This replay's seal state ('clearReplaySeal' when no replay is loaded).
getReplaySeal :: IO ReplaySeal
getReplaySeal = withReplayState clearReplaySeal (pure . replSeal)

-- | True when the capture header marks bodies or bundle sealed. Gates every replay disk write
-- of a served body (Envy 12-18: a decrypted body never touches disk during a replay).
replayIsSealed :: IO Bool
replayIsSealed = (\r -> rsealBodies r || rsealBundle r) <$> getReplaySeal

-- No fallback to the generic URL/FIFO path. Missing old request bodies are
-- explicit misses, including a headerless candidate against a headered capture.
{-# INLINE lookupReplayMaterialResponse #-}
lookupReplayMaterialResponse :: Word8 -> String -> BS.ByteString -> IO (Maybe MR.ExactReply)
lookupReplayMaterialResponse method url body = do
  m <- readMVar replaySingleton
  case m of
    Nothing -> pure Nothing
    Just s -> atomicModifyIORef' (replMaterialConsumed s) $
      MR.takeExactReply (method,BS8.pack url,body) (replMaterialExact s)

-- | Every URL the capture recorded a paired response for, with the status of its
-- FIRST response. The asset vacuum reads this to enumerate what the session
-- actually fetched — including the 403s, which are exactly the entries a
-- capless re-fetch can repair.
--
-- Read-only over the load-time map; does not consume the per-URL FIFO index that
-- 'lookupReplayHttpResponse' advances, so calling it never perturbs a replay in
-- progress.
{-# INLINE replayCapturedUrlStatuses #-}
replayCapturedUrlStatuses :: IO [(String, Word16)]
replayCapturedUrlStatuses = withReplayState [] $ \s ->
  pure [ (u, st)
       | (u, entries) <- Map.toList (replHttpByUrl s)
       , (_rid, st, _ct, _body) <- take 1 entries
       ]

-- ============================================================
-- Diagnostic
-- ============================================================

replayStatusSummary :: IO String
replayStatusSummary = do
  m <- readMVar replaySingleton
  case m of
    Nothing -> pure "[Replay] inactive"
    Just s -> do
      pos <- readIORef (replPosRef s)
      cur <- readIORef (replCurrentFrameRef s)
      pure $ "[Replay] active path=" ++ rsCapturePath (replSettings s)
          ++ " records=" ++ show (V.length (replRecords s))
          ++ " frames=" ++ show (V.length (replFrameIndex s))
          ++ " pos=" ++ show pos
          ++ " currentFrame=" ++ show cur

-- ============================================================
-- Little-endian readers (no extra dep beyond bytestring)
-- ============================================================

readWord16LE :: BS.ByteString -> Int -> Word16
readWord16LE bs off =
  let b0 = fromIntegral (BS.index bs off)       :: Word16
      b1 = fromIntegral (BS.index bs (off + 1)) :: Word16
  in b0 + (b1 * 256)

readWord32LE :: BS.ByteString -> Int -> Word32
readWord32LE bs off =
  let b0 = fromIntegral (BS.index bs off)       :: Word32
      b1 = fromIntegral (BS.index bs (off + 1)) :: Word32
      b2 = fromIntegral (BS.index bs (off + 2)) :: Word32
      b3 = fromIntegral (BS.index bs (off + 3)) :: Word32
  in b0 + (b1 * 256) + (b2 * 65536) + (b3 * 16777216)

readWord64LE :: BS.ByteString -> Int -> Word64
readWord64LE bs off =
  let lo = fromIntegral (readWord32LE bs off)       :: Word64
      hi = fromIntegral (readWord32LE bs (off + 4)) :: Word64
  in lo + (hi * 4294967296)

-- ============================================================
-- HC#2 self-contained test driver
-- ============================================================

-- | Phase 2a HC#2 synth-only test driver. Activated by OpenGirl.hs when
-- --replay-test-mode is on argv (gated on a loaded replay singleton).
--
-- Emits one JSONL line per frame to stdout, plus one line per HTTP URL,
-- forming a deterministic trajectory. Two runs against the same input
-- capture must produce byte-identical output (HC#2 dispatch criterion).
--
-- Output format (one JSON object per line):
--
--   {"event":"capture","records":<int>,"frames":<int>,"urls":<int>}
--   {"event":"frame","num":<int>,"udp_drained":<int>,"udp_seqs":[<...>],"udp_payload_lens":[<...>],"eqg_drained":<int>,"eqg_msgnames":[<...>],"eqg_body_lens":[<...>]}
--   ...
--   {"event":"http","url":"<...>","status":<int>,"ctype_len":<int>,"body_len":<int>}
--   ...
--   {"event":"summary","frames_advanced":<int>,"udp_total":<int>,"eqg_total":<int>,"http_lookups":<int>}
--
-- No login, no renderer, no socket, no GUI. Runs in main thread, exits
-- cleanly when frame stream + URL set are exhausted.
runReplayTest :: IO ()
runReplayTest = do
  m <- readMVar replaySingleton
  case m of
    Nothing -> do
      putStrLn "{\"event\":\"error\",\"reason\":\"replay singleton not loaded\"}"
      hFlush stdout
    Just s -> do
      let recs = replRecords s
          frames = replFrameIndex s
          urlMap = replHttpByUrl s
      putStrLn $ "{\"event\":\"capture\""
              ++ ",\"records\":" ++ show (V.length recs)
              ++ ",\"frames\":" ++ show (V.length frames)
              ++ ",\"urls\":" ++ show (Map.size urlMap)
              ++ "}"
      udpTotalRef <- newIORef (0 :: Int)
      eqgTotalRef <- newIORef (0 :: Int)
      httpTotalRef <- newIORef (0 :: Int)
      framesAdvRef <- newIORef (0 :: Int)
      V.mapM_ (frameLine s udpTotalRef eqgTotalRef framesAdvRef) frames
      mapM_ (httpLine s httpTotalRef) (Map.keys urlMap)
      udpT <- readIORef udpTotalRef
      eqgT <- readIORef eqgTotalRef
      httpT <- readIORef httpTotalRef
      framesA <- readIORef framesAdvRef
      putStrLn $ "{\"event\":\"summary\""
              ++ ",\"frames_advanced\":" ++ show framesA
              ++ ",\"udp_total\":" ++ show udpT
              ++ ",\"eqg_total\":" ++ show eqgT
              ++ ",\"http_lookups\":" ++ show httpT
              ++ "}"
      hFlush stdout
  where
    frameLine s udpRef eqgRef famRef (fn, _idx) = do
      advanceReplayToFrame fn
      modifyIORef' famRef (+1)
      udps <- drainUdp s []
      eqgs <- drainEqg s []
      modifyIORef' udpRef (+ length udps)
      modifyIORef' eqgRef (+ length eqgs)
      let udpSeqs = map fst udps
          udpPlens = map snd udps
          eqgNames = map fst eqgs
          eqgBlens = map snd eqgs
      putStrLn $ "{\"event\":\"frame\""
              ++ ",\"num\":" ++ show fn
              ++ ",\"udp_drained\":" ++ show (length udps)
              ++ ",\"udp_payload_lens\":" ++ jsonIntList udpPlens
              ++ ",\"udp_seqs\":" ++ jsonIntList udpSeqs
              ++ ",\"eqg_drained\":" ++ show (length eqgs)
              ++ ",\"eqg_msgnames\":" ++ jsonStringList eqgNames
              ++ ",\"eqg_body_lens\":" ++ jsonIntList eqgBlens
              ++ "}"

    drainUdp s acc = do
      mb <- atomically $ tryReadTQueue (replUdpQueue s)
      case mb of
        Nothing -> pure (reverse acc)
        Just bs -> drainUdp s ((0 :: Int, BS.length bs) : acc)
        -- udpSeq not surfaced: takeNextReplayUdp doesn't expose it. For
        -- HC#2 trajectory determinism, drain count + payload lengths are
        -- sufficient to detect ordering / quantity divergence.

    drainEqg s acc = do
      mb <- atomically $ tryReadTQueue (replEqgQueue s)
      case mb of
        Nothing -> pure (reverse acc)
        Just (name, body) -> drainEqg s ((name, llsdBodyLen body) : acc)

    -- LLSD body "size proxy" — for HC#2 trajectory we just need a
    -- deterministic per-event scalar. Use the count of LLSD nodes as a
    -- structural proxy (reserialization length would be safer but adds
    -- a serialize call per event).
    llsdBodyLen body = case body of
      LLSD.LLSDMap m       -> 1 + sum (map (llsdBodyLen . snd) (Map.toList m))
      LLSD.LLSDArray a     -> 1 + sum (map llsdBodyLen (V.toList a))
      LLSD.LLSDString str  -> length str
      LLSD.LLSDBinary bs   -> BS.length bs
      _                    -> 1

    -- Drain ALL FIFO entries for the URL so trajectory exposes per-URL
    -- multiplicity (some URLs are hit twice in the same capture; the
    -- engine's URL-FIFO consumer must return distinct cached responses
    -- in capture order).
    httpLine _ httpRef url = drainHttp httpRef url 0
    drainHttp httpRef url idx = do
      mResp <- lookupReplayHttpResponse url
      case mResp of
        Just (status, ctype, body) -> do
          modifyIORef' httpRef (+1)
          putStrLn $ "{\"event\":\"http\""
                  ++ ",\"url\":" ++ jsonString url
                  ++ ",\"idx\":" ++ show idx
                  ++ ",\"status\":" ++ show status
                  ++ ",\"ctype_len\":" ++ show (BS.length ctype)
                  ++ ",\"body_len\":" ++ show (BS.length body)
                  ++ "}"
          drainHttp httpRef url (idx + 1)
        Nothing -> pure ()

-- ============================================================
-- JSON encoding helpers (no aeson dep — keep module self-contained)
-- ============================================================

jsonIntList :: Show a => [a] -> String
jsonIntList xs = "[" ++ go xs
  where
    go []     = "]"
    go [y]    = show y ++ "]"
    go (y:ys) = show y ++ "," ++ go ys

jsonStringList :: [String] -> String
jsonStringList xs = "[" ++ go xs
  where
    go []     = "]"
    go [y]    = jsonString y ++ "]"
    go (y:ys) = jsonString y ++ "," ++ go ys

-- | Minimal JSON string escape — handles backslash, quote, control chars.
-- Sufficient for replay trajectory (URLs + LLSD message names are ASCII).
jsonString :: String -> String
jsonString s = '"' : concatMap esc s ++ "\""
  where
    esc '"'  = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c
      | c < ' '   = "\\u" ++ pad4 (showHex (fromEnum c) "")
      | otherwise = [c]
    pad4 t = replicate (4 - length t) '0' ++ t
    showHex n acc = case n of
      0 -> if null acc then "0" else acc
      _ -> showHex (n `div` 16) (digit (n `mod` 16) : acc)
    digit n = "0123456789abcdef" !! n
