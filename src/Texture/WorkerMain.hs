{-# LANGUAGE OverloadedStrings #-}
-- | Texture.WorkerMain — Out-of-process texture download/decode worker.
--
-- Runs as @opengirl.exe --texture-worker@. Downloads J2K textures via HTTP,
-- decodes via OpenJPEG, and writes RGBA pixel data to temp files.
-- Communicates with the viewer via a stdin/stdout line protocol.
--
-- The worker owns its own GC heap (small: -A4m -N2), isolating the ~300MB
-- of download/decode allocations from the main render process's heap.
-- Crash-safe: if the worker dies, the viewer auto-respawns a fresh one.
module Texture.WorkerMain (textureWorkerMain) where

import System.IO (hSetBuffering, BufferMode(..), hFlush, stdout, stderr, stdin,
                  hPutStrLn, hReady, withBinaryFile, IOMode(..), hPutBuf)
import Data.IORef
import Data.Word (Word8, Word32)
import Control.Monad (when, void)
import Control.Exception (SomeException, try, bracket_)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Concurrent.QSem
import Foreign (Ptr, mallocBytes, withForeignPtr, castPtr, pokeByteOff, free, ForeignPtr)
import System.Directory (createDirectoryIfMissing, renameFile, getTemporaryDirectory)
import System.FilePath ((</>))
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Client.TLS as TLS

import LLCommon.UUID (uuidToString, uuidFromString, LLUUID, isNull)
import LLImage.OpenJPEG (decodeJ2K)
import Viewer.HttpThrottle (httpResponseToOffHeapBS)

-- | Worker internal state.
data WorkerState = WorkerState
  { wsManager       :: !HC.Manager
  , wsGetTexCap     :: !(IORef String)
  , wsFallbackCap   :: !(IORef String)
  , wsGeneration    :: !(IORef Int)
  , wsActive        :: !(TVar Int)         -- ^ Active download count
  , wsMaxConcurrent :: !Int                -- ^ Max concurrent downloads
  , wsDecodeSem     :: !QSem              -- ^ Limits concurrent J2K decodes
  , wsTempDir       :: !FilePath          -- ^ Temp directory for RGBA files
  , wsOutputQueue   :: !(TQueue String)   -- ^ Queued stdout responses (thread-safe)
  , wsAttempts      :: !(TVar (Map.Map String Int))  -- ^ Per-UUID retry count
  , wsRequested     :: !(TVar (Set.Set String))      -- ^ UUIDs already requested (dedup)
  , wsPendingQueue  :: !(TQueue (String, Bool, Maybe String))
    -- ^ Excess FETCH commands queued when concurrency limit is reached.
    --   Drained as download slots free up.
  }

-- | Entry point for texture worker mode.
{-# INLINE textureWorkerMain #-}
textureWorkerMain :: IO ()
textureWorkerMain = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  hSetBuffering stdin LineBuffering
  hPutStrLn stderr "[TexWorker] Starting..."

  -- Create HTTP manager
  mgr <- HC.newManager (TLS.tlsManagerSettings
    { HC.managerConnCount = 16
    , HC.managerResponseTimeout = HC.responseTimeoutMicro (15 * 1000000)
    })

  -- Set up temp directory
  sysTmp <- getTemporaryDirectory
  let tmpDir = sysTmp </> "opengirl-tex"
  createDirectoryIfMissing True tmpDir

  -- Initialize state
  ws <- do
    cap      <- newIORef ""
    fallback <- newIORef ""
    gen      <- newIORef 0
    active   <- newTVarIO 0
    sem      <- newQSem 4  -- max 4 concurrent J2K decodes
    outQ     <- newTQueueIO
    attempts <- newTVarIO Map.empty
    requested <- newTVarIO Set.empty
    pendingQ <- newTQueueIO
    pure (WorkerState mgr cap fallback gen active 8 sem tmpDir outQ attempts requested pendingQ)

  -- Handshake
  putStrLn "READY"
  hFlush stdout
  hPutStrLn stderr "[TexWorker] Ready"

  -- Main loop
  mainLoop ws

  hPutStrLn stderr "[TexWorker] Shutdown complete"

-- | Main loop: drain output queue, process stdin commands.
mainLoop :: WorkerState -> IO ()
mainLoop ws = do
  -- Drain all pending output messages to stdout
  drainOutputQueue ws
  -- Process stdin commands (non-blocking)
  processCommands ws
  -- Sleep 10ms (100 Hz tick)
  threadDelay 10000
  -- Check if stdin is still open
  stdinOk <- try (hReady stdin) :: IO (Either SomeException Bool)
  case stdinOk of
    Left _ -> pure ()  -- stdin closed, exit
    Right _ -> mainLoop ws

-- | Drain output queue to stdout (all pending messages).
drainOutputQueue :: WorkerState -> IO ()
drainOutputQueue ws = do
  mMsg <- atomically $ tryReadTQueue (wsOutputQueue ws)
  case mMsg of
    Nothing -> pure ()
    Just msg -> do
      putStrLn msg
      hFlush stdout
      drainOutputQueue ws

-- | Read and dispatch all available stdin commands.
processCommands :: WorkerState -> IO ()
processCommands ws = do
  ready <- try (hReady stdin) :: IO (Either SomeException Bool)
  case ready of
    Left _ -> pure ()
    Right False -> pure ()
    Right True -> do
      result <- try getLine :: IO (Either SomeException String)
      case result of
        Left _ -> pure ()
        Right line -> do
          dispatch ws line
          processCommands ws

-- | Handle a single command.
dispatch :: WorkerState -> String -> IO ()
dispatch ws line
  | take 6 line == "FETCH " = do
      let uuidStr = drop 6 line
      startFetch ws uuidStr False Nothing
  | take 12 line == "FETCH_BAKED " = do
      -- FETCH_BAKED <uuid> <fullUrl>
      let rest = drop 12 line
          (uuidStr, urlPart) = break (== ' ') rest
          fullUrl = drop 1 urlPart  -- skip the space
      startFetch ws uuidStr True (Just fullUrl)
  | take 12 line == "CAP_TEXTURE " = do
      writeIORef (wsGetTexCap ws) (drop 12 line)
      hPutStrLn stderr $ "[TexWorker] GetTexture cap set"
  | take 13 line == "CAP_FALLBACK " = do
      writeIORef (wsFallbackCap ws) (drop 13 line)
      hPutStrLn stderr $ "[TexWorker] Fallback cap set"
  | take 11 line == "GENERATION " = do
      case reads (drop 11 line) of
        [(g, _)] -> do
          writeIORef (wsGeneration ws) g
          -- Clear request dedup set and pending queue on generation bump
          atomically $ do
            writeTVar (wsRequested ws) Set.empty
            writeTVar (wsAttempts ws) Map.empty
          -- Drain and discard pending queue
          let drainQ = do
                m <- atomically $ tryReadTQueue (wsPendingQueue ws)
                case m of { Nothing -> pure (); Just _ -> drainQ }
          drainQ
          hPutStrLn stderr $ "[TexWorker] Generation bumped to " ++ show (g :: Int)
        _ -> pure ()
  | line == "QUIT" = do
      hPutStrLn stderr "[TexWorker] Quit received"
  | otherwise = do
      hPutStrLn stderr $ "[TexWorker] Unknown: " ++ line

-- | Start a texture download+decode on a background thread.
-- If the concurrency limit is reached, the request is queued and will be
-- started when a download slot frees up (see drainPending).
startFetch :: WorkerState -> String -> Bool -> Maybe String -> IO ()
startFetch ws uuidStr isBaked mFullUrl = do
  -- Dedup check
  alreadyRequested <- atomically $ do
    s <- readTVar (wsRequested ws)
    if Set.member uuidStr s
      then pure True
      else do
        modifyTVar' (wsRequested ws) (Set.insert uuidStr)
        pure False
  when (not alreadyRequested) $ do
    -- Check concurrency limit
    active <- atomically $ readTVar (wsActive ws)
    if active < wsMaxConcurrent ws
      then launchFetch ws uuidStr isBaked mFullUrl
      else atomically $ writeTQueue (wsPendingQueue ws) (uuidStr, isBaked, mFullUrl)

-- | Actually launch a download thread for one texture.
launchFetch :: WorkerState -> String -> Bool -> Maybe String -> IO ()
launchFetch ws uuidStr isBaked mFullUrl = do
  atomically $ modifyTVar' (wsActive ws) (+ 1)
  spawnGen <- readIORef (wsGeneration ws)
  void $ forkIO $ do
    result <- try (doFetch ws uuidStr isBaked mFullUrl spawnGen)
                :: IO (Either SomeException ())
    atomically $ modifyTVar' (wsActive ws) (subtract 1)
    -- Check generation — discard if stale
    curGen <- readIORef (wsGeneration ws)
    when (curGen == spawnGen) $
      case result of
        Left e -> do
          let reason = take 200 (show e)
          atomically $ writeTQueue (wsOutputQueue ws) $
            "FAIL " ++ uuidStr ++ " " ++ reason
        Right () -> pure ()
    -- Start next queued download now that a slot is free
    drainPending ws

-- | Start queued downloads as concurrency slots are available.
drainPending :: WorkerState -> IO ()
drainPending ws = do
  active <- atomically $ readTVar (wsActive ws)
  when (active < wsMaxConcurrent ws) $ do
    mNext <- atomically $ tryReadTQueue (wsPendingQueue ws)
    case mNext of
      Nothing -> pure ()
      Just (uuidStr, isBaked, mFullUrl) -> do
        launchFetch ws uuidStr isBaked mFullUrl
        drainPending ws

-- | Download, decode, and write RGBA to temp file.
doFetch :: WorkerState -> String -> Bool -> Maybe String -> Int -> IO ()
doFetch ws uuidStr isBaked mFullUrl spawnGen = do
  -- Retry backoff
  attempts <- atomically $ Map.findWithDefault 0 uuidStr <$> readTVar (wsAttempts ws)
  when (attempts > 0) $ do
    let delaySec = if attempts == 1 then 5 else 15 :: Int
    threadDelay (delaySec * 1000000)

  -- Check generation before download
  curGen <- readIORef (wsGeneration ws)
  when (curGen /= spawnGen) $ fail "Generation changed"

  -- Build URL
  url <- case mFullUrl of
    Just u -> pure u
    Nothing -> do
      cap <- readIORef (wsGetTexCap ws)
      when (null cap) $ fail "No GetTexture cap set"
      pure $ cap ++ "/?texture_id=" ++ uuidStr

  -- Download
  req0 <- HC.parseRequest url
  let req = req0 { HC.requestHeaders = [("Accept", "image/x-j2c")] }
  (status, j2cData) <- httpResponseToOffHeapBS req (wsManager ws)

  -- H18: a 403 (the baked-texture cap rejecting a non-baked request) triggers a single
  -- fallback-cap retry. Restructured so EXACTLY ONE of DONE (decodeAndWrite) / FAIL (a
  -- thrown `fail`, surfaced by launchFetch) is emitted for this uuid: on fallback success
  -- we return normally and must NOT fall through to a trailing 403 `fail` — previously the
  -- `fail "HTTP 403 (fallback attempted)"` always ran after a successful fallback decode, so
  -- the caller saw BOTH a DONE and a FAIL for the same uuid → it cached the texture as TEFailed.
  if status == 403 && not isBaked
    then do
      fallback <- readIORef (wsFallbackCap ws)
      if null fallback
        then fail "HTTP 403 (no fallback cap set)"
        else do
          let retryUrl = fallback ++ "/?texture_id=" ++ uuidStr
          req2 <- HC.parseRequest retryUrl
          let req2' = req2 { HC.requestHeaders = [("Accept", "image/x-j2c")] }
          (status2, j2cData2) <- httpResponseToOffHeapBS req2' (wsManager ws)
          if status2 >= 200 && status2 < 300 && BS.length j2cData2 >= 16
            then decodeAndWrite ws uuidStr j2cData2 spawnGen  -- emits DONE; return normally
            else fail $ "HTTP 403; fallback failed (HTTP " ++ show status2
                          ++ ", " ++ show (BS.length j2cData2) ++ " bytes)"
    else do
      when (status < 200 || status >= 300) $
        fail $ "HTTP " ++ show status
      when (BS.length j2cData < 16) $
        fail "Response too small"

      decodeAndWrite ws uuidStr j2cData spawnGen

-- | Decode J2K and write RGBA pixels to temp file.
decodeAndWrite :: WorkerState -> String -> BS.ByteString -> Int -> IO ()
decodeAndWrite ws uuidStr j2cData spawnGen = do
  -- Throttle concurrent decodes
  bracket_ (waitQSem (wsDecodeSem ws)) (signalQSem (wsDecodeSem ws)) $ do
    -- Check generation again (decode can take 100ms+)
    curGen <- readIORef (wsGeneration ws)
    when (curGen /= spawnGen) $ fail "Generation changed during decode"

    mResult <- decodeJ2K j2cData
    case mResult of
      Nothing -> do
        atomically $ modifyTVar' (wsAttempts ws) (Map.insertWith (+) uuidStr 1)
        fail "J2K decode failed"
      Just (w, h, rgbaFP) -> do
        let pixelBytes = w * h * 4
            tmpPath = wsTempDir ws </> uuidStr ++ ".rgba.tmp"
            finalPath = wsTempDir ws </> uuidStr ++ ".rgba"
        -- Write header (width, height as uint32 LE) + pixel data to temp file
        withBinaryFile tmpPath WriteMode $ \fh -> do
          -- 8-byte header: width(4) + height(4)
          headerBuf <- mallocBytes 8 :: IO (Ptr Word8)
          pokeByteOff headerBuf 0 (fromIntegral w :: Word32)
          pokeByteOff headerBuf 4 (fromIntegral h :: Word32)
          hPutBuf fh headerBuf 8
          free headerBuf
          -- Pixel data
          withForeignPtr rgbaFP $ \srcPtr ->
            hPutBuf fh (castPtr srcPtr :: Ptr Word8) pixelBytes
        -- Atomic rename: ensures main process never reads partial file
        renameFile tmpPath finalPath
        -- Signal completion via output queue
        atomically $ writeTQueue (wsOutputQueue ws) $
          "DONE " ++ uuidStr ++ " " ++ show w ++ " " ++ show h ++ " " ++ finalPath
