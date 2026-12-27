{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Audio.Stream — Streaming audio playback for Shoutcast/Icecast MP3 streams.
--
-- Wraps cbits/audio_stream.c: minimp3 decode + ring buffer + custom ma_data_source.
-- Haskell side handles HTTP streaming; C side handles decode + playback.
--
-- Uses raw TCP sockets instead of http-client for streaming to avoid
-- chunked transfer encoding overhead and HTTP library buffering issues
-- that cause the ring buffer to drain below real-time.
--
-- Deferred sound init: the sound object is created only AFTER the first MP3
-- frame is decoded (so channel count + sample rate are known). This prevents
-- format mismatches that cause clipping/distortion.
--
-- Teleport safety: stopParcelStream sets the C-side active flag to 0 before
-- killing the thread, preventing the data source callback from touching a
-- dead engine. All operations check isAudioShutdown.
module Audio.Stream
  ( StreamSource
  , ParcelStream(..)
  , startParcelStream
  , stopParcelStream
  , setStreamVolume
  , streamIsAlive
    -- On Air visualizer (global, cheap): FFT spectrum tapped from the playing PCM.
  , specBands
  , getStreamSpectrum
  , setStreamSpectrumEnabled
  , recomputeStreamSpectrum
  , streamSpectrumRecomputeCount  -- TEMP (strip): rate diagnostic
  ) where

import Foreign.Ptr       (Ptr, nullPtr)
import Foreign.C.Types   (CInt(..), CLLong(..))
import Foreign.Marshal.Array (allocaArray, peekArray)
import Control.Monad     (unless, when, void)
import Control.Concurrent (ThreadId, forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, tryPutMVar, takeMVar, tryReadMVar)
import Control.Exception  (SomeException, try, catch, bracket, finally)
import Data.IORef
import Data.Char (toLower)
import System.IO (hFlush, stdout, stderr, hPutStrLn)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Viewer.ReplaySocket
import Viewer.ReplaySocketByteString (recv, sendAll)
import Network.URI (parseURI, uriAuthority, uriRegName, uriPort, uriPath, uriQuery,
                    uriScheme)
import qualified Data.Text as T
import qualified Viewer.Release as Release  -- the User-Agent names the release ("OpenGirl/0.7.0"), never a hard-coded number

import Audio.Engine (AudioEngine, isAudioShutdown)
import Viewer.LaunchManifest (redactStreamUrl, redactUrlsIn)
import Audio.Icy (IcyHeaders(..), icyHeadersFrom, newIcyDemux, icyFeed,
                  parseStreamTitle, icyWireEncode)

-- | Opaque types
data CStreamSource
type StreamSource = Ptr CStreamSource

data MASound
type Sound = Ptr MASound

-- ── C imports ──────────────────────────────────────────────────────────

foreign import ccall "stream_source_create"
  c_stream_create :: IO StreamSource

foreign import ccall "stream_source_push_bytes"
  c_stream_push :: StreamSource -> Ptr a -> CInt -> IO ()

foreign import ccall "stream_source_is_ready"
  c_stream_is_ready :: StreamSource -> IO CInt

foreign import ccall "stream_source_stop"
  c_stream_stop :: StreamSource -> IO ()

foreign import ccall "stream_source_destroy"
  c_stream_destroy :: StreamSource -> IO ()

foreign import ccall "stream_sound_init"
  c_stream_sound_init :: AudioEngine -> StreamSource -> Sound -> IO CInt

foreign import ccall "ma_sound_alloc"
  c_sound_alloc :: IO Sound

foreign import ccall "ma_sound_free"
  c_sound_free :: Sound -> IO ()

foreign import ccall "ma_sound_start_bridge"
  c_sound_start :: Sound -> IO CInt

foreign import ccall "ma_sound_stop_bridge"
  c_sound_stop :: Sound -> IO CInt

foreign import ccall "ma_sound_set_vol"
  c_sound_set_vol :: Sound -> Float -> IO ()

-- On Air visualizer spectrum (global — one parcel stream plays at a time).
foreign import ccall unsafe "stream_get_spectrum"
  c_stream_get_spectrum :: Ptr Float -> CInt -> IO CInt

foreign import ccall unsafe "stream_set_spectrum_enabled"
  c_stream_set_spectrum_enabled :: CInt -> IO ()

-- Recompute the spectrum from the latest PCM ring. Called by the worker's 50 Hz
-- timer so the FFT update rate is fixed at the tick rate (not the audio buffer
-- cadence). Cheap: one N=512 FFT per call, no-op while disabled.
foreign import ccall unsafe "recompute_stream_spectrum"
  c_recompute_stream_spectrum :: IO ()

-- TEMP (strip): total FFT recomputes since start — for the [VIZ-RATE] diagnostic.
foreign import ccall unsafe "stream_spectrum_recompute_count"
  c_stream_spectrum_recompute_count :: IO CLLong

-- ── Haskell API ────────────────────────────────────────────────────────

-- | Number of frequency bands the analyzer produces (must match SPEC_BANDS in
-- cbits/audio_stream.c).
specBands :: Int
specBands = 24

-- | Read the current spectrum band levels (0..1). Cheap: copies 16 floats.
{-# INLINE getStreamSpectrum #-}
getStreamSpectrum :: IO [Float]
getStreamSpectrum = allocaArray specBands $ \p -> do
  n <- c_stream_get_spectrum p (fromIntegral specBands)
  peekArray (fromIntegral n) p

-- | Enable/disable the analyzer. Only the worker calls this — the viewer turns
-- it on when the On Air panel opens and off when it closes (no compute idle).
{-# INLINE setStreamSpectrumEnabled #-}
setStreamSpectrumEnabled :: Bool -> IO ()
setStreamSpectrumEnabled on = c_stream_set_spectrum_enabled (if on then 1 else 0)

-- | Recompute the FFT spectrum from the latest PCM. The worker calls this on its
-- 50 Hz timer just before reading the bands, so the visible update rate is fixed
-- at the tick rate, independent of the audio buffer/period size. No-op (cheap)
-- while the analyzer is disabled.
{-# INLINE recomputeStreamSpectrum #-}
recomputeStreamSpectrum :: IO ()
recomputeStreamSpectrum = c_recompute_stream_spectrum

-- | TEMP (strip): total FFT recomputes since start. The worker diffs this once a
-- second to log the real FFT rate for the [VIZ-RATE] diagnostic.
{-# INLINE streamSpectrumRecomputeCount #-}
streamSpectrumRecomputeCount :: IO Int
streamSpectrumRecomputeCount = fromIntegral <$> c_stream_spectrum_recompute_count

-- | Worker-side diagnostics go to STDERR (the worker log). stdout is the
-- protocol pipe the viewer drains and discards, so anything printed there is lost.
musicLog :: String -> IO ()
musicLog s = hPutStrLn stderr s >> hFlush stderr

-- | One stream response header for the worker log: a Location is an address (scheme +
-- host only), a cookie or an auth header never prints its value, and any other value has
-- the addresses inside it cut to scheme + host.
headerForLog :: String -> String -> String
headerForLog n v
  | name == "location" = redactStreamUrl v
  | name `elem` ["set-cookie", "cookie", "authorization", "www-authenticate"] = "<redacted>"
  | otherwise = redactUrlsIn v
  where name = map toLower (filter (/= ' ') n)

-- | The volume the worker last asked the stream for. A sound created after that
-- request (first connect) starts here, not at a hard-coded level, so a mute set
-- before the sound exists is never audible.
{-# NOINLINE desiredVolRef #-}
desiredVolRef :: IORef Float
desiredVolRef = unsafePerformIO (newIORef 0.0)

-- | Diagnostics: stream reconnects since worker start, and ma_sounds currently
-- alive on a ring. liveSounds must never exceed 1.
{-# NOINLINE reconnectCountRef #-}
reconnectCountRef :: IORef Int
reconnectCountRef = unsafePerformIO (newIORef 0)

{-# NOINLINE liveSoundsRef #-}
liveSoundsRef :: IORef Int
liveSoundsRef = unsafePerformIO (newIORef 0)

-- | False once the download thread has exited (it has, or the stream was stopped).
{-# INLINE streamIsAlive #-}
streamIsAlive :: ParcelStream -> IO Bool
streamIsAlive ps = maybe True (const False) <$> tryReadMVar (psDoneVar ps)

-- | Active parcel music stream.
data ParcelStream = ParcelStream
  { psSource    :: !StreamSource     -- ^ C streaming data source
  , psSoundRef  :: !(IORef (Maybe Sound))  -- ^ Sound handle (created after format known)
  , psThread    :: !ThreadId         -- ^ HTTP download thread
  , psURL       :: !String           -- ^ URL being streamed
  , psStopFlag  :: !(IORef Bool)     -- ^ Cooperative shutdown flag
  , psSocketRef :: !(IORef (Maybe Socket))  -- ^ Active socket (close to unblock recv)
  , psDoneVar   :: !(MVar ())        -- ^ Signaled when download thread exits
  }

-- | Set the per-source volume of the active parcel stream (0.0–1.0).
-- This is the stream's own gain, independent of the engine master volume,
-- so music can be attenuated separately from sound effects. No-op until the
-- sound object has been created (after the first decoded frame).
{-# INLINE setStreamVolume #-}
setStreamVolume :: ParcelStream -> Float -> IO ()
setStreamVolume ps vol = do
  writeIORef desiredVolRef vol
  mSound <- readIORef (psSoundRef ps)
  case mSound of
    Just snd -> c_sound_set_vol snd vol
    Nothing  -> pure ()

-- | Start streaming parcel music from a URL. Returns Nothing on failure.
{-# INLINE startParcelStream #-}
startParcelStream :: AudioEngine -> String -> IO (Maybe ParcelStream)
startParcelStream engine url = do
  -- Don't start if engine is shut down (during TP)
  shutdown <- isAudioShutdown
  if shutdown then do
    musicLog "[MUSIC] Skipping stream start — engine is shut down"
    hFlush stdout
    return Nothing
  else do
    musicLog $ "[MUSIC] Starting stream: " ++ redactStreamUrl url
    -- This fetch is raw TCP: there is no TLS in it. An https:// parcel URL is
    -- still attempted (the port falls back to 80, and hosts that serve both do
    -- answer there) but say so plainly rather than failing mysteriously.
    when (isHttpsURL url) $
      musicLog "[MUSIC] NOTE: https:// stream — this fetch has no TLS; trying plain HTTP on the same host"
    hFlush stdout
    src <- c_stream_create
    if src == nullPtr then do
      musicLog "[MUSIC] ERROR: stream_source_create failed"
      hFlush stdout
      return Nothing
    else do
      soundRef <- newIORef Nothing
      stopFlag <- newIORef False
      sockRef  <- newIORef Nothing
      doneVar  <- newEmptyMVar
      tid <- forkIO $
        streamLoop engine src soundRef url stopFlag sockRef
          `finally` void (tryPutMVar doneVar ())
      musicLog "[MUSIC] Stream thread started, waiting for format..."
      hFlush stdout
      return $ Just $ ParcelStream src soundRef tid url stopFlag sockRef doneVar

-- | Stop and clean up a parcel stream.
-- Safe to call during TP: stops C-side first to prevent callbacks,
-- then cooperatively shuts down the download thread, then destroys the source.
-- Uses flag + socket close instead of killThread (killThread deadlocks on
-- Windows FFI calls blocked in recv).
{-# INLINE stopParcelStream #-}
stopParcelStream :: ParcelStream -> IO ()
stopParcelStream ps = do
  musicLog $ "[MUSIC] Stopping stream: " ++ redactStreamUrl (psURL ps)
  hFlush stdout
  -- 1. Signal C-side to stop (makes data source callback output silence)
  c_stream_stop (psSource ps)
  -- 2. H7 (UAF fix): raise the stop flag BEFORE freeing anything. The download
  --    thread (readLoop) checks this flag before initAndStartSound, so once it is
  --    set the thread will not create/init a new sound — closing the race where the
  --    thread allocated (and registered with miniaudio) a sound *after* this function
  --    had already freed it and nulled psSoundRef.
  writeIORef (psStopFlag ps) True
  -- 3. Cooperative shutdown: close the socket to unblock a recv() the download
  --    thread may be blocked in.
  mSock <- readIORef (psSocketRef ps)
  case mSock of
    Just sock -> close sock `catch` (\(_ :: SomeException) -> pure ())
    Nothing   -> pure ()
  -- 4. Wait for the download thread to fully exit (up to 6s — covers worst-case
  --    5s reconnect delay with 100ms flag checks). After this returns no other
  --    thread can touch the sound, so the free below is race-free.
  _ <- timeout 6000000 (takeMVar (psDoneVar ps))
  -- 5. H7: NOW stop + free the sound object — only after the download thread has
  --    exited (step 4), so it can be neither used-after-free nor re-created post-free.
  mSnd <- readIORef (psSoundRef ps)
  case mSnd of
    Just snd -> do
      _ <- c_sound_stop snd
      c_sound_free snd
      writeIORef (psSoundRef ps) Nothing
      n <- atomicModifyIORef' liveSoundsRef (\k -> (k - 1, k - 1))
      musicLog $ "[MUSIC] Sound freed live=" ++ show n
    Nothing -> pure ()
  -- 6. Let miniaudio's audio thread fully drain and settle after the sound free,
  --    before destroying the source it referenced.
  threadDelay 300000  -- 300ms
  -- 7. Destroy the C-side stream source
  c_stream_destroy (psSource ps)
  musicLog "[MUSIC] Stream stopped"
  hFlush stdout

-- ── Raw socket streaming ─────────────────────────────────────────────

-- | True for an @https:@ URL. Used only to log the no-TLS limitation.
isHttpsURL :: String -> Bool
isHttpsURL url = case parseURI url of
  Just u  -> map toLower (uriScheme u) == "https:"
  Nothing -> False

-- | Parse a URL into (host, port, path). Returns Nothing on failure.
parseStreamURL :: String -> Maybe (String, String, String)
parseStreamURL url = do
  uri  <- parseURI url
  auth <- uriAuthority uri
  let host = uriRegName auth
      port = case uriPort auth of
               (':':p) -> p
               _       -> "80"
      path = let p = uriPath uri ++ uriQuery uri
             in if null p then "/" else p
  if null host then Nothing else Just (host, port, path)

-- | Reconnecting stream loop. On error/disconnect, waits and retries.
-- Start download immediately, then reconnect loop on error.
-- Checks stop flag and isAudioShutdown before each attempt.
streamLoop :: AudioEngine -> StreamSource -> IORef (Maybe Sound) -> String
           -> IORef Bool -> IORef (Maybe Socket) -> IO ()
streamLoop engine src soundRef url stopFlag sockRef = do
  musicLog "[MUSIC] Starting download..."
  hFlush stdout
  loop where
  loop = do
    stopped <- readIORef stopFlag
    shutdown <- isAudioShutdown
    if stopped || shutdown then do
      when shutdown $ do
        musicLog "[MUSIC] Engine shut down, stream loop exiting"
        hFlush stdout
    else do
      result <- try (doRawStream engine src soundRef url stopFlag sockRef)
                  :: IO (Either SomeException ())
      stopped' <- readIORef stopFlag
      unless stopped' $ case result of
        Left e -> do
          rc <- atomicModifyIORef' reconnectCountRef (\k -> (k + 1, k + 1))
          musicLog $ "[MUSIC] Stream error: " ++ redactUrlsIn (show e) ++ " reconnects=" ++ show rc
          hFlush stdout
          interruptibleDelay stopFlag 5000000
          loop
        Right () -> do
          rc <- atomicModifyIORef' reconnectCountRef (\k -> (k + 1, k + 1))
          musicLog $ "[MUSIC] Stream ended, reconnecting... reconnects=" ++ show rc
          hFlush stdout
          interruptibleDelay stopFlag 2000000
          loop

-- | Sleep in 100ms chunks, exiting early if the stop flag is set.
interruptibleDelay :: IORef Bool -> Int -> IO ()
interruptibleDelay flag totalUs = go totalUs
  where
    chunk = 100000  -- 100ms
    go remaining
      | remaining <= 0 = pure ()
      | otherwise = do
          stopped <- readIORef flag
          unless stopped $ do
            threadDelay (min chunk remaining)
            go (remaining - chunk)

-- | Connect via raw TCP, send HTTP/1.0 GET, follow redirects, stream MP3 data.
doRawStream :: AudioEngine -> StreamSource -> IORef (Maybe Sound) -> String
            -> IORef Bool -> IORef (Maybe Socket) -> IO ()
doRawStream engine src soundRef url stopFlag sockRef = followRedirects url 0 where
  maxRedirects = 5 :: Int

  followRedirects currentUrl redirCount = do
    when (redirCount > maxRedirects) $
      error "[MUSIC] Too many redirects"
    case parseStreamURL currentUrl of
      Nothing -> error $ "[MUSIC] Bad URL: " ++ redactStreamUrl currentUrl
      Just (host, port, path) -> do
        musicLog $ "[MUSIC] Connecting to " ++ host ++ ":" ++ port   -- never the path: it can carry a token
        hFlush stdout
        let hints = defaultHints { addrSocketType = Stream }
        addrs <- getAddrInfo (Just hints) (Just host) (Just port)
        stopped <- readIORef stopFlag   -- switched off while the name was looked up: don't connect any more
        case addrs of
          _ | stopped -> pure ()
          [] -> error $ "[MUSIC] DNS failed: " ++ host
          (addr:_) -> bracket
            (openSocket addr)
            (\sock -> do
              writeIORef sockRef Nothing
              gracefulClose sock 1000 `catch` (\(_ :: SomeException) -> pure ()))
            (\sock -> do
              writeIORef sockRef (Just sock)  -- store for cooperative close
              connect sock (addrAddress addr)
              setSocketOption sock RecvBuffer (2 * 1024 * 1024)  -- 2MB recv buffer
              -- Icy-MetaData: 1 is the whole ask — it is what makes the server
              -- interleave "what is playing right now" into the body. Without
              -- it (we sent 0 until 2026-09-13) the On Air panel has no title
              -- source at all on the many stations that publish no stats page.
              let reqBS = BS8.pack $ "GET " ++ path ++ " HTTP/1.0\r\n"
                       ++ "Host: " ++ host ++ "\r\n"
                       ++ "User-Agent: OpenGirl/" ++ T.unpack Release.releaseVersionPrefix ++ " (Haskell)\r\n"
                       ++ "Icy-MetaData: 1\r\n"
                       ++ "Accept: */*\r\n"
                       ++ "Connection: close\r\n"
                       ++ "\r\n"
              sendAll sock reqBS
              (statusCode, headers, leftover) <- readHeaders sock
              musicLog $ "[MUSIC] HTTP " ++ show statusCode
              hFlush stdout
              if statusCode >= 300 && statusCode < 400
                then case findHeader "location" headers of
                  Nothing -> error "[MUSIC] Redirect with no Location header"
                  Just loc -> do
                    let newUrl = if isPrefixOf "http" loc then loc
                                 else "http://" ++ host ++
                                      (if port /= "80" then ":" ++ port else "")
                                      ++ loc
                    musicLog $ "[MUSIC] Redirect -> " ++ redactStreamUrl newUrl
                    hFlush stdout
                    followRedirects newUrl (redirCount + 1)
                else if statusCode == 200 || statusCode == 0 {- ICY -}
                then do
                  -- What the station said about itself, and how often it will
                  -- interleave a metadata block into the audio. Reported to the
                  -- viewer once per connect; the panel shows it until the next.
                  let icyH = icyHeadersFrom headers
                  emitIcyInfo icyH
                  lastTitleRef <- newIORef (T.pack "\0none")  -- can't equal a real title
                  let feedChunk demux bytes = do
                        let (demux', audio, metas) = icyFeed demux bytes
                        unless (BS.null audio) $
                          BS.useAsCStringLen audio $ \(ptr, len) ->
                            c_stream_push src ptr (fromIntegral len)
                        mapM_ (handleMetaBlock lastTitleRef) metas
                        pure demux'
                  demux0 <- feedChunk (newIcyDemux (icyMetaInt icyH)) leftover
                  soundStarted <- newIORef False
                  let readLoop demux = do
                        stopped <- readIORef stopFlag
                        shutdown <- isAudioShutdown
                        unless (stopped || shutdown) $ do
                          chunk <- recv sock 65536
                          unless (BS.null chunk) $ do
                            -- Metadata blocks are cut out HERE: what reaches
                            -- c_stream_push is audio only. Pushing the blocks
                            -- too would put non-frame bytes into mpg123's feed
                            -- every icy-metaint bytes — a periodic decode glitch.
                            demux' <- feedChunk demux chunk
                            started <- readIORef soundStarted
                            unless started $ do
                              ready <- c_stream_is_ready src
                              -- H7 (UAF fix): do NOT init a sound once stop has been
                              -- signaled. stopParcelStream frees the sound only after
                              -- this thread exits, so a sound created here post-signal
                              -- would race the teardown / be freed out from under it.
                              stopping <- readIORef stopFlag
                              when (ready /= 0 && not stopping) $ do
                                initAndStartSound engine src soundRef
                                writeIORef soundStarted True
                            readLoop demux'
                  readLoop demux0
                else
                  error $ "[MUSIC] HTTP " ++ show statusCode
            )

-- ── ICY metadata reporting (worker -> viewer line protocol) ──────────
--
-- The worker's stdout IS the pipe the viewer reads (Audio.WorkerClient's
-- drainHandle), so a plain putStrLn of a protocol line is the delivery
-- mechanism — the same one the On Air spectrum already uses for @SPEC@.
-- Text fields are hex-encoded ('icyWireEncode') because the two ends of that
-- pipe do not agree on a character encoding and one undecodable byte would
-- kill the reader thread.

-- | Report the station headers once per connect:
-- @ICYINFO \<metaint\> \<bitrate\> \<name\> \<genre\> \<url\>@ (hex fields, @-@ = empty).
emitIcyInfo :: IcyHeaders -> IO ()
emitIcyInfo h = do
  putStrLn $ unwords
    [ "ICYINFO"
    , show (icyMetaInt h)
    , show (icyBitrate h)
    , icyWireEncode (icyName h)
    , icyWireEncode (icyGenre h)
    , icyWireEncode (icyUrl h)
    ]
  hFlush stdout

-- | One completed metadata block: report the title when it actually changed.
-- Well-behaved servers send an empty block when nothing changed, but not all
-- do, so the de-duplication is here as well as in the viewer.
handleMetaBlock :: IORef T.Text -> BS.ByteString -> IO ()
handleMetaBlock lastRef blk =
  case parseStreamTitle blk of
    Nothing    -> pure ()
    Just title -> do
      prev <- readIORef lastRef
      when (title /= prev) $ do
        writeIORef lastRef title
        putStrLn $ "ICYTITLE " ++ icyWireEncode title
        hFlush stdout

-- | Read HTTP response headers. Returns (statusCode, [(name, value)], leftoverBody).
readHeaders :: Socket -> IO (Int, [(String, String)], BS.ByteString)
readHeaders sock = go BS.empty where
  go buf =
    case BS8.breakSubstring "\r\n\r\n" buf of
      (hdrs, rest)
        | not (BS.null rest) -> do
            let body = BS.drop 4 rest
                hdrLines = BS8.split '\n' hdrs
                statusLine = if null hdrLines then "" else BS8.unpack (head hdrLines)
                code = parseStatusCode statusLine
                parsed = [ parseHeaderLine (BS8.unpack l)
                         | l <- drop 1 hdrLines
                         , not (BS.null (BS8.strip l)) ]
            musicLog $ "[MUSIC] Response: " ++ statusLine
            mapM_ (\(n,v) -> musicLog $ "[MUSIC]   " ++ n ++ ": " ++ headerForLog n v) parsed
            hFlush stdout
            return (code, parsed, body)
        | otherwise -> do
            chunk <- recv sock 65536
            if BS.null chunk
              then error "[MUSIC] Connection closed during headers"
              else go (BS.append buf chunk)

  parseStatusCode line =
    let ws = words line
    in if length ws >= 2
       then case reads (ws !! 1) of
              [(n, _)] -> n
              _        -> 0
       else 0

  parseHeaderLine line =
    case break (== ':') line of
      (name, ':':' ':val) -> (map toLower name, trimCR val)
      (name, ':':val)     -> (map toLower name, trimCR val)
      _                   -> ("", trimCR line)

  trimCR = reverse . dropWhile (== '\r') . reverse

-- | Find a header value by lowercase name.
findHeader :: String -> [(String, String)] -> Maybe String
findHeader name = lookup name

-- | Check if a string starts with a prefix.
isPrefixOf :: String -> String -> Bool
isPrefixOf prefix str = take (length prefix) str == prefix

-- | Create the sound object and start playback (called after format is detected).
-- Starts at target volume immediately — no Haskell-side ramp thread.
-- (The old forkIO ramp was a use-after-free: the thread held a raw sound pointer
-- that got freed by stopParcelStream, causing distortion and overlapping audio.)
-- Checks isAudioShutdown before initializing the sound.
initAndStartSound :: AudioEngine -> StreamSource -> IORef (Maybe Sound) -> IO ()
initAndStartSound engine src soundRef = do
  shutdown <- isAudioShutdown
  when shutdown $ do
    musicLog "[MUSIC] Skipping sound init — engine is shut down"
    hFlush stdout
  existing <- readIORef soundRef
  case existing of
   Just _ | not shutdown -> do
    -- RECONNECT: the sound already reads this ring and the decoder feed carries
    -- on across connections, so keep it. Creating a second sound on the same
    -- ring (and overwriting soundRef) leaked the first one: k live copies drain
    -- the ring at (k+1)x real time (choppy audio), and the leaked copies keep
    -- their volume, so a mute only reached the newest one.
    n <- readIORef liveSoundsRef
    musicLog $ "[MUSIC] Reconnect: keeping live sound live=" ++ show n
   _ -> unless shutdown $ do
    snd <- c_sound_alloc
    if snd == nullPtr then
      musicLog "[MUSIC] ERROR: ma_sound_alloc failed"
    else do
      r <- c_stream_sound_init engine src snd
      if r /= 0 then do
        c_sound_free snd
        musicLog $ "[MUSIC] ERROR: stream_sound_init failed (" ++ show r ++ ")"
      else do
        vol <- readIORef desiredVolRef
        c_sound_set_vol snd vol
        _ <- c_sound_start snd
        writeIORef soundRef (Just snd)
        n <- atomicModifyIORef' liveSoundsRef (\k -> (k + 1, k + 1))
        musicLog $ "[MUSIC] Sound started (vol=" ++ show vol ++ ") live=" ++ show n
    hFlush stdout
