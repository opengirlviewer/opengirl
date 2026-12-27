{-# LANGUAGE OverloadedStrings #-}
-- | Audio.WorkerMain — Out-of-process audio worker.
--
-- Runs as @opengirl.exe --audio-worker@. Owns the miniaudio engine and
-- all audio FFI calls in a separate process. Communicates with the viewer
-- via a stdin\/stdout line protocol.
--
-- Implements Firestorm-style fade state machine:
--   IDLE → (URL arrives) → FADE_IN (3s ramp to 0.5)
--   FADE_IN/PLAYING → (different URL or null) → FADE_OUT (2s ramp to 0)
--   FADE_OUT complete → if nextURI is non-empty → start new stream → FADE_IN
--                     → if nextURI is empty → IDLE
--
-- The 2s fade-out acts as implicit debounce: rapid URL changes just update
-- nextURI. Only the final URL when fade completes actually plays.
module Audio.WorkerMain (audioWorkerMain) where

import System.IO (hSetBuffering, BufferMode(..), hFlush, stdout, stderr, stdin,
                   hPutStrLn, hReady, hSetEncoding, utf8)
import Data.IORef
import Control.Monad (when)
import Control.Exception (SomeException, try)
import Control.Concurrent (threadDelay, forkIO)
import Data.Time.Clock (getCurrentTime, diffUTCTime, UTCTime)
import Numeric (showFFloat)
import qualified Data.Map.Strict as Map
import Viewer.LaunchManifest (redactStreamUrl, redactUrlsIn)

import Audio.SoundFile (soundFileProblem, lengthProblem)
import Audio.Engine (AudioEngine, initAudioEngine, shutdownAudioEngine,
                     setMasterVolume, audioHasVorbis,
                     setListenerPosition, setListenerDirection,
                     setListenerWorldUp,
                     Sound, loadSound, freeSound, soundSeconds, startSound, stopSound, setSoundVolume,
                     setSoundLooping)
import Audio.Stream (ParcelStream, startParcelStream, stopParcelStream,
                     setStreamVolume, streamIsAlive, specBands, getStreamSpectrum,
                     setStreamSpectrumEnabled, recomputeStreamSpectrum,
                     streamSpectrumRecomputeCount)

-- ── Fade state machine (Firestorm-style) ───────────────────────────

data FadeState = FadeIdle | FadeIn | FadePlaying | FadeOut
  deriving (Eq, Show)

data AudioState = AudioState
  { asEngine    :: !AudioEngine
  , asStream    :: !(IORef (Maybe ParcelStream))
  , asNextURI   :: !(IORef String)      -- next URL to play ("" = silence)
  , asCurrentURI :: !(IORef String)     -- currently playing URL
  , asFadeState :: !(IORef FadeState)
  , asFadeStart :: !(IORef UTCTime)     -- when current fade started
  , asVolume    :: !(IORef Float)       -- current stream fade level (0..music target)
  , asMusicTarget :: !(IORef Float)     -- music volume the fade ramps to (0..1) — per-source stream gain
  , asSfxVol    :: !(IORef Float)       -- one-shot sound-effects volume (0..1), applied per managed sound
  , asSfxRing   :: !(IORef [Sound])     -- bounded ring of managed one-shot sounds (most-recent first), freed on recycle
  , asSpectrumOn :: !(IORef Bool)       -- On Air visualizer: emit SPEC lines (viewer toggles via SPECTRUM cmd)
  , asSfxOk     :: !(IORef Int)         -- one-shots that loaded and started (bounded log, see playSfx)
  , asSfxFail   :: !(IORef Int)         -- one-shots that failed to load/decode (bounded log, see playSfx)
  , asLoops     :: !(IORef (Map.Map String (Sound, FilePath, Float)))
    -- ^ Looped object sounds (llLoopSound), keyed by the object's id: (sound, file, gain). The viewer's sound pass
    -- owns the set (LOOP_START / LOOP_GAIN / LOOP_STOP); the effective volume is gain * SFX volume.
  }

fadeOutDuration :: Double
fadeOutDuration = 2.0  -- 2s fade-out (matches Firestorm — acts as debounce window)

fadeInDuration :: Double
fadeInDuration = 1.5   -- 1.5s fade-in

-- | Default music volume (the fade ceiling) before the viewer pushes the
-- user's saved value. Matches the historical Firestorm-style 0.5 default.
targetVolume :: Float
targetVolume = 0.5

-- | Size of the one-shot sound-effects ring. Sounds older than this many
-- triggers are freed on recycle; long enough that finished sounds are reclaimed
-- without cutting off audible ones under normal trigger rates.
sfxRingSize :: Int
sfxRingSize = 24

-- | Entry point for audio worker mode.
{-# INLINE audioWorkerMain #-}
audioWorkerMain :: IO ()
audioWorkerMain = do
  hSetEncoding stdin utf8   -- the viewer writes its commands in UTF-8 (Audio.WorkerClient)
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  hPutStrLn stderr "[AudioWorker] Starting..."
  mEngine <- initAudioEngine
  case mEngine of
    Nothing -> do
      hPutStrLn stderr "[AudioWorker] FATAL: engine init failed"
      putStrLn "ERROR"
      hFlush stdout
    Just engine -> do
      vorbis <- audioHasVorbis
      hPutStrLn stderr $ "[AudioWorker] Engine ready (vorbis=" ++ (if vorbis then "1" else "0") ++ ")"
      now <- getCurrentTime
      as <- do
        streamRef <- newIORef Nothing
        nextRef   <- newIORef ""
        curRef    <- newIORef ""
        stateRef  <- newIORef FadeIdle
        startRef  <- newIORef now
        volRef    <- newIORef 0.0
        musicTgtRef <- newIORef targetVolume  -- music ceiling (pushed by viewer on startup)
        sfxVolRef   <- newIORef 0.8           -- SFX default (pushed by viewer on startup)
        sfxRingRef  <- newIORef []
        specOnRef   <- newIORef False         -- visualizer off until the viewer opens On Air
        sfxOkRef    <- newIORef 0
        sfxFailRef  <- newIORef 0
        loopsRef    <- newIORef Map.empty
        pure (AudioState engine streamRef nextRef curRef stateRef startRef volRef
                         musicTgtRef sfxVolRef sfxRingRef specOnRef sfxOkRef sfxFailRef loopsRef)
      putStrLn "READY"
      hFlush stdout
      -- On Air visualizer: emit SPEC on its own fixed-cadence timer thread,
      -- DECOUPLED from the stdin command loop. The command loop's getLine can
      -- block for arbitrarily long between commands (the viewer sends them only
      -- on parcel/volume/panel changes — there is no per-frame LISTENER feed),
      -- so emitting SPEC inline with it throttled the visualizer to the command
      -- arrival rate (~2 Hz) instead of a smooth ~50 Hz. A dedicated 20ms timer
      -- runs independently and emits only while the panel is open (asSpectrumOn),
      -- so it never burns CPU idle and never blocks on stdin.
      _ <- forkIO (spectrumLoop as)
      mainLoop as
      -- Cleanup
      mStr <- readIORef (asStream as)
      case mStr of
        Just ps -> stopParcelStream ps
        Nothing -> pure ()
      readIORef (asSfxRing as) >>= mapM_ freeSound  -- reclaim any live one-shots
      readIORef (asLoops as) >>= mapM_ (\(s, _, _) -> stopSound s >> freeSound s)  -- and the object loops
      shutdownAudioEngine engine
      hPutStrLn stderr "[AudioWorker] Shutdown complete"

-- | Main loop: process stdin commands (non-blocking) + tick fade state machine.
mainLoop :: AudioState -> IO ()
mainLoop as = do
  -- Process all pending commands (non-blocking)
  processCommands as
  -- Tick the fade state machine
  tickFade as
  -- NOTE: the On Air spectrum is emitted by 'spectrumLoop' (a separate timer
  -- thread spawned in audioWorkerMain), NOT here — see that thread's rationale.
  -- Sleep 20ms (50 Hz tick rate — smooth fades, low CPU)
  threadDelay 20000
  -- Check if we should exit
  stdinOk <- try (hReady stdin) :: IO (Either SomeException Bool)
  case stdinOk of
    Left _ -> pure ()  -- stdin closed
    Right _ -> mainLoop as

-- | Read and process all available commands from stdin (non-blocking).
processCommands :: AudioState -> IO ()
processCommands as = do
  ready <- try (hReady stdin) :: IO (Either SomeException Bool)
  case ready of
    Left _ -> pure ()
    Right False -> pure ()  -- no data available
    Right True -> do
      result <- try getLine :: IO (Either SomeException String)
      case result of
        Left _ -> pure ()
        Right line -> do
          dispatch as line
          processCommands as  -- drain all pending

-- | Handle a single command.
dispatch :: AudioState -> String -> IO ()
dispatch as line = case parseCommand (takeWhile (/= '\r') line) of  -- a CRLF pipe must not end a path in '\r'
  Just (CmdPlayStream url) -> do
    -- Set nextURI. The fade state machine handles the rest.
    curURI <- readIORef (asCurrentURI as)
    writeIORef (asNextURI as) url
    state <- readIORef (asFadeState as)
    case state of
      FadeIdle -> do
        -- Nothing playing → start immediately with fade-in
        startStream as url
      FadeIn -> do
        -- Already fading in → if same URL, ignore (unless the stream is dead).
        -- If different, fade out first.
        if url == curURI then restartIfDead as url
        else startFadeOut as
      FadePlaying -> do
        -- Currently playing → if same URL, ignore (unless the stream is dead).
        -- If different, start fade-out.
        if url == curURI then restartIfDead as url
        else startFadeOut as
      FadeOut -> do
        -- Fading out → if SAME URL comes back, cancel fade and resume playing.
        -- This is the key Firestorm behavior: oscillation is absorbed because
        -- the URL flips back before the 2s fade-out completes.
        if url == curURI then do
          curVol <- readIORef (asVolume as)
          writeIORef (asFadeState as) FadeIn
          now <- getCurrentTime
          -- Set fade start so the fade-in continues from current volume
          let remaining = fadeInDuration * (1.0 - realToFrac curVol / realToFrac targetVolume)
          writeIORef (asFadeStart as) now
          hPutStrLn stderr $ "[AudioWorker] Fade-out cancelled, resuming: " ++ redactStreamUrl url
        else
          hPutStrLn stderr $ "[AudioWorker] Fade-out in progress, queued: " ++ redactStreamUrl url

  Just CmdStopStream -> do
    -- Ignore STOP while playing — the sim sends Music="" from adjacent
    -- parcels but we don't want to kill active music. Only TP (kills
    -- worker process entirely) or QUIT stops playback.
    state <- readIORef (asFadeState as)
    case state of
      FadeIdle -> pure ()  -- nothing playing, ignore
      _ -> hPutStrLn stderr "[AudioWorker] STOP ignored (music sticky, TP kills worker)"

  Just CmdEndMusic -> endMusic as

  Just (CmdPlayFile path) ->
    -- One-shot sound effect at the current SFX volume (independent of music).
    playSfx as 1.0 path

  Just (CmdPlaySfx gain path) ->
    -- One-shot world sound at gain * SFX volume (the viewer folds the sound's own gain and its distance in).
    playSfx as gain path

  Just (CmdLoopStart key gain path) -> loopStart as key gain path

  Just (CmdLoopGain key gain) -> do
    loops <- readIORef (asLoops as)
    case Map.lookup key loops of
      Nothing -> pure ()
      Just (s, p, _) -> do
        sfx <- readIORef (asSfxVol as)
        setSoundVolume s (gain * sfx)
        writeIORef (asLoops as) (Map.insert key (s, p, gain) loops)

  Just (CmdLoopStop key) -> do
    loops <- readIORef (asLoops as)
    case Map.lookup key loops of
      Nothing -> pure ()
      Just (s, _, _) -> do
        _ <- stopSound s
        freeSound s
        writeIORef (asLoops as) (Map.delete key loops)
        hPutStrLn stderr $ "[AudioWorker] LOOP stop " ++ key ++ " (" ++ show (Map.size loops - 1) ++ " active)"

  Just CmdLoopStopAll -> do
    loops <- readIORef (asLoops as)
    mapM_ (\(s, _, _) -> stopSound s >> freeSound s) loops
    writeIORef (asLoops as) Map.empty
    when (not (Map.null loops)) $
      hPutStrLn stderr $ "[AudioWorker] LOOP stop-all (" ++ show (Map.size loops) ++ ")"

  Just (CmdVolume vol) -> do
    -- MUSIC volume: the per-source stream gain the fade ramps to. Apply live
    -- if a stream is currently playing; otherwise it takes effect on next fade.
    writeIORef (asMusicTarget as) vol
    st <- readIORef (asFadeState as)
    when (st == FadePlaying) $ setStreamVol as vol

  Just (CmdMaster vol) ->
    -- MASTER volume: engine-wide gain over everything (music + SFX).
    setMasterVolume (asEngine as) vol

  Just (CmdSfx vol) -> do
    -- SFX volume: applied to each managed one-shot at play time, and live to the looping object sounds.
    old <- readIORef (asSfxVol as)
    writeIORef (asSfxVol as) vol
    when (vol /= old) $
      readIORef (asLoops as) >>= mapM_ (\(s, _, g) -> setSoundVolume s (g * vol))

  Just (CmdListener x y z fx fy fz) -> do
    setListenerPosition (asEngine as) x y z
    setListenerDirection (asEngine as) fx fy fz
    setListenerWorldUp (asEngine as) 0 1 0

  Just (CmdSpectrum on) -> do
    -- On Air visualizer toggle: the viewer turns the FFT on when the panel is
    -- open and off when closed, so it never computes idle.
    writeIORef (asSpectrumOn as) on
    setStreamSpectrumEnabled on

  Just CmdQuit -> do
    hPutStrLn stderr "[AudioWorker] Quit received"
    -- Totals for the gates (the per-play lines are bounded): one-shots played / failed, loops playing now.
    ok <- readIORef (asSfxOk as)
    bad <- readIORef (asSfxFail as)
    loopsNow <- Map.size <$> readIORef (asLoops as)
    hPutStrLn stderr $ "[AudioWorker] totals sfxPlays=" ++ show ok ++ " sfxFailed=" ++ show bad
                    ++ " loopsActiveAtQuit=" ++ show loopsNow
    -- Signal exit by closing nextURI (mainLoop will detect stdin close)
    pure ()

  Nothing -> do
    hPutStrLn stderr $ "[AudioWorker] Unknown: " ++ redactUrlsIn line

-- | Dedicated timer thread: emit the current spectrum to the viewer at a fixed
-- ~50 Hz cadence, INDEPENDENT of the stdin command loop. Runs for the life of
-- the worker but only writes a SPEC line while the On Air panel is open
-- (asSpectrumOn) — otherwise it just sleeps, so it costs nothing when the panel
-- is closed. Decoupling it from the command loop is the whole point: that loop's
-- getLine blocks between (rare) commands, which previously throttled the
-- visualizer to the command-arrival rate (~2 Hz). This thread never touches
-- stdin, so it ticks smoothly at 50 Hz while enabled.
spectrumLoop :: AudioState -> IO ()
spectrumLoop as = do
  -- TEMP (strip): rate-diagnostic state — emit count this window + last sampled
  -- C recompute count + the window-start wall clock.
  emitCntRef  <- newIORef (0 :: Int)
  lastFftRef  <- streamSpectrumRecomputeCount >>= newIORef
  t0Ref       <- getCurrentTime >>= newIORef
  go emitCntRef lastFftRef t0Ref
  where
    go emitCntRef lastFftRef t0Ref = do
      didEmit <- emitSpectrum as
      when didEmit $ modifyIORef' emitCntRef (+1)
      -- TEMP (strip): once per second, log the REAL fft + emit rates so the main
      -- session can confirm the fix. fft = C recompute delta; emit = SPEC lines.
      now <- getCurrentTime
      t0  <- readIORef t0Ref
      let dt = realToFrac (diffUTCTime now t0) :: Double
      when (dt >= 1.0) $ do
        fftNow  <- streamSpectrumRecomputeCount
        fftLast <- readIORef lastFftRef
        emits   <- readIORef emitCntRef
        let fftPerS  = round (fromIntegral (fftNow - fftLast) / dt) :: Int
            emitPerS = round (fromIntegral emits / dt) :: Int
        -- Only log while the visualizer is actually running (panel open) so it
        -- doesn't spam stderr once per second forever while idle.
        when (fftPerS > 0 || emitPerS > 0) $ do
          hPutStrLn stderr ("[VIZ-RATE] fft=" ++ show fftPerS ++ "/s emit=" ++ show emitPerS ++ "/s")
          hFlush stderr
        writeIORef lastFftRef fftNow
        writeIORef emitCntRef 0
        writeIORef t0Ref now
      threadDelay 20000   -- 20ms → ~50 Hz while enabled (>30 Hz = smooth bars)
      go emitCntRef lastFftRef t0Ref

-- | Recompute (50 Hz) + emit the current spectrum band levels to the viewer
-- (stdout) when the visualizer is enabled. Returns True if a SPEC line was
-- written (for the rate diagnostic). Silent (no line, no recompute) when off so
-- it costs nothing. When idle (no stream) we emit zeros so the bars fall to the
-- floor instead of freezing. Called only from 'spectrumLoop'.
--
-- The recompute is the whole fix: it runs the FFT on the LATEST PCM window at
-- this fixed 50 Hz tick, so the visible bar rate is the tick rate, NOT the audio
-- buffer/period cadence (which made the bars step ~2 Hz before).
emitSpectrum :: AudioState -> IO Bool
emitSpectrum as = do
  on <- readIORef (asSpectrumOn as)
  if not on then pure False else do
    st <- readIORef (asFadeState as)
    spec <- if st == FadeIdle
              then pure (replicate specBands 0)
              else recomputeStreamSpectrum >> getStreamSpectrum
    putStrLn ("SPEC " ++ unwords (map (\v -> showFFloat (Just 3) v "") spec))
    hFlush stdout
    pure True

-- | Start a new stream immediately with fade-in.
startStream :: AudioState -> String -> IO ()
startStream as url = do
  -- Stop any existing stream
  mStr <- readIORef (asStream as)
  case mStr of
    Just ps -> stopParcelStream ps
    Nothing -> pure ()
  writeIORef (asStream as) Nothing
  -- Start new stream
  hPutStrLn stderr $ "[AudioWorker] Starting stream: " ++ redactStreamUrl url
  mNew <- startParcelStream (asEngine as) url
  writeIORef (asStream as) mNew
  writeIORef (asCurrentURI as) url
  -- Begin fade-in from 0 (per-source stream gain, not engine master)
  writeIORef (asVolume as) 0.0
  setStreamVol as 0.0
  now <- getCurrentTime
  writeIORef (asFadeStart as) now
  writeIORef (asFadeState as) FadeIn
  hPutStrLn stderr "[AudioWorker] Fade-in started"

-- | A PLAY_STREAM for the URL already "playing" is normally a no-op, but if the
-- stream itself is gone (startParcelStream returned Nothing, or its download
-- thread exited) the fade state machine would sit in Playing forever with no
-- sound. Start it again.
restartIfDead :: AudioState -> String -> IO ()
restartIfDead as url = do
  mStr <- readIORef (asStream as)
  alive <- maybe (pure False) streamIsAlive mStr
  when (not alive) $ do
    hPutStrLn stderr $ "[AudioWorker] PLAY for current URL but stream is dead; restarting: " ++ redactStreamUrl url
    startStream as url

-- | Begin fade-out of current stream.
startFadeOut :: AudioState -> IO ()
startFadeOut as = do
  now <- getCurrentTime
  writeIORef (asFadeStart as) now
  writeIORef (asFadeState as) FadeOut
  hPutStrLn stderr "[AudioWorker] Fade-out started"

-- | The person switched music off or pressed Stop: close the connection to the music server now, without a fade.
-- Sent again about once a second while music is off, so it says something only when it ends something.
endMusic :: AudioState -> IO ()
endMusic as = do
  writeIORef (asNextURI as) ""
  state <- readIORef (asFadeState as)
  when (state /= FadeIdle) $ do
    hPutStrLn stderr "[AudioWorker] Music off: ending the stream"
    readIORef (asStream as) >>= mapM_ stopParcelStream
    writeIORef (asStream as) Nothing
    writeIORef (asCurrentURI as) ""
    writeIORef (asVolume as) 0.0
    writeIORef (asFadeState as) FadeIdle

-- | Tick the fade state machine (called every 20ms).
tickFade :: AudioState -> IO ()
tickFade as = do
  state <- readIORef (asFadeState as)
  case state of
    FadeIdle -> pure ()

    FadeIn -> do
      now <- getCurrentTime
      start <- readIORef (asFadeStart as)
      tgt <- readIORef (asMusicTarget as)
      let elapsed = realToFrac (diffUTCTime now start) :: Double
          t = min 1.0 (elapsed / fadeInDuration)
          vol = tgt * realToFrac t
      writeIORef (asVolume as) vol
      setStreamVol as vol
      when (t >= 1.0) $ do
        writeIORef (asFadeState as) FadePlaying
        hPutStrLn stderr "[AudioWorker] Fade-in complete, playing"

    FadePlaying -> pure ()

    FadeOut -> do
      now <- getCurrentTime
      start <- readIORef (asFadeStart as)
      tgt <- readIORef (asMusicTarget as)
      let elapsed = realToFrac (diffUTCTime now start) :: Double
          t = min 1.0 (elapsed / fadeOutDuration)
          vol = tgt * (1.0 - realToFrac t)
      writeIORef (asVolume as) vol
      setStreamVol as vol
      when (t >= 1.0) $ do
        -- Fade-out complete. Stop current stream.
        mStr <- readIORef (asStream as)
        case mStr of
          Just ps -> stopParcelStream ps
          Nothing -> pure ()
        writeIORef (asStream as) Nothing
        writeIORef (asCurrentURI as) ""
        -- Check nextURI: if non-empty, start it. If empty, go idle.
        nextURI <- readIORef (asNextURI as)
        if null nextURI
          then do
            writeIORef (asFadeState as) FadeIdle
            setStreamVol as 0.0
            hPutStrLn stderr "[AudioWorker] Fade-out complete → idle"
          else do
            hPutStrLn stderr $ "[AudioWorker] Fade-out complete → starting: " ++ redactStreamUrl nextURI
            startStream as nextURI

-- | Set the per-source volume of the currently-active parcel stream (if any).
setStreamVol :: AudioState -> Float -> IO ()
setStreamVol as vol = do
  mStr <- readIORef (asStream as)
  case mStr of
    Just ps -> setStreamVolume ps vol
    Nothing -> pure ()

-- | Open a sound file to play it looped or once, or say why not. 'soundFileProblem' looks at the file before the
-- decoder does, 'lengthProblem' at the length the decoder found.
openSound :: AudioState -> Bool -> FilePath -> IO (Either String Sound)
openSound as looped path = soundFileProblem path >>= \problem -> case problem of
  Just why -> pure (Left why)
  Nothing  -> loadSound (asEngine as) path >>= \loaded -> case loaded of
    Nothing  -> pure (Left "decoder refused it")
    Just snd -> lengthProblem looped <$> soundSeconds snd >>= \bad -> case bad of
      Just why -> freeSound snd >> pure (Left why)
      Nothing  -> pure (Right snd)

-- | Play a one-shot sound effect at the current SFX volume. Uses a managed
-- sound (the fire-and-forget engine API has no per-sound gain) so SFX can be
-- attenuated independently of music. A bounded ring frees old sounds on
-- recycle, keeping memory flat without needing an end-of-playback callback.
playSfx :: AudioState -> Float -> FilePath -> IO ()
playSfx as gain path = do
  sfx <- readIORef (asSfxVol as)
  let vol = sfx * gain
  mSound <- openSound as False path
  case mSound of
    Left why -> do
      -- Decode/init failed: skip, but say so. The silent skip hid that no Ogg Vorbis sound could load at all
      -- (2026-09-30). Bounded: the first 20, then every 100th.
      n <- atomicModifyIORef' (asSfxFail as) (\k -> (k + 1, k + 1))
      when (n <= 20 || n `mod` 100 == 0) $
        hPutStrLn stderr $ "[AudioWorker] SFX load FAILED #" ++ show n ++ " (" ++ why ++ "): " ++ path
    Right snd -> do
      n <- atomicModifyIORef' (asSfxOk as) (\k -> (k + 1, k + 1))
      when (n <= 20 || n `mod` 100 == 0) $
        hPutStrLn stderr $ "[AudioWorker] SFX play #" ++ show n ++ " vol=" ++ showFFloat (Just 2) vol "" ++ ": " ++ path
      setSoundVolume snd vol
      _ <- startSound snd
      ring <- readIORef (asSfxRing as)
      let ring' = snd : ring
      if length ring' > sfxRingSize
        then do
          let (keep, old) = splitAt sfxRingSize ring'
          mapM_ freeSound old
          writeIORef (asSfxRing as) keep
        else writeIORef (asSfxRing as) ring'

-- | Start (or replace) the looping sound of one object. The same file already looping on that object only takes the
-- new gain, so a repeated LOOP_START never restarts the loop audibly.
loopStart :: AudioState -> String -> Float -> FilePath -> IO ()
loopStart as key gain path = do
  sfx <- readIORef (asSfxVol as)
  loops <- readIORef (asLoops as)
  case Map.lookup key loops of
    Just (s, p, _) | p == path -> do
      setSoundVolume s (gain * sfx)
      writeIORef (asLoops as) (Map.insert key (s, p, gain) loops)
    old -> do
      case old of
        Just (s, _, _) -> stopSound s >> freeSound s
        Nothing        -> pure ()
      mSound <- openSound as True path
      case mSound of
        Left why -> do
          writeIORef (asLoops as) (Map.delete key loops)
          hPutStrLn stderr $ "[AudioWorker] LOOP load FAILED " ++ key ++ " (" ++ why ++ "): " ++ path
        Right s -> do
          setSoundLooping s True
          setSoundVolume s (gain * sfx)
          _ <- startSound s
          let loops' = Map.insert key (s, path, gain) loops
          writeIORef (asLoops as) loops'
          hPutStrLn stderr $ "[AudioWorker] LOOP start " ++ key ++ " gain=" ++ showFFloat (Just 2) gain ""
                          ++ " (" ++ show (Map.size loops') ++ " active): " ++ path

-- ── Command types ──────────────────────────────────────────────────

data WorkerCmd
  = CmdPlayStream !String
  | CmdStopStream
  | CmdEndMusic                       -- ^ Music switched off: end the stream now
  | CmdPlayFile !FilePath
  | CmdPlaySfx !Float !FilePath       -- ^ One-shot world sound: gain (x SFX volume), file
  | CmdLoopStart !String !Float !FilePath  -- ^ Object loop: object key, gain (x SFX volume), file
  | CmdLoopGain !String !Float
  | CmdLoopStop !String
  | CmdLoopStopAll
  | CmdVolume !Float                  -- ^ Music (parcel-stream) volume
  | CmdMaster !Float                  -- ^ Master (engine-wide) volume
  | CmdSfx !Float                     -- ^ Sound-effects (one-shot) volume
  | CmdListener !Float !Float !Float !Float !Float !Float
  | CmdSpectrum !Bool                 -- ^ On Air visualizer on/off
  | CmdQuit

parseCommand :: String -> Maybe WorkerCmd
parseCommand line
  | take 12 line == "PLAY_STREAM " = Just (CmdPlayStream (drop 12 line))
  | line == "STOP_STREAM"          = Just CmdStopStream
  | line == "END_MUSIC"            = Just CmdEndMusic
  | take 10 line == "PLAY_FILE "   = Just (CmdPlayFile (drop 10 line))
  -- The file path is the REST of the line (it may contain spaces); the key and gain are single words before it.
  | take 9 line == "PLAY_SFX "     = case splitWords 1 (drop 9 line) of
      Just ([g], path) | [(gv, "")] <- reads g, not (null path) -> Just (CmdPlaySfx gv path)
      _ -> Nothing
  | take 11 line == "LOOP_START "  = case splitWords 2 (drop 11 line) of
      Just ([k, g], path) | [(gv, "")] <- reads g, not (null path) -> Just (CmdLoopStart k gv path)
      _ -> Nothing
  | take 10 line == "LOOP_GAIN "   = case words (drop 10 line) of
      [k, g] | [(gv, "")] <- reads g -> Just (CmdLoopGain k gv)
      _ -> Nothing
  | take 10 line == "LOOP_STOP "   = Just (CmdLoopStop (drop 10 line))
  | line == "LOOP_STOPALL"         = Just CmdLoopStopAll
  | take 7 line == "VOLUME "       = parseFloatCmd CmdVolume (drop 7 line)
  | take 7 line == "MASTER "       = parseFloatCmd CmdMaster (drop 7 line)
  | take 4 line == "SFX "          = parseFloatCmd CmdSfx (drop 4 line)
  | take 9 line == "LISTENER "     = parseListener (drop 9 line)
  | take 9 line == "SPECTRUM "     = Just (CmdSpectrum (drop 9 line == "1"))
  | line == "QUIT"                 = Just CmdQuit
  | otherwise                      = Nothing

-- | The first @n@ space-separated words, and the rest of the line after them (spaces kept).
splitWords :: Int -> String -> Maybe ([String], String)
splitWords 0 s = Just ([], s)
splitWords n s = case break (== ' ') s of
  (w, ' ' : rest) | not (null w) -> fmap (\(ws, r) -> (w : ws, r)) (splitWords (n - 1) rest)
  _ -> Nothing

parseFloatCmd :: (Float -> WorkerCmd) -> String -> Maybe WorkerCmd
parseFloatCmd mk s = case reads s of
  [(v, "")] -> Just (mk v)
  _         -> Nothing

parseListener :: String -> Maybe WorkerCmd
parseListener s = case words s of
  [xs, ys, zs, fxs, fys, fzs] ->
    case (reads xs, reads ys, reads zs, reads fxs, reads fys, reads fzs) of
      ([(x,"")], [(y,"")], [(z,"")], [(fx,"")], [(fy,"")], [(fz,"")]) ->
        Just (CmdListener x y z fx fy fz)
      _ -> Nothing
  _ -> Nothing
