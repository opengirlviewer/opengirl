-- | Audio.WorkerClient — Viewer-side interface to the audio worker process.
--
-- Spawns @opengirl.exe --audio-worker@ as a child process and communicates
-- via stdin\/stdout pipes. The worker owns all miniaudio FFI — if it crashes,
-- the viewer is unaffected.
--
-- Auto-respawn: if the worker dies (crash or pipe error), the next command
-- automatically spawns a fresh worker. Music resumes on the next parcel change.
module Audio.WorkerClient
  ( AudioWorker
  , IcyUpdate(..)
  , spawnAudioWorker
  , workerPlayStream
  , workerStopStream
  , workerEndMusic
  , workerPlayFile
  , workerPlaySfx
  , workerLoopStart
  , workerLoopGain
  , workerLoopStop
  , workerLoopStopAll
  , workerGeneration
  , workerSetVolume
  , workerSetMaster
  , workerSetSfx
  , workerUpdateListener
  , workerSetSpectrum
  , workerGetSpectrum
  , workerDrainIcy
  , workerKill
  , workerShutdown
  , workerIsAlive
  ) where

import Viewer.ReplayProcess (CreateProcess(..), StdStream(..), ProcessHandle,
                       proc, createProcess, waitForProcess, terminateProcess)
import System.IO (Handle, hSetBuffering, BufferMode(..), hPutStrLn, hSetEncoding, utf8,
                  hFlush, stdout, hGetLine, hClose, openFile, IOMode(..))
import System.Exit (ExitCode)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (SomeException, catch, try)
import Data.IORef
import Control.Monad (when)
import System.Timeout (timeout)
import System.Environment (getExecutablePath, lookupEnv)
import Data.Text (Text)
import Audio.Icy (icyWireDecode, workerLine)

-- | A now-playing change the audio worker reported from the live stream.
--
-- 'IcyStation' lands once per stream connect (what the server said about
-- itself); 'IcyTitle' lands every time the playing track changes. The viewer
-- drains these once a frame with 'workerDrainIcy'.
data IcyUpdate
  = IcyStation
      { iuMetaInt :: !Int    -- ^ @icy-metaint@; 0 = this server sends no metadata
      , iuBitrate :: !Int    -- ^ kbps, -1 unknown
      , iuName    :: !Text   -- ^ station name
      , iuGenre   :: !Text
      , iuUrl     :: !Text   -- ^ station home page
      }
  | IcyTitle !Text           -- ^ "Artist - Track"
  deriving (Eq, Show)

-- | Internal state for a single worker process.
data WorkerProc = WorkerProc
  { wpStdin   :: !Handle
  , wpProcess :: !ProcessHandle
  }

-- | Handle to the audio worker. Holds a mutable ref to the current worker
-- process (or Nothing if it died). Auto-respawns on next command.
data AudioWorker = AudioWorker
  { awProc      :: !(IORef (Maybe WorkerProc))
  , awExePath   :: !FilePath
  , awSpawnLock :: !(MVar ())  -- ^ Prevents double-spawn when multiple threads call sendCmd
  , awSpectrum  :: !(IORef [Float])  -- ^ Latest On Air spectrum bands (parsed from worker stdout)
  , awIcy       :: !(IORef [IcyUpdate])
    -- ^ ICY now-playing updates the worker has reported and the viewer has not
    -- yet consumed, OLDEST FIRST. Appended by the stdout reader, drained once a
    -- frame by 'workerDrainIcy'. Bounded (see 'pushIcy') so a viewer that stops
    -- draining — or a stream that goes berserk — can never grow it without end.
  , awSpecEnabled :: !(IORef Bool)
    -- ^ Desired On Air FFT state. A fresh worker boots with the analyzer OFF, and
    -- the viewer only sends SPECTRUM on a panel-open EDGE — which never re-fires
    -- across a TP/crash respawn while the panel stays open. We record the desired
    -- state here and replay it to every (re)spawned worker ('reArmSpectrum'), so the
    -- visualizer survives teleports and worker crashes instead of freezing.
  , awGen :: !(IORef Int)
    -- ^ How many worker processes have been spawned. A respawn (TP kill, crash) loses every looping object sound
    -- the old process was playing; the viewer's sound pass compares this to restart them.
  }

-- | Where the audio worker's stderr (engine init, stream start, PCM diagnostics)
-- is logged — relative to the viewer's CWD. Draining it (the old behaviour) threw
-- the worker's diagnostics away and was a blind spot when debugging audio; logging
-- it to a file preserves them. Truncated once per session in 'spawnAudioWorker';
-- each (re)spawn appends, so a TP respawn doesn't clobber the cold-load log.
workerLogPath :: FilePath
workerLogPath = "audio_worker.log"

-- | Spawn the audio worker process. Returns Nothing on failure.
{-# INLINE spawnAudioWorker #-}
spawnAudioWorker :: IO (Maybe AudioWorker)
spawnAudioWorker = do
  exePath <- getExecutablePath
  -- Fresh worker log per viewer session (doSpawn appends thereafter).
  _ <- (try (writeFile workerLogPath "") :: IO (Either SomeException ()))
  specRef <- newIORef []
  icyRef <- newIORef []
  specEnabledRef <- newIORef False
  genRef <- newIORef 1
  mProc <- doSpawn specRef icyRef exePath
  case mProc of
    Nothing -> return Nothing
    Just wp -> do
      ref <- newIORef (Just wp)
      lock <- newMVar ()
      let aw = AudioWorker ref exePath lock specRef icyRef specEnabledRef genRef
      monitorWorker aw wp
      return (Just aw)

-- | Spawn the actual OS process, wait for READY handshake. The spectrum and ICY
-- IORefs are handed to the stdout reader so it can park parsed SPEC and ICY
-- lines for the viewer.
doSpawn :: IORef [Float] -> IORef [IcyUpdate] -> FilePath -> IO (Maybe WorkerProc)
doSpawn specRef icyRef exePath = go `catch` spawnErr
  where
    go = do
      -- Worker stderr → a log FILE (workerLogPath), not the inherited parent
      -- stderr. Inheriting the launch script's `2>&1 | Tee-Object` pipe crashes
      -- the worker during RTS/DLL startup before READY; a file handle avoids that
      -- AND preserves the worker's diagnostics (engine init, stream, PCM) for
      -- debugging — appended so a TP-respawn doesn't clobber the cold-load log.
      herrFile <- openFile workerLogPath AppendMode
      hSetBuffering herrFile LineBuffering
      let cp = (proc exePath ["--audio-worker", "+RTS", "-N1", "-A4m", "-xn", "-RTS"])
            { std_in  = CreatePipe
            , std_out = CreatePipe
            , std_err = UseHandle herrFile
            }
      (Just hin, Just hout, _, ph) <- createProcess cp
      -- UTF-8 on both ends of the command pipe (audioWorkerMain has the other one). In the PC's code page the write
      -- threw at a letter the page lacks (a Windows account name in the path of a sound, a land's music address): the
      -- worker was given up, and the next command started another one.
      hSetEncoding hin utf8
      hSetBuffering hin LineBuffering
      firstRes <- try (awaitReady hout 4) :: IO (Either SomeException String)
      case firstRes of
        Right "READY" -> do
          _ <- forkIO (drainHandle specRef icyRef hout)
          putStrLn "[AudioClient] Audio worker ready"
          hFlush stdout
          return (Just (WorkerProc hin ph))
        Right other -> do
          putStrLn $ "[AudioClient] Audio worker handshake failed: " ++ other
          hFlush stdout
          terminateProcess ph
          return Nothing
        Left e -> do
          -- Capture the worker exit code: -1073741515 (0xC0000135 DLL_NOT_FOUND)
          -- means a runtime DLL (openjp2/libmpg123-0/clang runtime) is missing
          -- from the exe dir — the launch scripts must deploy them next to the exe.
          ec <- (try (waitForProcess ph) :: IO (Either SomeException ExitCode))
          putStrLn $ "[AudioClient] Audio worker failed to start: " ++ show e
                   ++ " (exit " ++ show ec ++ ")"
          hFlush stdout
          return Nothing

    -- The worker is this same exe; a few pre-dispatch prints (e.g. [LINEAGE])
    -- can precede READY on the handshake pipe. Skip them instead of failing.
    awaitReady :: Handle -> Int -> IO String
    awaitReady h n = do
      line <- hGetLine h
      if line == "READY" || n <= 0 then return line else awaitReady h (n - 1)

    spawnErr :: SomeException -> IO (Maybe WorkerProc)
    spawnErr e = do
      putStrLn $ "[AudioClient] Spawn failed: " ++ show e
      hFlush stdout
      return Nothing

-- | Background thread: detects worker exit, clears the ref.
monitorWorker :: AudioWorker -> WorkerProc -> IO ()
monitorWorker aw wp = do
  _ <- forkIO $ do
    (waitForProcess (wpProcess wp) >> pure ()) `catch` ignoreErr
    writeIORef (awProc aw) Nothing
    -- Drop the On Air visualizer to the floor on worker death so the bars don't
    -- freeze on their last values until the next respawn re-arms the FFT.
    writeIORef (awSpectrum aw) (replicate 24 0)
    putStrLn "[AudioClient] Worker exited — will respawn on next command"
    hFlush stdout
  pure ()
  where
    ignoreErr :: SomeException -> IO ()
    ignoreErr _ = pure ()

-- | Read the worker's stdout line by line until EOF (background thread).
-- Parses @SPEC v1 v2 ...@ lines (On Air visualizer) into the spectrum ref and
-- @ICYINFO@ \/ @ICYTITLE@ lines (now-playing) into the ICY queue; every other
-- line is discarded (the worker logs to stderr, not stdout).
drainHandle :: IORef [Float] -> IORef [IcyUpdate] -> Handle -> IO ()
drainHandle specRef icyRef h = go `catch` done
  where
    go :: IO ()
    go = do
      line <- hGetLine h
      case words line of
        ("SPEC":rest) -> writeIORef specRef (map readF rest)
        -- ICYINFO <metaint> <bitrate> <name> <genre> <url>  (text fields hex)
        ("ICYINFO":mi:br:nm:gn:ur:_) ->
          pushIcy icyRef (IcyStation (readI mi) (readI br)
                                     (icyWireDecode nm)
                                     (icyWireDecode gn)
                                     (icyWireDecode ur))
        ("ICYTITLE":t:_) -> pushIcy icyRef (IcyTitle (icyWireDecode t))
        _             -> pure ()
      go
    readF s = case reads s of [(v,_)] -> v; _ -> 0
    readI s = case reads s of [(v,_)] -> v; _ -> (-1) :: Int
    done :: SomeException -> IO ()
    done _ = pure ()

-- | Append one ICY update to the pending queue, oldest first.
--
-- Capped: if nothing is draining (no frame loop yet, or a stalled one) the list
-- must not grow without bound, and the NEWEST updates are the ones worth
-- keeping — an old track title is of no use to anybody.
pushIcy :: IORef [IcyUpdate] -> IcyUpdate -> IO ()
pushIcy icyRef u = atomicModifyIORef' icyRef $ \q ->
  (lastN icyQueueCap (q ++ [u]), ())
  where
    lastN n xs = let d = length xs - n in if d > 0 then drop d xs else xs

-- | How many undrained ICY updates to keep. Generous next to the real rate
-- (one per track), small enough to be free.
icyQueueCap :: Int
icyQueueCap = 32

-- | Ensure the worker is alive, respawning if needed. Returns the live proc.
-- Uses awSpawnLock to prevent double-spawn when EQG + UDP threads both
-- call sendCmd after TP kills the worker.
{-# INLINE ensureWorker #-}
ensureWorker :: AudioWorker -> IO (Maybe WorkerProc)
ensureWorker aw = do
  mProc <- readIORef (awProc aw)
  case mProc of
    Just wp -> return (Just wp)
    Nothing -> withMVar (awSpawnLock aw) $ \_ -> do
      -- Re-check inside lock (another thread may have spawned while we waited)
      mProc2 <- readIORef (awProc aw)
      case mProc2 of
        Just wp -> return (Just wp)
        Nothing -> do
          putStrLn "[AudioClient] Respawning worker..."
          hFlush stdout
          mNew <- doSpawn (awSpectrum aw) (awIcy aw) (awExePath aw)
          case mNew of
            Nothing -> return Nothing
            Just wp -> do
              writeIORef (awProc aw) (Just wp)
              modifyIORef' (awGen aw) (+ 1)
              monitorWorker aw wp
              reArmSpectrum aw wp
              return (Just wp)

-- | After a (re)spawn, replay the desired On Air FFT state to the fresh worker.
-- A fresh worker boots with the analyzer OFF, and the viewer only sends SPECTRUM
-- on a panel-open EDGE — which never re-fires across a TP/crash respawn while the
-- panel stays open. Without this the On Air visualizer freezes after every
-- teleport (the new worker emits no SPEC lines, so the bars keep their stale
-- pre-TP values). Idempotent; a no-op while the panel is closed (awSpecEnabled False).
reArmSpectrum :: AudioWorker -> WorkerProc -> IO ()
reArmSpectrum aw wp = do
  wantSpec <- readIORef (awSpecEnabled aw)
  when wantSpec $ do
    putStrLn "[AudioClient] Re-arming On Air FFT on respawned worker"
    hFlush stdout
    (hPutStrLn (wpStdin wp) "SPECTRUM 1" >> hFlush (wpStdin wp)) `catch` ignoreErr
  where
    ignoreErr :: SomeException -> IO ()
    ignoreErr _ = pure ()

-- | Send a command to the worker. Auto-respawns if dead.
{-# INLINE sendCmd #-}
sendCmd :: AudioWorker -> String -> IO ()
sendCmd aw cmd = do
  mProc <- ensureWorker aw
  case mProc of
    Nothing -> pure ()
    Just wp ->
      (hPutStrLn (wpStdin wp) (workerLine cmd) >> hFlush (wpStdin wp)) `catch` onErr
  where
    onErr :: SomeException -> IO ()
    onErr _ = do
      writeIORef (awProc aw) Nothing
      putStrLn "[AudioClient] Write failed — worker will respawn"
      hFlush stdout

-- | Start streaming parcel music from a URL.
{-# INLINE workerPlayStream #-}
workerPlayStream :: AudioWorker -> String -> IO ()
workerPlayStream w url = sendCmd w ("PLAY_STREAM " ++ url)

-- | Stop the current parcel music stream.
{-# INLINE workerStopStream #-}
workerStopStream :: AudioWorker -> IO ()
workerStopStream w = sendCmd w "STOP_STREAM"

-- | The person switched music off or pressed Stop: end the connection to the land's music server now. (The worker
-- ignores STOP_STREAM while music plays, because the region sends an empty address at parcel borders.)
{-# INLINE workerEndMusic #-}
workerEndMusic :: AudioWorker -> IO ()
workerEndMusic w = sendCmd w "END_MUSIC"

-- | Fire-and-forget: play a sound file from disk.
{-# INLINE workerPlayFile #-}
workerPlayFile :: AudioWorker -> FilePath -> IO ()
workerPlayFile w path = sendCmd w ("PLAY_FILE " ++ path)

-- | One-shot world sound at @gain@ x the SFX volume (the caller folds in the sound's gain and its distance).
{-# INLINE workerPlaySfx #-}
workerPlaySfx :: AudioWorker -> Float -> FilePath -> IO ()
workerPlaySfx w gain path = sendCmd w ("PLAY_SFX " ++ show gain ++ " " ++ path)

-- | Start (or re-gain) the looping sound of object @key@ (no spaces), @gain@ x the SFX volume.
{-# INLINE workerLoopStart #-}
workerLoopStart :: AudioWorker -> String -> Float -> FilePath -> IO ()
workerLoopStart w key gain path = sendCmd w ("LOOP_START " ++ key ++ " " ++ show gain ++ " " ++ path)

-- | Change the gain of object @key@'s looping sound.
{-# INLINE workerLoopGain #-}
workerLoopGain :: AudioWorker -> String -> Float -> IO ()
workerLoopGain w key gain = sendCmd w ("LOOP_GAIN " ++ key ++ " " ++ show gain)

-- | Stop object @key@'s looping sound.
{-# INLINE workerLoopStop #-}
workerLoopStop :: AudioWorker -> String -> IO ()
workerLoopStop w key = sendCmd w ("LOOP_STOP " ++ key)

-- | Stop every looping object sound.
{-# INLINE workerLoopStopAll #-}
workerLoopStopAll :: AudioWorker -> IO ()
workerLoopStopAll w = sendCmd w "LOOP_STOPALL"

-- | Spawn count of the worker process (1 = the first). Changes whenever a respawn replaced the process, and with it
-- every looping sound the old one played.
{-# INLINE workerGeneration #-}
workerGeneration :: AudioWorker -> IO Int
workerGeneration w = readIORef (awGen w)

-- | Set music (parcel-stream) volume (0.0 = silent, 1.0 = full).
-- This is the stream's per-source gain, independent of master + SFX.
{-# INLINE workerSetVolume #-}
workerSetVolume :: AudioWorker -> Float -> IO ()
workerSetVolume w vol = sendCmd w ("VOLUME " ++ show vol)

-- | Set master volume — engine-wide gain over everything (music + SFX).
{-# INLINE workerSetMaster #-}
workerSetMaster :: AudioWorker -> Float -> IO ()
workerSetMaster w vol = sendCmd w ("MASTER " ++ show vol)

-- | Set sound-effects (one-shot world sounds) volume.
{-# INLINE workerSetSfx #-}
workerSetSfx :: AudioWorker -> Float -> IO ()
workerSetSfx w vol = sendCmd w ("SFX " ++ show vol)

-- | Update 3D audio listener position + direction.
{-# INLINE workerUpdateListener #-}
workerUpdateListener :: AudioWorker -> Float -> Float -> Float
                     -> Float -> Float -> Float -> IO ()
workerUpdateListener w x y z fx fy fz =
  sendCmd w $ unwords ["LISTENER", show x, show y, show z, show fx, show fy, show fz]

-- | Turn the On Air visualizer FFT on/off in the worker. The viewer calls this
-- when the panel opens/closes so the analyzer never computes idle.
{-# INLINE workerSetSpectrum #-}
workerSetSpectrum :: AudioWorker -> Bool -> IO ()
workerSetSpectrum w on = do
  -- Record the desired state FIRST so a respawn triggered by this very command
  -- (sendCmd -> ensureWorker) replays the correct value.
  writeIORef (awSpecEnabled w) on
  sendCmd w ("SPECTRUM " ++ if on then "1" else "0")

-- | Read the latest spectrum bands the worker has reported (empty until the
-- panel is opened + a stream plays). Cheap IORef read.
{-# INLINE workerGetSpectrum #-}
workerGetSpectrum :: AudioWorker -> IO [Float]
workerGetSpectrum w = readIORef (awSpectrum w)

-- | Take every ICY now-playing update the worker has reported since the last
-- call, oldest first, and clear the queue. Cheap: usually the empty list.
{-# INLINE workerDrainIcy #-}
workerDrainIcy :: AudioWorker -> IO [IcyUpdate]
workerDrainIcy w = atomicModifyIORef' (awIcy w) (\q -> ([], q))

-- | Kill the worker process immediately. Next sendCmd auto-respawns a fresh one.
-- Call this on TP to get a clean audio engine — identical to first startup.
{-# INLINE workerKill #-}
workerKill :: AudioWorker -> IO ()
workerKill w = do
  mProc <- readIORef (awProc w)
  case mProc of
    Nothing -> pure ()
    Just wp -> do
      hClose (wpStdin wp) `catch` ignoreErr
      terminateProcess (wpProcess wp) `catch` ignoreErr
      writeIORef (awProc w) Nothing
      -- Drop the On Air visualizer to the floor instead of leaving the pre-TP
      -- bands frozen on screen during the respawn + stream-reload window. The
      -- re-armed worker resumes emitting real bands once the new stream plays.
      writeIORef (awSpectrum w) (replicate 24 0)
      putStrLn "[AudioClient] Worker killed (will respawn fresh)"
      hFlush stdout
  where
    ignoreErr :: SomeException -> IO ()
    ignoreErr _ = pure ()

-- | Clean shutdown: send QUIT and wait for worker to exit.
{-# INLINE workerShutdown #-}
workerShutdown :: AudioWorker -> IO ()
workerShutdown w = do
  mProc <- readIORef (awProc w)
  case mProc of
    Nothing -> pure ()
    Just wp -> do
      (hPutStrLn (wpStdin wp) "QUIT" >> hFlush (wpStdin wp)) `catch` ignoreErr
      -- 2-second timeout — if worker doesn't exit, force-kill it
      exited <- timeout 2000000 (waitForProcess (wpProcess wp))
      case exited of
        Nothing -> do
          putStrLn "[AudioClient] Worker didn't exit in 2s, force-killing"
          hFlush stdout
          terminateProcess (wpProcess wp) `catch` ignoreErr
        Just _ -> pure ()
      hClose (wpStdin wp) `catch` ignoreErr
      writeIORef (awProc w) Nothing
  where
    ignoreErr :: SomeException -> IO ()
    ignoreErr _ = pure ()

-- | Check if the worker process is currently running.
{-# INLINE workerIsAlive #-}
workerIsAlive :: AudioWorker -> IO Bool
workerIsAlive w = do
  mProc <- readIORef (awProc w)
  case mProc of
    Just _  -> return True
    Nothing -> return False
