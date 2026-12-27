{-# LANGUAGE OverloadedStrings #-}
-- | Audio.SoundCache — Download, cache, and play SL sound assets.
--
-- Mirrors Viewer.TextureCache architecture: async HTTP download to disk,
-- then play through the audio worker process ('Audio.WorkerClient').
--
-- Three kinds of world sound (owner bug 2026-09-29, "world sounds don't play, only music"):
--
--   * one-shot SoundTrigger messages (llTriggerSound, collisions): 'triggerSound', played at
--     gain x distance attenuation from the listener;
--   * one-shot OBJECT sounds (llPlaySound: AttachedSound without the loop flag): events queued by the UDP
--     thread ('Audio.AttachedSoundQueue') and played by 'updateAttachedSounds' at the object's position;
--   * LOOPED object sounds (llLoopSound): state. 'updateAttachedSounds' diffs the scene's looped set against
--     what the worker plays (LOOP_START / LOOP_GAIN / LOOP_STOP), 4 times a second.
--
-- Listener = the camera, in region coordinates.
module Audio.SoundCache
  ( SoundCache
  , newSoundCache
  , triggerSound
  , playSoundLocal
  , preloadSound
  , soundCacheStats
  , soundAttenuation
    -- * Object sounds (attached one-shots + loops)
  , ActiveSounds
  , newActiveSounds
  , updateAttachedSounds
  , stopAllActiveSounds
  ) where

import qualified Viewer.DevRoot as DevRoot   -- [NAME-SCRUB] per-user folder names
import Viewer.LaunchManifest (maskUserPath)
import Control.Monad (when, unless, forM, forM_, forever)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.DeepSeq (NFData(..), force)
import Control.Exception (SomeException, try, evaluate, throwIO)
import Numeric.Natural (Natural)
import Data.IORef
import Data.List (sortBy, sort, intercalate)
import Numeric (showFFloat)
import Data.Maybe (catMaybes, isJust)
import Data.Ord (comparing, Down(..))
import System.IO (hFlush, stdout)
import System.Directory (doesFileExist, createDirectoryIfMissing)
import System.FilePath ((</>))
import System.Environment (lookupEnv)
import GHC.Clock (getMonotonicTime)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT

import LLCommon.UUID (LLUUID, uuidToString, isNull)
import Viewer.HttpThrottle (HttpThrottle, withHttpSlot)
import Audio.WorkerClient (AudioWorker, workerPlaySfx, workerLoopStart, workerLoopGain, workerLoopStop,
                           workerGeneration)
import Audio.AttachedSoundQueue (enableAttachedSoundQueue, drainAttachedOneShots)
import qualified Viewer.SafeFile as SF   -- [SAFEFILE] fetchSound's disk write off unsafe calls
import Audio.SoundFetchRetry (SoundTry(..), retrySoundFetch)
import Audio.SoundFile (maxSoundBytes, soundProblem)

-- | Cache entry states.
data SoundEntry
  = SEDownloading                    -- ^ HTTP request in flight
  | SEReady !FilePath                -- ^ On disk, ready to play
  | SEFailed !String                 -- ^ Download failed
  deriving (Show)

-- | Sound cache: tracks download state and plays sounds through the audio worker.
data SoundCache = SoundCache
  { scEntries    :: !(TVar (Map.Map LLUUID SoundEntry))
  , scManager    :: !HC.Manager
  , scDownloads  :: !(TVar Int)       -- ^ Active download count
  , scDiskCache  :: !FilePath         -- ^ Cache directory
  , scWorker     :: !AudioWorker      -- ^ Plays everything (PLAY_SFX / LOOP_*)
  , scListener   :: !(IORef (Float, Float, Float))
    -- ^ Listener (camera) in region coordinates, written every frame by 'updateAttachedSounds'.
    -- Read by 'triggerSound' on the UDP thread: a stale read at worst uses last frame's camera.
  , scPlayed     :: !(IORef Int)      -- ^ Total sounds played
  , scFailed     :: !(IORef Int)      -- ^ Total failures
  , scDownloaded :: !(IORef Int)      -- ^ Total downloads completed
  , scThrottle   :: !HttpThrottle     -- ^ Global HTTP connection limiter
  , scDispatch   :: !(Maybe Dispatch)
    -- ^ The frame's sound pass hands every worker command here; 'soundDispatcher' (its own thread) does the disk
    -- checks and the worker pipe writes, so no sound I/O runs on the render thread (sndF5 09-30: up to 1.76 ms on
    -- frames with several one-shots). Nothing = opted out (OPENGIRL_SOUND_DISPATCH=0): commands run inline.
  , scDispatchDrops :: !(IORef Int)    -- ^ ONE-SHOTS dropped because their queue was full (gate term: 0)
  , scLoopRetry  :: !(IORef [String])
    -- ^ Loop keys whose LOOP_START found no file yet (the dispatcher started the download): the next loop pass
    -- forgets them, so they are wanted, and started, again once the file is there.
  }

-- | One worker command from the frame's sound pass. Built and DEEP-forced on the render thread ('submitSound'),
-- so the dispatcher forces nothing the render thread built.
data SoundCmd
  = SCPlay      !String !LLUUID !Float          -- ^ one-shot: cap URL, sound, effective gain (0 = fetch only)
  | SCLoopStart !String !String !LLUUID !Float !Bool  -- ^ cap URL, object key, sound, gain, replaces another sound
  | SCLoopGain  !String !Float                  -- ^ object key, gain
  | SCLoopStop  !String                         -- ^ object key

instance NFData SoundCmd where
  rnf (SCPlay c s g)        = rnf c `seq` rnf s `seq` rnf g
  rnf (SCLoopStart c k s g r) = rnf c `seq` rnf k `seq` rnf s `seq` rnf g `seq` rnf r
  rnf (SCLoopGain k g)      = rnf k `seq` rnf g
  rnf (SCLoopStop k)        = rnf k

-- | The dispatcher's two queues. One-shots may be dropped when theirs is full (counted). Loop commands are NEVER
-- dropped (a lost LOOP_STOP would leave a loop playing for good): when their queue is full they wait, in order, in
-- a render-side pending list that every frame retries first (counted).
data Dispatch = Dispatch
  { dShots       :: !(TBQueue SoundCmd)
  , dLoops       :: !(TBQueue SoundCmd)
  , dPending     :: !(IORef [SoundCmd])  -- ^ loop commands not queued yet, NEWEST first
  , dLoopRetries :: !(IORef Int)         -- ^ loop commands that had to wait a frame (summed per attempt)
  }

-- | Far above a frame's worth of commands (at most 64 queued one-shots; at most 16 loops, 4 passes a second).
dispatchCap :: Natural
dispatchCap = 512

-- | Disk cache subdirectory from UUID (first hex char).
{-# INLINE uuidSubdir #-}
uuidSubdir :: LLUUID -> String
uuidSubdir uuid = [head (uuidToString uuid)]

-- | Full disk cache path for a sound UUID.
{-# INLINE diskPath #-}
diskPath :: SoundCache -> LLUUID -> FilePath
diskPath sc uuid =
  let uuidStr = uuidToString uuid
      subdir = uuidSubdir uuid
  in scDiskCache sc </> subdir </> (uuidStr ++ ".ogg")

-- | Platform-appropriate sound cache directory.
-- On Windows: %APPDATA%/opengirl/sounds
-- On Linux:   $HOME/.cache/opengirl/sounds
-- Fallback:   ./sounds_cache
soundCacheDir :: IO FilePath
soundCacheDir = do
  -- Try APPDATA first (Windows), then HOME/.cache (Linux)
  mAppData <- lookupEnv "APPDATA"
  case mAppData of
    Just appdata -> (</> "sounds") <$> DevRoot.roamingFolderIn appdata   -- [NAME-SCRUB] old folder when only it exists
    Nothing -> do
      mHome <- lookupEnv "HOME"
      case mHome of
        Just h  -> (</> "sounds") <$> DevRoot.roamingFolderIn (h </> ".cache")
        Nothing -> pure "sounds_cache"

-- | Create a new sound cache that plays through @worker@. Also opens the attached one-shot queue (it stays inert
-- when no sound cache exists: replay, OPENGIRL_AUDIO=0).
{-# INLINE newSoundCache #-}
newSoundCache :: HttpThrottle -> AudioWorker -> IO SoundCache
newSoundCache throttle worker = do
  mgr <- HC.newManager (TLS.tlsManagerSettings
    { HC.managerConnCount = 16
    , HC.managerResponseTimeout = HC.responseTimeoutMicro (15 * 1000000)
    })
  entries <- newTVarIO Map.empty
  downloads <- newTVarIO 0
  listener <- newIORef (128, 128, 0)
  played <- newIORef 0
  failed <- newIORef 0
  downloaded <- newIORef 0
  cacheDir <- soundCacheDir
  createDirectoryIfMissing True cacheDir
  mapM_ (\c -> createDirectoryIfMissing True (cacheDir </> [c]))
    (['0'..'9'] ++ ['a'..'f'])
  -- Default ON; OPENGIRL_SOUND_DISPATCH=0 opts out (the pass then runs its commands inline, as before).
  optOut <- (`elem` map Just ["0", "false", "False", "FALSE", "off"]) <$> lookupEnv "OPENGIRL_SOUND_DISPATCH"
  dispatch <- if optOut then pure Nothing
              else fmap Just $ Dispatch <$> newTBQueueIO dispatchCap <*> newTBQueueIO dispatchCap
                                        <*> newIORef [] <*> newIORef 0
  drops <- newIORef 0
  retry <- newIORef []
  enableAttachedSoundQueue
  putStrLn $ "[SND] Disk cache: " ++ maskUserPath cacheDir ++ " dispatch=" ++ (if optOut then "off (OPENGIRL_SOUND_DISPATCH=0)" else "on")
  hFlush stdout
  let sc = SoundCache entries mgr downloads cacheDir worker listener played failed downloaded throttle
                      dispatch drops retry
  mapM_ (\d -> forkIO (soundDispatcher sc d)) dispatch
  pure sc

-- | Render thread, FREE (POD in): hand one command to the dispatcher. It is deep-forced HERE and never blocks.
-- A one-shot is dropped (and counted, 'scDispatchDrops') when its queue is full; a loop command never is: it joins
-- the pending list behind any earlier loop command still waiting, and 'flushLoopCmds' queues them in order.
submitSound :: SoundCache -> SoundCmd -> IO ()
submitSound sc cmd0 = do
  cmd <- evaluate (force cmd0)
  case scDispatch sc of
    Nothing -> runSoundCmd sc cmd
    Just d -> case cmd of
      SCPlay{} -> do
        ok <- atomically $ do
          full <- isFullTBQueue (dShots d)
          if full then pure False else writeTBQueue (dShots d) cmd >> pure True
        unless ok $ atomicModifyIORef' (scDispatchDrops sc) (\n -> (n + 1, ()))
      _ -> modifyIORef' (dPending d) (cmd :) >> flushLoopCmds d

-- | Render thread: queue the waiting loop commands, oldest first, as far as their queue has room; what does not fit
-- waits for the next frame (counted in 'dLoopRetries'). One IORef read when nothing waits.
flushLoopCmds :: Dispatch -> IO ()
flushLoopCmds d = do
  pending <- readIORef (dPending d)
  unless (null pending) $ do
    let push [] = pure []
        push (c : cs) = do
          full <- isFullTBQueue (dLoops d)
          if full then pure (c : cs) else writeTBQueue (dLoops d) c >> push cs
    rest <- atomically (push (reverse pending))
    writeIORef (dPending d) (reverse rest)
    unless (null rest) $ atomicModifyIORef' (dLoopRetries d) (\n -> (n + length rest, ()))

-- | The sound dispatch thread, PIN_SOLE_FORCER(sound-dispatch): the only thread that runs the pass's worker
-- commands, so a slow disk or a full worker pipe stalls this thread, never the render thread. 'playOrFetch' already
-- ran off the render thread for world triggers (the UDP thread), so its state is shared the same way as before.
-- Loop commands go first; one failing command costs only itself.
soundDispatcher :: SoundCache -> Dispatch -> IO ()
soundDispatcher sc d = forever $ do
  cmd <- atomically (readTBQueue (dLoops d) `orElse` readTBQueue (dShots d))
  r <- try (runSoundCmd sc cmd) :: IO (Either SomeException ())
  case r of
    Left e  -> putStrLn ("[SND] sound dispatch failed: " ++ take 160 (show e)) >> hFlush stdout
    Right _ -> pure ()

-- | Run one command: the disk checks and the worker writes.
runSoundCmd :: SoundCache -> SoundCmd -> IO ()
runSoundCmd sc cmd = case cmd of
  SCPlay capUrl sid g -> playOrFetch sc capUrl sid g
  SCLoopGain key g -> workerLoopGain w key g
  SCLoopStop key -> do
    workerLoopStop w key
    -- witness: the stop really went to the worker (every started loop must get one, or die with its worker at a TP)
    putStrLn ("[SNDLOOP] stopped obj=" ++ take 8 key) >> hFlush stdout
  SCLoopStart capUrl key sid g replacing -> do
    let path = diskPath sc sid
    onDisk <- doesFileExist path
    if onDisk
      then do
        workerLoopStart w key g path   -- replaces a different sound on the same object
        -- witness: the ACTUAL start (the pass logs the request); once per start, so unbounded is fine
        putStrLn ("[SNDLOOP] started obj=" ++ take 8 key ++ " snd=" ++ take 8 (uuidToString sid)) >> hFlush stdout
      else do
        -- Not downloaded yet: a different sound looping on this object stops now rather than playing on under the
        -- new one; fetch (no play), and tell the next loop pass to want this loop again.
        when replacing $ workerLoopStop w key
        playOrFetch sc capUrl sid 0
        atomicModifyIORef' (scLoopRetry sc) (\ks -> (key : ks, ()))
  where w = scWorker sc

-- | Distance attenuation (0..1) of a world sound heard @d@ metres away: full volume within 'soundRefDist', then
-- inverse distance (refDist / d, the common "inverse distance clamped" model), silent beyond 'soundMaxDist'.
{-# INLINE soundAttenuation #-}
soundAttenuation :: Float -> Float
soundAttenuation d
  | d <= soundRefDist = 1
  | d > soundMaxDist  = 0
  | otherwise         = soundRefDist / d

soundRefDist, soundMaxDist :: Float
soundRefDist = 3
soundMaxDist = 100

-- | Below this effective gain a sound is not played at all.
minAudibleGain :: Float
minAudibleGain = 0.01

{-# INLINE dist3 #-}
dist3 :: (Float, Float, Float) -> (Float, Float, Float) -> Float
dist3 (ax, ay, az) (bx, by, bz) = let dx = ax - bx; dy = ay - by; dz = az - bz in sqrt (dx*dx + dy*dy + dz*dz)

-- | Trigger a sound at a region position with gain (SoundTrigger).
-- Played at gain x distance attenuation from the listener. If the sound is not on disk yet, it is downloaded and
-- played when ready. Gain 0 = preload only (no playback).
{-# INLINE triggerSound #-}
triggerSound :: SoundCache -> String -> LLUUID -> Float -> Float -> Float -> Float -> IO ()
triggerSound sc capUrl soundId posX posY posZ gain
  | isNull soundId = pure ()
  | gain <= 0 = playOrFetch sc capUrl soundId 0
  | otherwise = do
      lis <- readIORef (scListener sc)
      let g = gain * soundAttenuation (dist3 lis (posX, posY, posZ))
      -- Out of earshot: still fetch it, so the next nearby play of the same sound starts at once.
      playOrFetch sc capUrl soundId (if g >= minAudibleGain then g else 0)

-- | Play a sound for us only, at full gain with no distance (the inventory item menu's Play,
-- lane-OUTFIT A1). Fetched first if it is not on disk yet, then played on arrival. The log line
-- says which case ran: playOrFetch plays nothing for a sound already downloading or failed.
playSoundLocal :: SoundCache -> String -> LLUUID -> IO ()
playSoundLocal sc capUrl soundId
  | isNull soundId = pure ()
  | otherwise = do
      onDisk <- doesFileExist (diskPath sc soundId)
      entry <- atomically (Map.lookup soundId <$> readTVar (scEntries sc))
      let what | onDisk = "playing"
               | otherwise = case entry of
                   Nothing -> "fetching, plays on arrival"
                   Just SEDownloading -> "already downloading: not played"
                   Just (SEFailed _) -> "its download failed earlier: not played"
                   Just (SEReady _) -> "playing"
      putStrLn ("[SND] Local: " ++ take 8 (uuidToString soundId) ++ " " ++ what)
      hFlush stdout
      playOrFetch sc capUrl soundId 1

-- | Play @soundId@ at effective gain @g@ now if it is on disk; otherwise start the download and play it on arrival.
-- @g@ = 0 only fetches.
playOrFetch :: SoundCache -> String -> LLUUID -> Float -> IO ()
playOrFetch sc capUrl soundId g = do
  let path = diskPath sc soundId
  onDisk <- doesFileExist path
  if onDisk
    then when (g > 0) $ do
      workerPlaySfx (scWorker sc) g path
      atomicModifyIORef' (scPlayed sc) (\n -> (n + 1, ()))  -- B2: atomic counter (forkIO worker)
    else do
      -- Check if already downloading
      entry <- atomically $ do
        e <- readTVar (scEntries sc)
        pure (Map.lookup soundId e)
      case entry of
        Just _ -> pure ()  -- already downloading or failed
        Nothing -> startDownload sc capUrl soundId g

-- | Preload a sound (download to disk cache without playing).
{-# INLINE preloadSound #-}
preloadSound :: SoundCache -> String -> LLUUID -> IO ()
preloadSound sc capUrl soundId = triggerSound sc capUrl soundId 0 0 0 0

-- | Start async download of a sound asset.
startDownload :: SoundCache -> String -> LLUUID -> Float -> IO ()
startDownload sc capUrl soundId gain = do
  active <- atomically $ do
    d <- readTVar (scDownloads sc)
    if d >= 16  -- max concurrent sound downloads
      then pure d
      else do
        modifyTVar' (scDownloads sc) (+1)
        modifyTVar' (scEntries sc) (Map.insert soundId SEDownloading)
        pure d
  when (active < 16) $ do
    _ <- forkIO $ do
      result <- try (fetchSound sc capUrl soundId) :: IO (Either SomeException ())
      atomically $ modifyTVar' (scDownloads sc) (subtract 1)
      case result of
        Left e -> do
          atomically $ modifyTVar' (scEntries sc) (Map.insert soundId (SEFailed (show e)))
          atomicModifyIORef' (scFailed sc) (\n -> (n + 1, ()))  -- B2: atomic counter (forkIO worker)
        Right () -> do
          let path = diskPath sc soundId
          atomically $ modifyTVar' (scEntries sc) (Map.insert soundId (SEReady path))
          atomicModifyIORef' (scDownloaded sc) (\n -> (n + 1, ()))  -- B2: atomic counter (forkIO worker)
          -- Play the sound now if gain > 0
          when (gain > 0) $ do
            workerPlaySfx (scWorker sc) gain path
            atomicModifyIORef' (scPlayed sc) (\n -> (n + 1, ()))  -- B2: atomic counter (forkIO worker)
    pure ()

-- | Fetch a sound asset from the CDN and write to disk cache.
fetchSound :: SoundCache -> String -> LLUUID -> IO ()
fetchSound sc capUrl soundId = do
  let url = capUrl ++ "/?sound_id=" ++ uuidToString soundId
  req <- HC.parseRequest url
  bodyRef <- newIORef Nothing
  -- Duet 138: the sound_id GET runs through retrySoundFetch (Audio.SoundFetchRetry).
  let oneTry _ = do
        r <- tryHttp (getSound sc req)
        case r of
          Left e -> case e of
            HC.HttpExceptionRequest _ _ -> pure (SoundTransport (show e))
            _ -> throwIO e
          Right resp -> do
            let st = HT.statusCode (HC.responseStatus resp)
            when (st == 200) $ writeIORef bodyRef (Just (HC.responseBody resp))
            pure (SoundHttp st)
  final <- retrySoundFetch (\secs -> threadDelay (round (secs * 1000000))) oneTry
  status <- case final of
    SoundTransport msg -> ioError (userError ("[SND] Download failed: " ++ msg
                                              ++ " for " ++ uuidToString soundId))
    SoundHttp st -> pure st
  if status == 200
    then do
      body <- maybe (fail "SoundCache.fetchSound: 200 with no body") pure =<< readIORef bodyRef
      keepSound sc soundId body
    else do
      -- Try alternative URL format
      let url2 = capUrl ++ "/?asset_id=" ++ uuidToString soundId
      req2 <- HC.parseRequest url2
      resp2 <- getSound sc req2
      let status2 = HT.statusCode (HC.responseStatus resp2)
      if status2 == 200
        then keepSound sc soundId (HC.responseBody resp2)
        else error $ "[SND] Download failed: HTTP " ++ show status ++ "/" ++ show status2
                      ++ " for " ++ uuidToString soundId

-- | One GET. The body is read to one byte past the size limit at most, so 'soundProblem' sees that it is too large.
getSound :: SoundCache -> HC.Request -> IO (HC.Response BL.ByteString)
getSound sc req = withHttpSlot (scThrottle sc) fetch req (scManager sc)
  where
    -- The manager it is handed, not 'scManager': that one tells the stall watch about every read.
    fetch rq mgr = HC.withResponse rq mgr $ \resp -> do
      body <- HC.brReadSome (HC.responseBody resp) (maxSoundBytes + 1)
      pure (body <$ resp)

-- | Write a downloaded body to the cache if it is a sound; otherwise the download counts as failed.
keepSound :: SoundCache -> LLUUID -> BL.ByteString -> IO ()
keepSound sc soundId body = case soundProblem (BL.toStrict body) of
  Just why -> do
    putStrLn ("[SND] " ++ take 8 (uuidToString soundId) ++ " not kept: " ++ why)
    ioError (userError ("[SND] not kept: " ++ why ++ ", " ++ uuidToString soundId))
  -- [DISKCAP] NOT gated by the free-disk guard on purpose: this file IS the playback medium (the
  -- worker plays SEReady's path), so a refused write would silence the sound, for a KB-class file.
  Nothing -> SF.writeLazy "SoundCache.fetchSound" (diskPath sc soundId) body

-- | 'try' for http-client's own exceptions only; anything else still escapes.
tryHttp :: IO a -> IO (Either HC.HttpException a)
tryHttp = try

-- | Return cache stats: (downloaded, played, failed, active downloads).
{-# INLINE soundCacheStats #-}
soundCacheStats :: SoundCache -> IO (Int, Int, Int, Int)
soundCacheStats sc = do
  dl <- readIORef (scDownloaded sc)
  pl <- readIORef (scPlayed sc)
  fl <- readIORef (scFailed sc)
  active <- atomically $ readTVar (scDownloads sc)
  pure (dl, pl, fl, active)

-- ── Object sounds ────────────────────────────────────────────────────

-- | The looping object sounds the worker is playing, as the viewer last told it.
data ActiveSounds = ActiveSounds
  { asLoopsRef :: !(IORef (Map.Map LLUUID (LLUUID, Float)))  -- ^ object -> (sound, gain last sent)
  , asGenRef   :: !(IORef Int)                               -- ^ worker generation those loops were started on
  , asNextRef  :: !(IORef Double)                            -- ^ monotonic time of the next loop pass
  , asCostRef  :: !(IORef (Int, Double, Double, Int, Int))
    -- ^ [SNDPASS] cost witness since its last line: (passes, total s, max s, loop passes, object one-shots)
  , asIdxRef   :: !(IORef (Int, Int, Int))
    -- ^ [SNDPASS] loop-index witness since its last line: (index size at the last loop pass, max index size,
    -- nearby objects at the last loop pass). A loop pass looks up exactly the index entries; it iterates no scene.
  , asLoopWit  :: !(IORef LoopWitness)
    -- ^ Loop witness (log lines only, no behaviour): what the loop passes found in range, wanted, started, stopped.
  }

-- | Loop witness since the last [SNDPASS] line, plus the [SNDLOOP] line budget and the last census.
data LoopWitness = LoopWitness
  { lwInRange  :: !Int      -- ^ max loops within their cutoff radius in one pass
  , lwDesired  :: !Int      -- ^ max loops wanted (in range, audible, top 'maxLoops') in one pass
  , lwStarts   :: !Int      -- ^ LOOP_START commands sent
  , lwStops    :: !Int      -- ^ LOOP_STOP commands sent
  , lwNearest  :: !Float    -- ^ nearest resolved loop source, metres from the listener (1e9 = none)
  , lwEvents   :: !Int      -- ^ [SNDLOOP] event lines so far (bounded)
  , lwCensus   :: ![LLUUID] -- ^ the resolved loop set at the last census line
  , lwCensusAt :: !Double   -- ^ monotonic time of the last census line
  }

emptyLoopWitness :: LoopWitness
emptyLoopWitness = LoopWitness 0 0 0 0 1e9 0 [] 0

-- | Create an empty set of object sounds.
{-# INLINE newActiveSounds #-}
newActiveSounds :: IO ActiveSounds
newActiveSounds = ActiveSounds <$> newIORef Map.empty <*> newIORef 0 <*> newIORef 0 <*> newIORef (0, 0, 0, 0, 0)
                               <*> newIORef (0, 0, 0) <*> newIORef emptyLoopWitness

-- | At most this many object loops play at once (the loudest win).
maxLoops :: Int
maxLoops = 16

-- | Default cutoff radius of an object loop that carries no radius of its own.
defaultLoopRadius :: Float
defaultLoopRadius = 20

-- | The frame's sound pass (render thread; PIN_RENDER). Every frame: refresh the listener, and play the queued
-- one-shot object sounds (one IORef read when there are none). Four times a second: diff the looped set.
--
-- @resolveLoops@ = the LOOPED sounds, from the loop index ('Audio.LoopSoundIndex'), never a scene scan: (index
-- size, nearby object count, [(object, sound, world x y z in region coordinates, gain, radius)]). Called only on a
-- loop pass. @resolveOneShots@ maps object ids to world positions (one UUID-index lookup per queued one-shot;
-- called only when one-shots are queued). Objects it cannot place are not played: the object is outside the scene
-- we hold, and a sound with no position cannot be attenuated.
{-# INLINE updateAttachedSounds #-}
updateAttachedSounds :: SoundCache -> String -> ActiveSounds -> Bool -> (Float, Float, Float)
                     -> IO (Int, Int, [(LLUUID, LLUUID, Float, Float, Float, Float, Float)])
                     -> ([LLUUID] -> IO (Map.Map LLUUID (Float, Float, Float)))
                     -> IO ()
updateAttachedSounds sc capUrl act muted listener resolveLoops resolveOneShots = do
  t0 <- getMonotonicTime
  writeIORef (scListener sc) listener
  mapM_ flushLoopCmds (scDispatch sc)   -- loop commands that waited for queue room go first, in order
  shots <- drainAttachedOneShots
  unless (null shots || muted) $ do
    posOf <- resolveOneShots [ o | (o, _, _) <- shots ]
    -- Resolved here (this frame's positions), played by the sound dispatcher ('submitSound': deep-forced, bounded).
    forM_ shots $ \(obj, sid, gain) -> case Map.lookup obj posOf of
      Just p  -> let g = gain * soundAttenuation (dist3 listener p)
                 in submitSound sc (SCPlay capUrl sid (if g >= minAudibleGain then g else 0))
      Nothing -> pure ()
  next <- readIORef (asNextRef act)
  let loopDue = t0 >= next
  when loopDue $ do
    writeIORef (asNextRef act) (t0 + 0.25)
    (idxN, nearN, loopObjs) <- resolveLoops
    (_, idxMax, _) <- readIORef (asIdxRef act)
    -- Forced before they are stored: an unforced size would keep the frame's scene snapshot alive in this IORef.
    let idxMax' = max idxMax idxN
    idxN `seq` nearN `seq` idxMax' `seq` writeIORef (asIdxRef act) (idxN, idxMax', nearN)
    loopPass sc capUrl act muted listener loopObjs
  -- [SNDPASS] cost witness (unconditional, one line per 600 passes): what this pass costs the render thread.
  -- The sound cache does not exist under replay, so this is a LIVE-only measure; replay legs never run it.
  t1 <- getMonotonicTime
  let dt = t1 - t0
  (n, tot, mx, lp, os) <- readIORef (asCostRef act)
  let n' = n + 1; tot' = tot + dt; mx' = max mx dt
      lp' = lp + (if loopDue then 1 else 0); os' = os + length shots
  if n' < 600
    then n' `seq` tot' `seq` mx' `seq` lp' `seq` os' `seq` writeIORef (asCostRef act) (n', tot', mx', lp', os')
    else do
      loops <- Map.size <$> readIORef (asLoopsRef act)
      (idxN, idxMax, nearN) <- readIORef (asIdxRef act)
      lw <- readIORef (asLoopWit act)
      (dl, sent, dlFail, _) <- soundCacheStats sc
      drops <- readIORef (scDispatchDrops sc)
      (loopRetries, loopPending) <- case scDispatch sc of
        Nothing -> pure (0, 0)
        Just d  -> (,) <$> readIORef (dLoopRetries d) <*> (length <$> readIORef (dPending d))
      putStrLn $ "[SNDPASS] passes=" ++ show n' ++ " totalUs=" ++ show (round (tot' * 1e6) :: Int)
              ++ " meanUs=" ++ show (round (tot' * 1e6 / fromIntegral n') :: Int)
              ++ " maxUs=" ++ show (round (mx' * 1e6) :: Int) ++ " loopPasses=" ++ show lp'
              ++ " objOneShots=" ++ show os' ++ " activeLoops=" ++ show loops
              ++ " loopIdx=" ++ show idxN ++ " loopIdxMax=" ++ show idxMax ++ " nearby=" ++ show nearN
              ++ " sceneScanned=0"
              ++ " loopInRange=" ++ show (lwInRange lw) ++ " loopDesired=" ++ show (lwDesired lw)
              ++ " loopStarts=" ++ show (lwStarts lw) ++ " loopStops=" ++ show (lwStops lw)
              ++ " nearestLoopM=" ++ (if lwNearest lw >= 1e9 then "none" else showFFloat (Just 1) (lwNearest lw) "")
              -- session totals (the worker's own play lines are bounded and restart with each respawned worker)
              ++ " sfxSentTotal=" ++ show sent ++ " dlOkTotal=" ++ show dl ++ " dlFailedTotal=" ++ show dlFail
              ++ " dispatch=" ++ (if isJust (scDispatch sc) then "on" else "off") ++ " dispatchDropsTotal=" ++ show drops
              -- loop commands are never dropped (no code path drops one): they wait and retry, counted here
              ++ " loopCmdDrops=0 loopCmdRetriesTotal=" ++ show (loopRetries :: Int) ++ " loopCmdPending=" ++ show (loopPending :: Int)
      hFlush stdout
      writeIORef (asCostRef act) (0, 0, 0, 0, 0)
      writeIORef (asIdxRef act) (idxN, 0, nearN)
      writeIORef (asLoopWit act) lw { lwInRange = 0, lwDesired = 0, lwStarts = 0, lwStops = 0, lwNearest = 1e9 }

-- | One loop pass: start what should play, re-gain what moved, stop what left (or everything, when muted).
loopPass :: SoundCache -> String -> ActiveSounds -> Bool -> (Float, Float, Float)
         -> [(LLUUID, LLUUID, Float, Float, Float, Float, Float)] -> IO ()
loopPass sc capUrl act muted listener loopObjs = do
  let w = scWorker sc
  -- A respawned worker (TP kill, crash) plays nothing: forget what the old one played, start it all again.
  gen <- workerGeneration w
  genWas <- readIORef (asGenRef act)
  when (gen /= genWas) $ do
    writeIORef (asGenRef act) gen
    writeIORef (asLoopsRef act) Map.empty
  -- Loops whose start found no file yet (the dispatcher began the download): forget them, so they are wanted again.
  retry <- atomicModifyIORef' (scLoopRetry sc) (\ks -> ([], ks))
  unless (null retry) $ modifyIORef' (asLoopsRef act) (Map.filterWithKey (\k _ -> uuidToString k `notElem` retry))
  active <- readIORef (asLoopsRef act)
  let cands = [ (oid, sid, (x, y, z), d, cutoff, gain * soundAttenuation d)
              | (oid, sid, x, y, z, gain, radius) <- loopObjs
              , not (isNull sid)
              , let d = dist3 listener (x, y, z)
                    cutoff = if radius > 0 then radius else defaultLoopRadius ]
      desired
        | muted = Map.empty
        | otherwise = Map.fromList $ take maxLoops $ sortBy (comparing (Down . snd . snd))
            [ (oid, (sid, g)) | (oid, sid, _, d, cutoff, g) <- cands, d <= cutoff, g >= minAudibleGain ]
      candInfo = Map.fromList [ (oid, (d, cutoff, g)) | (oid, _, _, d, cutoff, g) <- cands ]
      ev kind oid sid extra = loopEvent act $ "[SNDLOOP] " ++ kind ++ " obj=" ++ take 8 (uuidToString oid)
                                ++ " snd=" ++ take 8 (uuidToString sid) ++ extra
      at oid = case Map.lookup oid candInfo of
        Just (d, cutoff, g) -> " d=" ++ showFFloat (Just 1) d "" ++ " r=" ++ showFFloat (Just 1) cutoff ""
                               ++ " g=" ++ showFFloat (Just 2) g ""
        Nothing -> ""
  -- Every worker command goes through the sound dispatcher ('submitSound'): no disk check, no pipe write here.
  forM_ (Map.toList (Map.difference active desired)) $ \(oid, (sid, _)) -> do
    submitSound sc (SCLoopStop (uuidToString oid))
    -- why it left: muted, still resolved but out of range / inaudible / over maxLoops, or gone from the index
    ev "stop" oid sid (" reason=" ++ (if muted then "muted" else if Map.member oid candInfo then "range" else "gone")
                       ++ at oid)
    modifyIORef' (asLoopWit act) (\lw -> lw { lwStops = lwStops lw + 1 })
  kept <- forM (Map.toList desired) $ \(oid, (sid, g)) -> case Map.lookup oid active of
    Just (sid', g') | sid' == sid ->
      if abs (g - g') > 0.03
        then submitSound sc (SCLoopGain (uuidToString oid) g) >> pure (Just (oid, (sid, g)))
        else pure (Just (oid, (sid, g')))
    old -> do
      -- The dispatcher checks the disk: on disk it starts the loop ("[SNDLOOP] started"); not yet, it fetches and
      -- lists the key in scLoopRetry, and the next pass forgets the loop so it is wanted again.
      submitSound sc (SCLoopStart capUrl (uuidToString oid) sid g (isJust old))
      ev "start" oid sid (at oid)
      modifyIORef' (asLoopWit act) (\lw -> lw { lwStarts = lwStarts lw + 1 })
      pure (Just (oid, (sid, g)))
  writeIORef (asLoopsRef act) (Map.fromList (catMaybes kept))
  -- Witness (log lines only): per-pass maxima for [SNDPASS], and a census of the resolved loop sources (position,
  -- cutoff radius, distance) whenever that set changes, at most every 5 s, so a leg can stand inside one's range.
  let inRange = length [ () | (_, _, _, d, cutoff, _) <- cands, d <= cutoff ]
      nearest = minimum (1e9 : [ d | (_, _, _, d, _, _) <- cands ])
  modifyIORef' (asLoopWit act) $ \lw ->
    lw { lwInRange = max (lwInRange lw) inRange, lwDesired = max (lwDesired lw) (Map.size desired)
       , lwNearest = min (lwNearest lw) nearest }
  now <- getMonotonicTime
  lw <- readIORef (asLoopWit act)
  let ids = sort [ oid | (oid, _, _, _, _, _) <- cands ]
  when (ids /= lwCensus lw && now - lwCensusAt lw >= 5) $ do
    writeIORef (asLoopWit act) lw { lwCensus = ids, lwCensusAt = now }
    let sorted = take 12 (sortBy (comparing (\(_, _, _, d, _, _) -> d)) cands)
        one (oid, sid, (x, y, z), d, cutoff, _) =
          take 8 (uuidToString oid) ++ "/" ++ take 8 (uuidToString sid) ++ "@(" ++ intercalate "," (map f1 [x, y, z])
          ++ ") r=" ++ f1 cutoff ++ " d=" ++ f1 d
        f1 v = showFFloat (Just 1) v ""
    putStrLn $ "[SNDLOOP] census resolved=" ++ show (length cands) ++ " inRange=" ++ show inRange
            ++ " listener=(" ++ (let (lx, ly, lz) = listener in intercalate "," (map f1 [lx, ly, lz])) ++ "): "
            ++ intercalate "; " (map one sorted)
    hFlush stdout

-- | One [SNDLOOP] event line, bounded (the first 200, then every 100th) so a loop flapping at its range edge
-- cannot flood the log.
loopEvent :: ActiveSounds -> String -> IO ()
loopEvent act line = do
  n <- atomicModifyIORef' (asLoopWit act) (\lw -> let k = lwEvents lw + 1 in (lw { lwEvents = k }, k))
  when (n <= 200 || n `mod` 100 == 0) $ putStrLn (line ++ " #" ++ show n) >> hFlush stdout

-- | Forget every looping object sound. For a TP (the worker was just killed, so its loops are gone) and shutdown.
-- Sends nothing: a command would respawn the worker in the middle of the teleport.
{-# INLINE stopAllActiveSounds #-}
stopAllActiveSounds :: ActiveSounds -> IO ()
stopAllActiveSounds act = do
  n <- Map.size <$> readIORef (asLoopsRef act)
  when (n > 0) $ loopEvent act ("[SNDLOOP] stop-all n=" ++ show n ++ " reason=tp-or-shutdown (worker loops end with it)")
  writeIORef (asLoopsRef act) Map.empty
  writeIORef (asNextRef act) 0
