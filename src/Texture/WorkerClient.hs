{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Texture.WorkerClient — Viewer-side interface to the texture worker process.
--
-- Spawns @opengirl.exe --texture-worker@ as a child process and communicates
-- via stdin/stdout pipes. The worker owns HTTP + OpenJPEG in a separate GC heap.
-- RGBA pixels come back via temp files for GPU upload on the main thread.
--
-- Auto-respawn: if the worker dies, the next requestTextures call spawns a fresh one.
-- Capability URLs must be re-sent after respawn.
module Texture.WorkerClient
  ( TextureWorker
  , spawnTextureWorker
  , texWorkerRequestTextures
  , texWorkerRequestBakedTextures
  , texWorkerSetCaps
  , texWorkerClear
  , texWorkerKill
  , texWorkerShutdown
  , texWorkerStats
  , texWorkerLookupDimensions
    -- * Compatibility aliases (drop-in replacement for Viewer.TextureCache)
  , TextureCache
  , newTextureCache
  , setFallbackCap
  , setTextureCacheDistMap
  , requestTextures
  , requestBakedTextures
  , textureCacheStats
  , lookupTextureDimensions
  , clearTextureCache
  ) where

import Audio.Icy (workerLine)
import Viewer.LaunchManifest (maskUserPath)
import Viewer.ReplayProcess (CreateProcess(..), StdStream(..), ProcessHandle,
                       proc, shell, createProcess, waitForProcess,
                       terminateProcess, getProcessExitCode)
import System.IO (Handle, hSetBuffering, BufferMode(..), hPutStr, hPutStrLn,
                  hFlush, stdout, hGetLine, hClose, withBinaryFile,
                  IOMode(..), hGetBuf, openFile)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (SomeException, catch, try)
import Data.IORef
import Data.Word (Word8)
import Control.Monad (when, unless, forM_)
import System.Timeout (timeout)
import System.Environment (getExecutablePath, getEnvironment)
import System.Directory (removeFile, doesFileExist, getTemporaryDirectory,
                         createDirectoryIfMissing, listDirectory, copyFile)
import System.FilePath ((</>), takeExtension, takeDirectory)
import Foreign (Ptr, mallocBytes, castPtr, free)
import Foreign.C.Types (CFloat)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import LLCommon.UUID (LLUUID, uuidToString, uuidFromString, uuidBytes, isNull)
import Renderer.FFI (rendererQueueTextureUpload)
import Viewer.HttpThrottle (HttpThrottle)

-- | Cache entry states (main process side).
data TexEntry
  = TERequested   -- ^ Sent to worker, awaiting result
  | TEUploaded    -- ^ RGBA received and queued for GPU
  | TEFailed !String
  deriving (Show)

-- | Handle to the texture worker.
data TextureWorker = TextureWorker
  { twProc       :: !(IORef (Maybe WorkerProc))
  , twExePath    :: !FilePath
  , twSpawnLock  :: !(MVar ())
  , twEntries    :: !(TVar (Map.Map LLUUID TexEntry))
  , twDimensions :: !(TVar (Map.Map LLUUID (Int, Int)))
  , twDecoded    :: !(IORef Int)
  , twFailed     :: !(IORef Int)
  , twGeneration :: !(IORef Int)
  , twGetTexCap  :: !(IORef String)
  , twAppearUrl  :: !(IORef String)
  , twFallbackCap :: !(IORef String)
  , twAvatarUuid :: !(IORef String)
  }

data WorkerProc = WorkerProc
  { wpStdin   :: !Handle
  , wpStdout  :: !Handle
  , wpProcess :: !ProcessHandle
  }

-- | Spawn the texture worker process.
{-# INLINE spawnTextureWorker #-}
spawnTextureWorker :: IO (Maybe TextureWorker)
spawnTextureWorker = do
  exePath <- getExecutablePath
  let exeDir = takeDirectory exePath
      -- texture-worker.exe lives alongside opengirl.exe (copied by build step)
      -- or in the sibling cabal build directory
      workerSameDir = exeDir </> "texture-worker.exe"
      -- cabal layout: .../x/opengirl/build/opengirl/ → .../x/texture-worker/build/texture-worker/
      xDir = takeDirectory (takeDirectory (takeDirectory exeDir))
      workerCabalDir = xDir </> "texture-worker" </> "build" </> "texture-worker" </> "texture-worker.exe"
  sameExists <- doesFileExist workerSameDir
  -- If not alongside opengirl, copy from cabal build dir (shares same DLL search path)
  workerExe <- if sameExists
    then return workerSameDir
    else do
      cabalExists <- doesFileExist workerCabalDir
      if cabalExists
        then do
          copyFile workerCabalDir workerSameDir
          putStrLn $ "[TexClient] Copied texture-worker.exe to " ++ maskUserPath workerSameDir
          hFlush stdout
          return workerSameDir
        else do
          putStrLn $ "[TexClient] texture-worker.exe not found at " ++ maskUserPath workerSameDir ++ " or " ++ maskUserPath workerCabalDir
          hFlush stdout
          return workerSameDir  -- will fail at createProcess
  entries <- newTVarIO Map.empty
  dims <- newTVarIO Map.empty
  decoded <- newIORef 0
  failed <- newIORef 0
  gen <- newIORef 0
  cap <- newIORef ""
  appear <- newIORef ""
  fallback <- newIORef ""
  avatarU <- newIORef ""
  lock <- newMVar ()
  ref <- newIORef Nothing

  -- Clean up any leftover temp files from previous crashes
  cleanupTempDir

  let tw = TextureWorker ref workerExe lock entries dims decoded failed gen cap appear fallback avatarU
  mProc <- doSpawn workerExe
  case mProc of
    Nothing -> return (Just tw)  -- Worker failed but tw is still usable (will retry)
    Just wp -> do
      writeIORef ref (Just wp)
      startReaderThread tw wp
      monitorWorker tw wp
      return (Just tw)

-- | Clean up leftover .rgba files from previous crashes.
cleanupTempDir :: IO ()
cleanupTempDir = do
  sysTmp <- getTemporaryDirectory
  let tmpDir = sysTmp </> "opengirl-tex"
  createDirectoryIfMissing True tmpDir
  files <- listDirectory tmpDir `catch` (\(_ :: SomeException) -> pure [])
  forM_ files $ \f ->
    when (takeExtension f == ".rgba" || takeExtension f == ".tmp") $
      removeFile (tmpDir </> f) `catch` (\(_ :: SomeException) -> pure ())

-- | Spawn the OS process, wait for READY handshake.
doSpawn :: FilePath -> IO (Maybe WorkerProc)
doSpawn exePath = go `catch` spawnErr
  where
    go = do
      putStrLn $ "[TexClient] Spawning worker: " ++ maskUserPath exePath
      hFlush stdout
      -- Use cabal exec to set up GHC library search paths for the child process.
      -- Direct createProcess fails because the child can't find GHC runtime DLLs
      -- that cabal run/exec adds to PATH.
      let cp = (proc "cabal" ["exec", "--", exePath])
            { std_in  = CreatePipe
            , std_out = CreatePipe
            , std_err = Inherit
            , cwd     = Just "LocalDir"
            }
      (Just hin, Just hout, _, ph) <- createProcess cp
      hSetBuffering hin LineBuffering
      hSetBuffering hout LineBuffering
      -- Wait for READY with timeout
      mReady <- timeout 5000000 $ hGetLine hout
      case mReady of
        Just line | line == "READY" -> do
          putStrLn "[TexClient] Texture worker ready"
          hFlush stdout
          return (Just (WorkerProc hin hout ph))
        Just line -> do
          putStrLn $ "[TexClient] Handshake failed: " ++ line
          hFlush stdout
          terminateProcess ph
          return Nothing
        Nothing -> do
          -- Timeout — check if child exited
          mec <- getProcessExitCode ph
          case mec of
            Just ec -> putStrLn $ "[TexClient] Worker exited early: " ++ show ec
            Nothing -> do
              putStrLn "[TexClient] Worker alive but no READY in 5s"
              terminateProcess ph
          hFlush stdout
          return Nothing
    spawnErr :: SomeException -> IO (Maybe WorkerProc)
    spawnErr e = do
      putStrLn $ "[TexClient] Spawn failed: " ++ show e
      hFlush stdout
      return Nothing

-- | Background thread: reads worker stdout responses, processes DONE/FAIL.
startReaderThread :: TextureWorker -> WorkerProc -> IO ()
startReaderThread tw wp = do
  _ <- forkIO $ readerLoop tw (wpStdout wp)
  pure ()

readerLoop :: TextureWorker -> Handle -> IO ()
readerLoop tw hout = do
  result <- try (hGetLine hout) :: IO (Either SomeException String)
  case result of
    Left _ -> pure ()  -- pipe closed, exit reader
    Right line -> do
      processResponse tw line
      readerLoop tw hout

-- | Process a single response line from the worker.
processResponse :: TextureWorker -> String -> IO ()
processResponse tw line
  | take 5 line == "DONE " = do
      -- DONE <uuid> <width> <height> <filepath>
      let rest = words (drop 5 line)
      case rest of
        (uuidStr : wStr : hStr : pathParts) -> do
          let filepath = unwords pathParts  -- path may contain spaces
          case (reads wStr, reads hStr) of
            ([(w, "")], [(h, "")]) -> do
              handleDone tw uuidStr w h filepath
            _ -> putStrLn $ "[TexClient] Bad DONE format: " ++ line
        _ -> putStrLn $ "[TexClient] Bad DONE format: " ++ line
  | take 5 line == "FAIL " = do
      let rest = drop 5 line
          (uuidStr, reason) = break (== ' ') rest
      handleFail tw uuidStr (drop 1 reason)
  | otherwise = pure ()  -- ignore unknown lines

-- | Handle a completed texture: read RGBA from file, queue GPU upload, cleanup.
handleDone :: TextureWorker -> String -> Int -> Int -> FilePath -> IO ()
handleDone tw uuidStr w h filepath = do
  -- Read RGBA from temp file (skip 8-byte header)
  exists <- doesFileExist filepath
  when exists $ do
    let pixelBytes = w * h * 4
    buf <- mallocBytes pixelBytes :: IO (Ptr Word8)
    readOk <- try (withBinaryFile filepath ReadMode $ \fh -> do
      -- Skip header (8 bytes: width + height as uint32)
      headerBuf <- mallocBytes 8 :: IO (Ptr Word8)
      _ <- hGetBuf fh headerBuf 8
      free headerBuf
      -- Read RGBA pixels
      _ <- hGetBuf fh buf pixelBytes
      pure ()
      ) :: IO (Either SomeException ())
    case readOk of
      Left e -> do
        free buf
        putStrLn $ "[TexClient] File read error: " ++ show e
        hFlush stdout
      Right () -> do
        -- Queue for GPU upload
        case uuidFromString uuidStr of
          Nothing -> free buf
          Just uuid -> do
            let uuidBS = uuidBytes uuid
            BS.useAsCString uuidBS $ \uuidPtr ->
              rendererQueueTextureUpload
                (castPtr uuidPtr)
                (castPtr buf)
                (fromIntegral w)
                (fromIntegral h)
                4
                0
                (0.0 :: CFloat)  -- Slot 3: worker path doesn't see distMap; 0.0 = highest priority (cold-load convention)
                0                -- Session-37 axis-2: worker has no scene context, default out-of-frustum (0). Cold-load textures will be classified out-of-frustum until the in-process path catches up.
                0                -- RE-FIT allowDowngrade (Increment 1: always 0 = byte-identical)
            free buf
            -- Update cache state
            atomically $ do
              modifyTVar' (twEntries tw) $ Map.insert uuid TEUploaded
              modifyTVar' (twDimensions tw) $ Map.insert uuid (w, h)
            n <- atomicModifyIORef' (twDecoded tw) (\x -> (x+1, x+1))
            when (n <= 3) $ do
              putStrLn $ "[TexClient] GPU upload #" ++ show n ++ " " ++ uuidStr
                       ++ " " ++ show w ++ "x" ++ show h
              hFlush stdout
    -- Delete temp file
    removeFile filepath `catch` (\(_ :: SomeException) -> pure ())

-- | Handle a failed texture.
handleFail :: TextureWorker -> String -> String -> IO ()
handleFail tw uuidStr reason = do
  case uuidFromString uuidStr of
    Nothing -> pure ()
    Just uuid -> do
      atomically $ modifyTVar' (twEntries tw) $ Map.insert uuid (TEFailed reason)
      n <- atomicModifyIORef' (twFailed tw) (\x -> (x+1, x+1))
      when (n <= 5) $ do
        putStrLn $ "[TexClient] FAIL #" ++ show n ++ " " ++ uuidStr ++ " " ++ reason
        hFlush stdout

-- | Monitor worker process exit.
monitorWorker :: TextureWorker -> WorkerProc -> IO ()
monitorWorker tw wp = do
  _ <- forkIO $ do
    (waitForProcess (wpProcess wp) >> pure ()) `catch` ignoreErr
    -- Only clear twProc if it STILL points at THIS worker. After a kill→instant respawn
    -- (e.g. teleport: texWorkerKill then ensureWorker installs a fresh worker), an
    -- unconditional `writeIORef twProc Nothing` here would clobber the LIVE new worker to
    -- Nothing → the next request spawns a 3rd worker and orphans the 2nd (process + reader
    -- thread leaked). Handle's Eq is identity, so this distinguishes this worker from a successor.
    cleared <- atomicModifyIORef' (twProc tw) $ \cur -> case cur of
      Just live | wpStdin live == wpStdin wp -> (Nothing, True)
      _                                       -> (cur, False)
    when cleared $ do
      putStrLn "[TexClient] Worker exited — will respawn on next request"
      hFlush stdout
  pure ()
  where
    ignoreErr :: SomeException -> IO ()
    ignoreErr _ = pure ()

-- | Ensure the worker is alive, respawning if needed.
{-# INLINE ensureWorker #-}
ensureWorker :: TextureWorker -> IO (Maybe WorkerProc)
ensureWorker tw = do
  mProc <- readIORef (twProc tw)
  case mProc of
    Just wp -> return (Just wp)
    Nothing -> withMVar (twSpawnLock tw) $ \_ -> do
      mProc2 <- readIORef (twProc tw)
      case mProc2 of
        Just wp -> return (Just wp)
        Nothing -> do
          putStrLn "[TexClient] Respawning worker..."
          hFlush stdout
          mNew <- doSpawn (twExePath tw)
          case mNew of
            Nothing -> return Nothing
            Just wp -> do
              writeIORef (twProc tw) (Just wp)
              startReaderThread tw wp
              monitorWorker tw wp
              -- Re-send capability URLs
              cap <- readIORef (twGetTexCap tw)
              when (not (null cap)) $ sendCmd' wp ("CAP_TEXTURE " ++ cap)
              fb <- readIORef (twFallbackCap tw)
              when (not (null fb)) $ sendCmd' wp ("CAP_FALLBACK " ++ fb)
              gen <- readIORef (twGeneration tw)
              sendCmd' wp ("GENERATION " ++ show gen)
              return (Just wp)

-- | Send a command to the worker.
{-# INLINE sendCmd #-}
sendCmd :: TextureWorker -> String -> IO ()
sendCmd tw cmd = do
  mProc <- ensureWorker tw
  case mProc of
    Nothing -> pure ()
    Just wp -> sendCmd' wp cmd

sendCmd' :: WorkerProc -> String -> IO ()
sendCmd' wp cmd =
  (hPutStrLn (wpStdin wp) (workerLine cmd) >> hFlush (wpStdin wp)) `catch` onErr
  where
    onErr :: SomeException -> IO ()
    onErr _ = pure ()

-- | Set capability URLs for the worker. Call after login and TP.
{-# INLINE texWorkerSetCaps #-}
texWorkerSetCaps :: TextureWorker -> String -> String -> String -> IO ()
texWorkerSetCaps tw getTexCap fallbackCap avatarUuid = do
  writeIORef (twGetTexCap tw) getTexCap
  writeIORef (twFallbackCap tw) fallbackCap
  writeIORef (twAvatarUuid tw) avatarUuid
  sendCmd tw ("CAP_TEXTURE " ++ getTexCap)
  when (not (null fallbackCap)) $
    sendCmd tw ("CAP_FALLBACK " ++ fallbackCap)

-- | Request textures that are not yet cached. Same signature as TextureCache.requestTextures.
{-# INLINE texWorkerRequestTextures #-}
texWorkerRequestTextures :: TextureWorker -> String -> [LLUUID] -> Int -> IO Int
texWorkerRequestTextures tw _getTexCap uuids _maxConcurrent = do
  let validUUIDs = filter (not . isNull) uuids
  entries <- atomically $ readTVar (twEntries tw)
  let needed = filter (\u -> not (Map.member u entries)) validUUIDs
      uniqueNeeded = Set.toList (Set.fromList needed)
      -- Batch pipe writes: max 256 FETCH commands per frame to avoid blocking render thread.
      -- Remaining UUIDs stay un-cached and will be picked up on subsequent frames.
      batch = take 256 uniqueNeeded
  -- Mark only the batch as requested (rest will be "needed" again next frame)
  atomically $ modifyTVar' (twEntries tw) $ \m ->
    foldl (\acc u -> Map.insert u TERequested acc) m batch
  -- Send FETCH commands via sendCmd (individual hPutStrLn+hFlush per command).
  -- Capped at 256 per frame to bound the blocking time.
  mapM_ (\u -> sendCmd tw ("FETCH " ++ uuidToString u)) batch
  pure (length batch)

-- | Request baked textures via appearance service.
{-# INLINE texWorkerRequestBakedTextures #-}
texWorkerRequestBakedTextures :: TextureWorker -> String -> String -> [(String, LLUUID)] -> Int -> IO Int
texWorkerRequestBakedTextures tw appearanceUrl avatarUuid entries _maxConcurrent = do
  let validEntries = filter (\(_, u) -> not (isNull u)) entries
  cached <- atomically $ readTVar (twEntries tw)
  let needed = filter (\(_, u) -> not (Map.member u cached)) validEntries
      -- Build full URLs for baked textures
      baseUrl = if null appearanceUrl then ""
                else if last appearanceUrl == '/' then appearanceUrl
                else appearanceUrl ++ "/"
  mapM_ (\(region, uuid) -> do
    let url = baseUrl ++ "texture/" ++ avatarUuid ++ "/" ++ region ++ "/" ++ uuidToString uuid
    atomically $ modifyTVar' (twEntries tw) $ Map.insert uuid TERequested
    sendCmd tw ("FETCH_BAKED " ++ uuidToString uuid ++ " " ++ url)
    ) needed
  pure (length needed)

-- | Clear cache on teleport. Kills and respawns the worker.
{-# INLINE texWorkerClear #-}
texWorkerClear :: TextureWorker -> IO [LLUUID]
texWorkerClear tw = do
  -- Bump generation
  gen <- atomicModifyIORef' (twGeneration tw) (\g -> (g + 1, g + 1))
  -- Clear entries
  entries <- atomically $ do
    e <- readTVar (twEntries tw)
    writeTVar (twEntries tw) Map.empty
    writeTVar (twDimensions tw) Map.empty
    pure e
  writeIORef (twDecoded tw) 0
  writeIORef (twFailed tw) 0
  -- Kill worker (kills all in-flight downloads instantly)
  texWorkerKill tw
  -- Return uploaded UUIDs (for GPU handle destruction)
  pure [uuid | (uuid, TEUploaded) <- Map.toList entries]

-- | Kill the worker process. Auto-respawns on next request.
{-# INLINE texWorkerKill #-}
texWorkerKill :: TextureWorker -> IO ()
texWorkerKill tw = do
  mProc <- readIORef (twProc tw)
  case mProc of
    Nothing -> pure ()
    Just wp -> do
      hClose (wpStdin wp) `catch` ignoreErr
      terminateProcess (wpProcess wp) `catch` ignoreErr
      writeIORef (twProc tw) Nothing
      putStrLn "[TexClient] Worker killed (will respawn)"
      hFlush stdout
  where
    ignoreErr :: SomeException -> IO ()
    ignoreErr _ = pure ()

-- | Clean shutdown.
{-# INLINE texWorkerShutdown #-}
texWorkerShutdown :: TextureWorker -> IO ()
texWorkerShutdown tw = do
  mProc <- readIORef (twProc tw)
  case mProc of
    Nothing -> pure ()
    Just wp -> do
      (hPutStrLn (wpStdin wp) "QUIT" >> hFlush (wpStdin wp)) `catch` ignoreErr
      exited <- timeout 2000000 (waitForProcess (wpProcess wp))
      case exited of
        Nothing -> terminateProcess (wpProcess wp) `catch` ignoreErr
        Just _ -> pure ()
      hClose (wpStdin wp) `catch` ignoreErr
      writeIORef (twProc tw) Nothing
  where
    ignoreErr :: SomeException -> IO ()
    ignoreErr _ = pure ()

-- | Get cache stats: (decoded, failed, downloading).
{-# INLINE texWorkerStats #-}
texWorkerStats :: TextureWorker -> IO (Int, Int, Int)
texWorkerStats tw = do
  d <- readIORef (twDecoded tw)
  f <- readIORef (twFailed tw)
  entries <- atomically $ readTVar (twEntries tw)
  let active = length [() | TERequested <- Map.elems entries]
  pure (d, f, active)

-- | Look up decoded texture dimensions.
{-# INLINE texWorkerLookupDimensions #-}
texWorkerLookupDimensions :: TextureWorker -> LLUUID -> IO (Maybe (Int, Int))
texWorkerLookupDimensions tw uuid = do
  dims <- atomically $ readTVar (twDimensions tw)
  pure $ Map.lookup uuid dims

-- ================================================================
-- Compatibility aliases (drop-in replacement for Viewer.TextureCache)
-- ================================================================

-- | Type alias: swap import from Viewer.TextureCache to Texture.WorkerClient.
type TextureCache = TextureWorker

-- | Drop-in for Viewer.TextureCache.newTextureCache.
-- HttpThrottle parameter is ignored (worker manages its own HTTP connections).
{-# INLINE newTextureCache #-}
newTextureCache :: HttpThrottle -> IO TextureCache
newTextureCache _throttle = do
  mTW <- spawnTextureWorker
  case mTW of
    Just tw -> pure tw
    Nothing -> fail "Texture worker spawn failed"

-- | Drop-in for Viewer.TextureCache.setFallbackCap.
{-# INLINE setFallbackCap #-}
setFallbackCap :: TextureCache -> String -> IO ()
setFallbackCap tw url = do
  writeIORef (twFallbackCap tw) url
  sendCmd tw ("CAP_FALLBACK " ++ url)

-- | Drop-in for Viewer.TextureCache.setTextureCacheDistMap.
-- Worker path doesn't use distMap (uploads happen in main process at handleDone
-- with 0.0 = cold-load priority); this is a no-op for API parity with
-- Viewer.TextureCache so a swap to the worker path doesn't require OpenGirl edits.
{-# INLINE setTextureCacheDistMap #-}
setTextureCacheDistMap :: TextureCache -> Map.Map LLUUID Float -> IO ()
setTextureCacheDistMap _tw _m = pure ()

-- | Drop-in for Viewer.TextureCache.requestTextures.
-- Sends CAP_TEXTURE only when URL changes, then FETCH commands.
{-# INLINE requestTextures #-}
requestTextures :: TextureCache -> String -> [LLUUID] -> Int -> IO Int
requestTextures tw getTexCap uuids maxConcurrent = do
  -- Only send CAP_TEXTURE when it changes (avoid flooding worker pipe every frame)
  prevCap <- readIORef (twGetTexCap tw)
  when (getTexCap /= prevCap) $ do
    writeIORef (twGetTexCap tw) getTexCap
    sendCmd tw ("CAP_TEXTURE " ++ getTexCap)
  texWorkerRequestTextures tw getTexCap uuids maxConcurrent

-- | Drop-in for Viewer.TextureCache.requestBakedTextures.
{-# INLINE requestBakedTextures #-}
requestBakedTextures :: TextureCache -> String -> String -> [(String, LLUUID)] -> Int -> IO Int
requestBakedTextures = texWorkerRequestBakedTextures

-- | Drop-in for Viewer.TextureCache.textureCacheStats.
{-# INLINE textureCacheStats #-}
textureCacheStats :: TextureCache -> IO (Int, Int, Int)
textureCacheStats = texWorkerStats

-- | Drop-in for Viewer.TextureCache.lookupTextureDimensions.
{-# INLINE lookupTextureDimensions #-}
lookupTextureDimensions :: TextureCache -> LLUUID -> IO (Maybe (Int, Int))
lookupTextureDimensions = texWorkerLookupDimensions

-- | Drop-in for Viewer.TextureCache.clearTextureCache.
{-# INLINE clearTextureCache #-}
clearTextureCache :: TextureCache -> IO [LLUUID]
clearTextureCache = texWorkerClear
