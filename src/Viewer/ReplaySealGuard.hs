{-# LANGUAGE CPP #-}
-- | [SEAL] The DISK side of a sealed replay (lane-GUI 2026-12-19; Envy's 23:5x rulings on
-- SEAL_DISK_LEAK_FINDING_2026-12-18): nothing a sealed replay opens may stay on disk.
--
--   (1) 'applySealCacheOffEnv' switches off the engine's two default-on caches that store opened
--       asset data (the ladder pool's raw mesh spill + LOD files under cache\\ladders, and the TAM
--       BC7 tee under cache/textures_bc7) through the C RUNTIME environment ('_putenv_s'). The
--       engine DLL reads them with getenv from the same UCRT; GHC's setEnv writes only the Win32
--       block, which the CRT's copy never sees. Every value is read back through the CRT getenv and
--       returned, so the caller can refuse the replay on a mismatch. ORDERING CONTRACT: the engine
--       reads these once, lazily, and caches them; nothing may read them before
--       'Viewer.NetworkReplay.initReplayFromArgs' (the OpenGirl.hs call site carries the contract).
--   (1b) 'applySealProcOffEnv' switches off the VIEWER's own disk cache that a sealed replay wrote
--       (Envy 12-19 01:3x, after DEVTOOLS' G5 POS FAIL on e8969965: 2 hudcache\\<agent>\\*.bin written
--       during the sealed replay, deleted by (2) at the end): OPENGIRL_HUDCACHE=0, the existing opt-out
--       of 'Viewer.HudCache.hudCacheEnabled'. That flag is read with GHC's lookupEnv, i.e. the PROCESS
--       (Win32) block, so it is set with GHC's setEnv and read back with lookupEnv, not through the CRT.
--       The flag is read once, by the first HUD-cache tick (frame loop); OpenGirl.hs forces it right
--       after initReplayFromArgs and refuses a sealed replay that still reads True.
--   (2) 'sealDiskSweep': every FILE created or written at / after the replay's start stamp under the
--       cache roots, counted and deleted at the end of the replay (after engine shutdown).
--   (2a) While a sealed replay runs, a marker under 'userBaseDir' holds its owner (PID + process
--       start time), its stamp and its roots, one file per owner PID
--       (@replay_seal_sweep.<pid>.marker@: two sealed replays at once never overwrite each other).
--       A run that dies before its end sweep is swept by the next launch ('replaySealStaleSweep'),
--       but ONLY once that owner is gone (PID absent, exited, or reused by a process with another
--       start time; DEVTOOLS r3 M1, Envy 00:2x). A marker whose owner may still be running is never
--       swept: fleet kits share one %LOCALAPPDATA%, and a second viewer launched during a sealed
--       replay must not delete the live run's files.
--
-- SAFETY: deletes FILES only (never a directory), only under the given roots, only with a creation
-- or last-write time >= the stamp, and never enters or deletes a reparse point (junction, symlink:
-- BoxName kit cache dirs can be junctions to one shared cache). A root that is itself a reparse point is
-- not swept, and the result names it.
-- PRIVACY FIRST (DEVTOOLS r3 L-a): a file that existed BEFORE the stamp but was written during the
-- replay (an appended pack, a touched index) is deleted too, since an append can hold opened data.
-- A cache that loses its index that way starts cold; it must not fail.
--
-- PIN class: FREE (process start / replay open / process end, single-threaded at each).
module Viewer.ReplaySealGuard
  ( -- * (1) engine disk caches off, through the C runtime
    sealCacheOffEnv
  , applySealCacheOffEnv
  , sealProcOffEnv
  , applySealProcOffEnv
  , sealReadBackBad
  , sealHudCacheWitness
  , crtPutEnv
  , crtGetEnv
    -- * (2) the new-file sweep
  , fileTimeNow
  , SweepResult(..)
  , sealDiskSweep
  , sweepLine
  , sealGuardRootsHere
    -- * (2a) the crash marker
  , MarkerOwner(..)
  , selfOwner
  , ownerAlive
  , sealMarkerFor
  , markerPidOf
  , sealMarkersIn
  , writeSweepMarker
  , readSweepMarker
  , staleSweepAt
  , staleSweepWith
    -- * The viewer's three calls
  , replaySealDiskBegin
  , replaySealDiskEnd
  , replaySealStaleSweep
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, void, when)
import Data.Bits ((.&.))
import Data.IORef
import Data.List (intercalate, isSuffixOf, stripPrefix)
import Data.Maybe (isJust)
import Data.Word (Word32, Word64)
import System.Directory (doesFileExist, listDirectory, makeAbsolute, removeFile)
import System.FilePath ((</>), makeRelative, takeFileName)
import System.IO
import System.Environment (lookupEnv, setEnv)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.DevRoot (userBaseDir)

#if defined(mingw32_HOST_OS)
import Control.Exception (onException)
import Data.Bits ((.|.), shiftL)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, withCString, withCWString)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, intPtrToPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff)
#endif

-- ============================================================
-- (1) Engine disk caches off
-- ============================================================

-- | The C-runtime environment a sealed replay sets (Envy 23:5x): every engine cache that can hold
-- opened asset data, off. Not sealed = nothing.
sealCacheOffEnv :: Bool -> [(String, String)]
sealCacheOffEnv sealed
  | sealed    = [ ("OPENGIRL_TAM_BC7", "0")          -- tam_bc7_cache.cpp enabled(): the .bc7 tee
                , ("OPENGIRL_LADDER", "0")           -- ladder_pool.cpp enabled(): .ast spill + .ldr
                , ("OPENGIRL_STATIC_LADDER", "0")    -- ladder_pool.cpp static_enabled()
                , ("OPENGIRL_LADDER_HOT", "0") ]     -- ladder_pool.cpp hot class
  | otherwise = []

-- | Set each pair in the C runtime's environment, then read it back through the C runtime's getenv
-- (the read the engine does). Result: (name, wanted, read back).
applySealCacheOffEnv :: [(String, String)] -> IO [(String, String, Maybe String)]
applySealCacheOffEnv = mapM one
  where
    one (k, v) = do
      _ <- crtPutEnv k v
      back <- crtGetEnv k
      pure (k, v, back)

-- | (1b) The PROCESS environment a sealed replay sets: the viewer's own disk caches off. Not sealed =
-- nothing. hudcache\\<agent>\\<rootContentKey>.bin = one HUD linkset as 'Viewer.AvatarCache.CachedAttachment'
-- records (prim params, per-face TE, texture / mesh / sculpt / material UUIDs as references only, no
-- asset bytes), built from the sim's object updates.
sealProcOffEnv :: Bool -> [(String, String)]
sealProcOffEnv sealed
  | sealed    = [ ("OPENGIRL_HUDCACHE", "0") ]       -- Viewer.HudCache.hudCacheEnabled: the whole tick
  | otherwise = []

-- | Set each pair with GHC's setEnv (the process block), then read it back with GHC's lookupEnv (the
-- read 'Viewer.HudCache.hudCacheEnabled' does). Result: (name, wanted, read back).
applySealProcOffEnv :: [(String, String)] -> IO [(String, String, Maybe String)]
applySealProcOffEnv = mapM one
  where
    one (k, v) = do
      setEnv k v
      back <- lookupEnv k
      pure (k, v, back)

-- | (1) / (1b) The REFUSE decision over a read-back ('applySealCacheOffEnv' or 'applySealProcOffEnv'):
-- one "NAME=<read back> (wanted V)" per name that did not read back as set. [] = the replay runs;
-- anything else = loadReplaySeal REFUSES it. Pure, so the selftest (R0 / R1) drives the refuse arm,
-- which no real setenv reaches (DEVTOOLS LOW-1 on 638193d0e, Envy 12-19 01:5x).
sealReadBackBad :: [(String, String, Maybe String)] -> [String]
sealReadBackBad backs =
  [k ++ "=" ++ maybe "<unset>" id b ++ " (wanted " ++ v ++ ")" | (k, v, b) <- backs, b /= Just v]

-- | (1b) The witness OpenGirl.hs prints right after initReplayFromArgs for a sealed replay, from the value
-- 'Viewer.HudCache.hudCacheEnabled' holds THEN (it is read once). True = something read the flag before
-- loadReplaySeal set OPENGIRL_HUDCACHE=0, so the HUD cache would run: Left = the REFUSED line, and the
-- caller refuses the replay. False = Right = the witness line the G5 re-run requires byte for byte. Pure,
-- so the selftest (H0 / H1) drives both arms (DEVTOOLS LOW-1 on 638193d0e, Envy 12-19 01:5x).
sealHudCacheWitness :: Bool -> Either String String
sealHudCacheWitness True =
  Left "[REPLAY-SEAL] REFUSED: HudCache.hudCacheEnabled=True after OPENGIRL_HUDCACHE=0 (read before the env was set); a sealed replay does not run with the HUD cache on"
sealHudCacheWitness False =
  Right "[REPLAY-SEAL] HUD cache off: HudCache.hudCacheEnabled=False (forced before the frame loop)"

#if defined(mingw32_HOST_OS)
foreign import ccall unsafe "stdlib.h _putenv_s"
  c_putenv_s :: CString -> CString -> IO CInt
foreign import ccall unsafe "stdlib.h getenv"
  c_getenv :: CString -> IO CString
foreign import ccall unsafe "windows.h GetSystemTimeAsFileTime"
  c_GetSystemTimeAsFileTime :: Ptr Word64 -> IO ()
foreign import ccall unsafe "windows.h GetFileAttributesW"
  c_GetFileAttributesW :: CWString -> IO Word32
-- SAFE calls: no capability is held across the directory I/O (as Viewer.DiskCacheCap.listDirInfo).
foreign import ccall safe "windows.h FindFirstFileExW"
  c_FindFirstFileExW :: CWString -> CInt -> Ptr () -> CInt -> Ptr () -> Word32 -> IO (Ptr ())
foreign import ccall safe "windows.h FindNextFileW"
  c_FindNextFileW :: Ptr () -> Ptr () -> IO CInt
foreign import ccall unsafe "windows.h FindClose"
  c_FindClose :: Ptr () -> IO CInt
-- (2a) the marker owner's liveness
foreign import ccall unsafe "windows.h GetCurrentProcessId"
  c_GetCurrentProcessId :: IO Word32
foreign import ccall unsafe "windows.h GetCurrentProcess"
  c_GetCurrentProcess :: IO (Ptr ())
foreign import ccall unsafe "windows.h OpenProcess"
  c_OpenProcess :: Word32 -> CInt -> Word32 -> IO (Ptr ())
foreign import ccall unsafe "windows.h GetLastError"
  c_GetLastError :: IO Word32
foreign import ccall unsafe "windows.h GetProcessTimes"
  c_GetProcessTimes :: Ptr () -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO CInt
foreign import ccall unsafe "windows.h WaitForSingleObject"
  c_WaitForSingleObject :: Ptr () -> Word32 -> IO Word32
foreign import ccall unsafe "windows.h CloseHandle"
  c_CloseHandle :: Ptr () -> IO CInt
#endif

-- | '_putenv_s' (the C runtime's copy, which the engine's getenv reads). True = it returned 0.
crtPutEnv :: String -> String -> IO Bool
#if defined(mingw32_HOST_OS)
crtPutEnv k v = withCString k $ \ck -> withCString v $ \cv -> (== 0) <$> c_putenv_s ck cv
#else
crtPutEnv k v = setEnv k v >> pure True
#endif

-- | The C runtime's getenv: exactly what the engine DLL reads.
crtGetEnv :: String -> IO (Maybe String)
#if defined(mingw32_HOST_OS)
crtGetEnv k = withCString k $ \ck -> do
  p <- c_getenv ck
  if p == nullPtr then pure Nothing else Just <$> peekCString p
#else
crtGetEnv = lookupEnv
#endif

-- ============================================================
-- (2) The new-file sweep
-- ============================================================

-- | Now, as a FILETIME (100 ns since 1601), the unit of the file times the sweep compares.
fileTimeNow :: IO Word64
#if defined(mingw32_HOST_OS)
fileTimeNow = alloca $ \p -> c_GetSystemTimeAsFileTime p >> peek p
#else
fileTimeNow = pure 0
#endif

data SweepResult = SweepResult
  { swFound   :: !Int          -- ^ files created or written at / after the stamp
  , swDeleted :: !Int          -- ^ of those, deleted
  , swPaths   :: ![FilePath]   -- ^ the found files, shown as <root name>\\<relative path>
  , swNotes   :: ![String]     -- ^ roots not swept, links not entered, deletes that failed
  } deriving (Show)

attrDirectory, attrReparse :: Word32
attrDirectory = 0x10
attrReparse   = 0x400

-- | One directory entry: name, attributes, creation time, last-write time.
data DirEnt = DirEnt !FilePath !Word32 !Word64 !Word64

-- | Walk the roots; every FILE whose creation or last-write time is >= the stamp is counted and,
-- with @doDelete@, deleted. See the module header for what is never touched.
sealDiskSweep :: Bool -> Word64 -> [FilePath] -> IO SweepResult
sealDiskSweep doDelete stamp roots = do
  ref <- newIORef (SweepResult 0 0 [] [])
  forM_ roots $ \root -> do
    let shown p = takeFileName root </> makeRelative root p
        note s = modifyIORef' ref (\x -> x { swNotes = s : swNotes x })
        walk dir = do
          ents <- listDirEnts dir
          forM_ ents $ \(DirEnt name attr cre wri) -> do
            let p = dir </> name
            if attr .&. attrReparse /= 0
              then note ("link not entered: " ++ shown p)
              else if attr .&. attrDirectory /= 0
                then walk p
                else when (cre >= stamp || wri >= stamp) $ do
                  ok <- if doDelete
                          then either (const False) (const True)
                                 <$> (try (removeFile p) :: IO (Either SomeException ()))
                          else pure False
                  modifyIORef' ref (\x -> x { swFound = swFound x + 1
                                            , swDeleted = swDeleted x + (if ok then 1 else 0)
                                            , swPaths = shown p : swPaths x })
                  when (doDelete && not ok) $ note ("delete FAILED: " ++ shown p)
    ma <- rootAttr root
    case ma of
      Nothing -> pure ()   -- no such root: nothing was written there
      Just a
        | a .&. attrReparse /= 0   -> note ("root " ++ takeFileName root ++ " is a junction / link: NOT swept")
        | a .&. attrDirectory == 0 -> note ("root " ++ takeFileName root ++ " is not a directory: NOT swept")
        | otherwise                -> walk root
  r <- readIORef ref
  pure r { swPaths = reverse (swPaths r), swNotes = reverse (swNotes r) }

-- | The @[REPLAY-SEAL] disk-new=@ line (+ up to 8 file and 8 note lines).
sweepLine :: String -> SweepResult -> String
sweepLine what r =
  "[REPLAY-SEAL] disk-new=" ++ show n ++ " deleted=" ++ show (swDeleted r) ++ " (" ++ what ++ ")"
  ++ (if n == 0 then ""
      else if swDeleted r == n
        then "  <-- WARN: this sealed replay wrote files under the caches; all deleted"
        else "  <-- WARN: this sealed replay wrote files under the caches; NOT all could be deleted")
  ++ concatMap ("\n[REPLAY-SEAL]   new: " ++) (take 8 (swPaths r))
  ++ (if n > 8 then "\n[REPLAY-SEAL]   ... and " ++ show (n - 8) ++ " more" else "")
  ++ concatMap ("\n[REPLAY-SEAL]   " ++) (take 8 (swNotes r))
  where n = swFound r

-- | The roots a sealed replay can write to: the engine's and the viewer's caches are relative to the
-- working directory, which is the exe's dir from OpenGirl.hs mainBody (setCurrentDirectory exeDir) on.
sealGuardRootsHere :: IO [FilePath]
sealGuardRootsHere = mapM makeAbsolute ["cache", "hudcache"]

rootAttr :: FilePath -> IO (Maybe Word32)
#if defined(mingw32_HOST_OS)
rootAttr p = withCWString p $ \cp -> do
  a <- c_GetFileAttributesW cp
  pure (if a == 0xFFFFFFFF then Nothing else Just a)
#else
rootAttr _ = pure Nothing
#endif

-- | Every entry of one directory, "." and ".." excluded. WIN32_FIND_DATAW (x64): attributes @0,
-- ftCreationTime @4, ftLastWriteTime @20, cFileName @44, 592 bytes in all (the layout
-- Viewer.DiskCacheCap.listDirInfo reads). A missing / unreadable directory = no entries.
listDirEnts :: FilePath -> IO [DirEnt]
#if defined(mingw32_HOST_OS)
listDirEnts dir =
  allocaBytes 592 $ \fd ->
  withCWString (dir </> "*") $ \pat -> do
    h <- c_FindFirstFileExW pat 1 {- FindExInfoBasic -} fd 0 {- FindExSearchNameMatch -}
                            nullPtr 2 {- FIND_FIRST_EX_LARGE_FETCH -}
    if h == intPtrToPtr (-1) then pure [] else do
      let ft :: Int -> IO Word64
          ft off = do
            lo <- peekByteOff fd off       :: IO Word32
            hi <- peekByteOff fd (off + 4) :: IO Word32
            pure ((fromIntegral hi `shiftL` 32) .|. fromIntegral lo)
          one = do
            attr <- peekByteOff fd 0 :: IO Word32
            cre  <- ft 4
            wri  <- ft 20
            name <- peekCWString (fd `plusPtr` 44)
            pure (DirEnt name attr cre wri)
          loop acc = do
            e@(DirEnt n _ _ _) <- one
            let acc' = if n == "." || n == ".." then acc else e : acc
            more <- c_FindNextFileW h fd
            if more /= 0 then loop acc' else pure (reverse acc')
      r <- loop [] `onException` c_FindClose h
      _ <- c_FindClose h
      pure r
#else
listDirEnts _ = pure []
#endif

-- ============================================================
-- (2a) The crash marker
-- ============================================================

markerMagic :: String
markerMagic = "OPENGIRL-REPLAY-SEAL-SWEEP 2"

-- | Who wrote a marker: the process ID and the process start time (FILETIME, 0 = not known). A PID
-- alone is not an identity: Windows reuses PIDs.
data MarkerOwner = MarkerOwner
  { moPid   :: !Word32
  , moStart :: !Word64
  } deriving (Eq, Show)

-- | This process, as a marker owner.
selfOwner :: IO MarkerOwner
#if defined(mingw32_HOST_OS)
selfOwner = do
  pid <- c_GetCurrentProcessId
  h <- c_GetCurrentProcess          -- a pseudo-handle: never closed
  st <- processStart h
  pure (MarkerOwner pid (maybe 0 id st))
#else
selfOwner = pure (MarkerOwner 0 0)
#endif

-- | Is a marker's owner still running? (running, why). GONE = the PID is absent, the process has
-- exited, or the PID now belongs to a process with another start time. Anything that cannot be
-- told (no access, a failed query) counts as RUNNING: a marker that may belong to a live sealed
-- replay is never swept. A start time of 0 (not known) compares the PID only.
ownerAlive :: MarkerOwner -> IO (Bool, String)
#if defined(mingw32_HOST_OS)
ownerAlive (MarkerOwner pid start) = do
  -- PROCESS_QUERY_LIMITED_INFORMATION (0x1000) | SYNCHRONIZE (0x100000)
  h <- c_OpenProcess (0x1000 .|. 0x100000) 0 pid
  if h == nullPtr
    then do
      e <- c_GetLastError
      pure (if e == 87 {- ERROR_INVALID_PARAMETER: no such process -}
              then (False, "owner pid " ++ show pid ++ " gone")
              else (True, "owner pid " ++ show pid ++ " cannot be opened (error " ++ show e
                          ++ "): counted as running"))
    else do
      w <- c_WaitForSingleObject h 0
      st <- processStart h
      _ <- c_CloseHandle h
      pure $ case st of
        _ | w == 0 {- WAIT_OBJECT_0: exited -} -> (False, "owner pid " ++ show pid ++ " exited")
        Just s | start /= 0, s /= start ->
          (False, "owner pid " ++ show pid ++ " now belongs to another process (other start time)")
        _ | w == 0x102 {- WAIT_TIMEOUT -} -> (True, "owner pid " ++ show pid ++ " running")
        _ -> (True, "owner pid " ++ show pid ++ " state unknown (wait " ++ show w ++ "): counted as running")

-- | A process handle's start time (FILETIME). Nothing = the query failed.
processStart :: Ptr () -> IO (Maybe Word64)
processStart h =
  alloca $ \cre -> alloca $ \ext -> alloca $ \ker -> alloca $ \usr -> do
    ok <- c_GetProcessTimes h cre ext ker usr
    if ok == 0 then pure Nothing else Just <$> peek cre
#else
ownerAlive _ = pure (True, "no process test on this OS: counted as running")
#endif

-- | @<dir>\\replay_seal_sweep.<pid>.marker@: present only while that PID's sealed replay runs (or
-- after it died). The viewer's dir is 'userBaseDir'.
sealMarkerFor :: FilePath -> Word32 -> FilePath
sealMarkerFor dir pid = dir </> ("replay_seal_sweep." ++ show pid ++ ".marker")

-- | The owner PID a marker file NAME carries (Nothing = not a marker name).
markerPidOf :: FilePath -> Maybe Word32
markerPidOf name = case stripPrefix "replay_seal_sweep." name of
  Just rest | ".marker" `isSuffixOf` rest
            , ds <- take (length rest - length ".marker") rest
            , not (null ds), all (`elem` ['0' .. '9']) ds, length ds <= 10
            , [(n, "")] <- (reads ds :: [(Integer, String)]), n <= 0xFFFFFFFF
            -> Just (fromIntegral n)
  _ -> Nothing

-- | Every marker file in a directory (a missing / unreadable directory = none).
sealMarkersIn :: FilePath -> IO [FilePath]
sealMarkersIn dir = do
  r <- try (listDirectory dir) :: IO (Either SomeException [FilePath])
  pure [dir </> n | n <- either (const []) id r, isJust (markerPidOf n)]

-- | magic, "pid start", stamp, one root per line (UTF-8). True = written.
writeSweepMarker :: FilePath -> MarkerOwner -> Word64 -> [FilePath] -> IO Bool
writeSweepMarker mk (MarkerOwner pid start) stamp roots = do
  r <- try (withFile mk WriteMode $ \h -> do
              hSetEncoding h utf8
              hPutStr h (unlines (markerMagic : (show pid ++ " " ++ show start) : show stamp : roots)))
         :: IO (Either SomeException ())
  pure (either (const False) (const True) r)

readSweepMarker :: FilePath -> IO (Maybe (MarkerOwner, Word64, [FilePath]))
readSweepMarker mk = do
  r <- try (withFile mk ReadMode $ \h -> do
              hSetEncoding h utf8
              s <- hGetContents h
              length s `seq` pure s) :: IO (Either SomeException String)
  pure $ case r of
    Right s -> case map (filter (/= '\r')) (lines s) of
      (m : ow : st : roots)
        | m == markerMagic
        , [ps, ss] <- words ow
        , [(p, "")] <- reads ps, [(o, "")] <- reads ss, [(n, "")] <- reads st
        -> Just (MarkerOwner p o, n, filter (not . null) roots)
      _ -> Nothing
    Left _ -> Nothing

-- | 'staleSweepWith' with the real owner test.
staleSweepAt :: Bool -> FilePath -> IO (Maybe String)
staleSweepAt = staleSweepWith ownerAlive

-- | A marker left by a sealed replay that never reached its end sweep: if its owner is GONE, sweep
-- its roots from its stamp, then remove it (with @doDelete@; without, count only and leave both).
-- If its owner may still be running: touch nothing. An unreadable marker (a crash mid-write) is
-- judged by the PID in its name. Nothing = no marker. The owner test is a parameter only so the
-- selftest's NEG can invert it.
staleSweepWith :: (MarkerOwner -> IO (Bool, String)) -> Bool -> FilePath -> IO (Maybe String)
staleSweepWith alive doDelete mk = do
  ex <- doesFileExist mk
  if not ex then pure Nothing else do
    mm <- readSweepMarker mk
    let name = takeFileName mk
        dropIt = when doDelete $ void (try (removeFile mk) :: IO (Either SomeException ()))
    case mm of
      Nothing -> do
        (live, why) <- maybe (pure (False, "no owner pid in its name"))
                             (\p -> alive (MarkerOwner p 0)) (markerPidOf name)
        if live
          then pure (Just ("[REPLAY-SEAL] stale-check: " ++ name ++ " unreadable, " ++ why ++ ": left alone"))
          else do
            dropIt
            pure (Just ("[REPLAY-SEAL] disk-new=? (stale marker " ++ name ++ " unreadable, " ++ why ++ ", removed)"
                        ++ "  <-- WARN: an earlier sealed replay's cache files were NOT swept"))
      Just (owner, stamp, roots) -> do
        (live, why) <- alive owner
        if live
          then pure (Just ("[REPLAY-SEAL] stale-check: " ++ name ++ " belongs to a RUNNING sealed replay ("
                           ++ why ++ "): not swept"))
          else do
            r <- sealDiskSweep doDelete stamp roots
            dropIt
            pure (Just (sweepLine ("stale: an earlier sealed replay ended before its own sweep; " ++ why) r))

-- ============================================================
-- The viewer's three calls
-- ============================================================

{-# NOINLINE activeGuardRef #-}
activeGuardRef :: IORef (Maybe (Word64, [FilePath]))
activeGuardRef = unsafePerformIO (newIORef Nothing)

-- | A sealed replay opens (Viewer.NetworkReplay.loadReplaySeal): stamp, roots, marker, end sweep
-- armed. The line to print.
replaySealDiskBegin :: IO String
replaySealDiskBegin = do
  stamp <- fileTimeNow
  roots <- sealGuardRootsHere
  writeIORef activeGuardRef (Just (stamp, roots))
  me <- selfOwner
  ok <- writeSweepMarker (sealMarkerFor userBaseDir (moPid me)) me stamp roots
  pure ("[REPLAY-SEAL] disk guard armed on " ++ intercalate "," (map takeFileName roots)
        ++ ": files new or written from now on are deleted when the replay ends"
        ++ (if ok then "" else "  <-- WARN: crash marker not written; a replay that dies before its end leaves its files"))

-- | Process end, AFTER engine shutdown (OpenGirl.hs, last of the frame loop's finally chain): the
-- end sweep, one line, the marker removed (only if it is still this run's). No-op unless a sealed
-- replay armed it.
replaySealDiskEnd :: IO ()
replaySealDiskEnd = do
  m <- atomicModifyIORef' activeGuardRef (\x -> (Nothing, x))
  case m of
    Nothing -> pure ()
    Just (stamp, roots) -> do
      r <- sealDiskSweep True stamp roots
      me <- selfOwner
      let mkPath = sealMarkerFor userBaseDir (moPid me)
      mk <- readSweepMarker mkPath
      when (fmap (\(o, s, _) -> (o, s)) mk == Just (me, stamp)) $
        void (try (removeFile mkPath) :: IO (Either SomeException ()))
      putStrLn (sweepLine "end of replay, after engine shutdown" r)
      hFlush stdout

-- | Process start, BEFORE any cache write of this process and before 'replaySealDiskBegin'
-- (OpenGirl.hs, ahead of the replay activation): sweep what each DEAD sealed replay left; a
-- marker whose owner may still be running is left alone (one line says so).
replaySealStaleSweep :: IO ()
replaySealStaleSweep = do
  mks <- sealMarkersIn userBaseDir
  forM_ mks $ \mk -> do
    ml <- staleSweepAt True mk
    forM_ ml $ \l -> putStrLn l >> hFlush stdout
