{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.SafeFile -- [SAFEFILE] (lane-HP 2026-11-06, ALPHA MUST F1; design page
-- @memory/lanes/lane-HP_F1F2_SAFEFILE_DESIGN_2026-11-06.md@, Envy [769606] READ OK + GO; sharing ruled by
-- Envy [e743de] the same day).
--
-- == Why
--
-- A GC sync waits for every capability to stop. A thread inside an UNSAFE foreign call keeps its capability until
-- the call returns, so one such call held on a slow volume holds the WHOLE RTS -- hs-render included -- for as long
-- as the volume holds it. The PET-B hang dump 9548 (BoxName D:, a 155 s write hold) caught exactly that: the GC leader
-- in @waitForGcThreads@, three workers parked, and the two missing capabilities held by threads in @NtClose@ under
-- GHC's own @close()@ (@memory/lanes/lane-HP_GCSYNC_WITNESS_2026-11-06.md@).
--
-- Two facts make the usual calls unusable on the cache / small-file writers (read off the master pin, callers.py):
--
-- * every GHC Handle close is base's @c_close@, an UNSAFE call -- so @BS.writeFile@, @LBS.writeFile@, @withFile@,
--   @appendFile@ all end in one;
-- * every Win32-package file wrapper (CreateFile, WriteFile, CloseHandle, DeleteFile, MoveFileEx, GetFileAttributes,
--   CreateDirectory) is UNSAFE too -- so the directory package's @removeFile@ / @renameFile@ /
--   @createDirectoryIfMissing@ hold the capability as well. Its @doesFileExist@ (directory-1.3.9.0, via
--   @getFileMetadata@) is CreateFileW (access 0, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS) +
--   GetFileInformationByHandle + CloseHandle -- not GetFileAttributes -- all unsafe, so it holds it too.
--
-- So this module declares its OWN @ccall safe@ imports (same types as "Viewer.CrashMap"'s) and never touches a GHC
-- Handle. A safe call releases the capability first, so a held volume holds only the calling OS thread.
--
-- == Bytes on disk: unchanged
--
-- Each function writes exactly what the call it replaces wrote (@safe-file-selftest@ checks every payload byte for
-- byte against the old call). Text: a text-mode Handle uses nativeNewlineMode (CRLF on Windows) and the given
-- encoding, so 'textBytes' turns @'\\n'@ into @"\\r\\n"@ and then runs THE SAME 'TextEncoding' through
-- "GHC.Foreign". A character the encoding cannot write throws here before any byte lands (the Handle threw
-- mid-write, leaving a partial file).
--
-- == Sharing (Envy [e743de] ruling) -- a behaviour difference from the old calls, by design
--
-- The old calls opened every file sharing read + write with other processes (GHC 9.12.2 @__hscore_open@ passes
-- @_SH_DENYNO@, HsBase.h:524); only GHC's in-process lock kept a Haskell reader from reading a half-written file.
-- This module takes no GHC lock, so:
--
-- * a whole-file write to a FRESH file opens it exclusively (CREATE_NEW, share 0): a reader opening it mid-write
--   fails (a miss), as an in-process reader did before, and never reads a partial file;
-- * a whole-file write over an EXISTING file opens it in place sharing READ, so a reader that already holds the old
--   file (an AV or backup tool, a viewer) does not turn a save that used to work into a failure;
-- * an append shares READ + WRITE (a log tailer keeps working, as before);
-- * a sharing violation (Win32 32) on any of these opens is logged once per call site and the open is retried
--   sharing read + write + delete, no stricter than the old call. If that fails too, the write throws, as the old
--   call's open would have.
--
-- No engine C++ code opens these files (grep, 2026-11-06), and the mesh / texture worker processes are not spawned.
--
-- == Opt-out
--
-- @OPENGIRL_SAFEFILE=0@ sends every function back to the old call ('Old'), read once. Default ON ('New'). It is also
-- arm A of the 2026-11-06 A/B (the same binary, the old calls).
module Viewer.SafeFile
  ( Mode(..)
  , safeFileMode
  , announce
    -- * Lookups (2026-11-11): an existence check that does not hold the capability
  , doesFileExist
  , zeroTail
  , intactOrEmpty
    -- * Writes (the mode-selected forms; the String is the call site, named in the sharing-violation line)
  , writeStrict
  , writeLazy
  , appendLazy
  , writeText
  , appendText
  , renameReplace
  , logPath
  , remove
  , removeIfExists
  , createDirectoryIfMissing
    -- * Reads (Envy [130957] 2026-11-06): a cache read that fails to open is a disk MISS
  , missOnIOError
  , readMissCount
  , cutFileCount
    -- * test seam (safe-file-selftest): both modes, explicitly
  , writeStrictM
  , writeLazyM
  , appendLazyM
  , writeTextM
  , appendTextM
  , renameReplaceM
  , removeM
  , removeIfExistsM
  , createDirectoryIfMissingM
  , doesFileExistM
  , textBytes
  , lastErrorOfOpen
  , sharingViolationSites
    -- * Free space of a volume, and what a failed write left behind
  , driveFreeAndTotal
  , driveFreeBytes
  , isWriteAfterOpenError
    -- * [F7a] lane-HPFEED 2026-11-29: a file's access time without holding the capability (the disk-cap trim's re-check)
  , getAccessTime
  , getAccessTimeM
  , fileTimeToUTC
    -- * [CFG-STAT] lane-HPSCENE 2026-12-13: a file's last-write time without holding the capability (config watch)
  , getModificationTime
  , getModificationTimeM
    -- * [UPLOAD] 2026-12-22: last-write time and size in one call (the upload window follows the file of a creator)
  , getTimeAndSize
    -- * [UPLOAD] 2026-12-22: a whole file of a creator, up to a limit
  , Capped(..)
  , readAtMost
    -- * [HUDCACHE-RD] H2: safe whole-file read + directory listing
  , ReadFail(..)
  , ReadFileFn
  , safeReadFileFn
  , readStrict
  , readStrictE
  , readStrictEM
  , readStrictVia
  , listDir
  , listDirM
  ) where

import Control.Exception (IOException, SomeException, bracket, catch, fromException, try)
import Control.Monad (void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Unsafe as BSU
import Data.Bits (shiftL, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word8, Word32, Word64)
import Foreign.C.String (CWString, peekCWString, withCWString)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr, ptrToIntPtr)
import Foreign.Storable (peek, peekByteOff)
import qualified GHC.Foreign as GF
import GHC.IO.Encoding (getLocaleEncoding)
import qualified System.Directory as D
import System.Environment (lookupEnv)
import System.FilePath (dropExtension, dropTrailingPathSeparator, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (IOMode(..), TextEncoding, hFlush, hSetEncoding, stdout, withFile)
import System.IO.Error
  ( IOErrorType, alreadyExistsErrorType, doesNotExistErrorType, fullErrorType
  , ioeGetLocation, isDoesNotExistError, mkIOError, permissionErrorType, userErrorType )
import System.IO.Unsafe (unsafePerformIO)

-- ---------------------------------------------------------------------------------------------------------------
-- kernel32, SAFE (the point of the module). GetLastError stays unsafe: it does no I/O, and the RTS's suspend /
-- resume around a safe call preserves the OS thread's last-error value (Schedule.c), so it still reads the error
-- of the call before it. safe-file-selftest case E1 checks that on a real failed open.
-- ---------------------------------------------------------------------------------------------------------------

foreign import ccall safe "CreateFileW"
  c_CreateFileW :: CWString -> Word32 -> Word32 -> Ptr () -> Word32 -> Word32 -> Ptr () -> IO (Ptr ())
foreign import ccall safe "WriteFile"
  c_WriteFile :: Ptr () -> Ptr Word8 -> Word32 -> Ptr Word32 -> Ptr () -> IO CInt
foreign import ccall safe "CloseHandle"
  c_CloseHandle :: Ptr () -> IO CInt
foreign import ccall safe "MoveFileExW"
  c_MoveFileExW :: CWString -> CWString -> Word32 -> IO CInt
foreign import ccall safe "DeleteFileW"
  c_DeleteFileW :: CWString -> IO CInt
-- The project's ONE free-space import (moved here from Viewer.ImportApply, 2026-11-19): the call can wait on a disk,
-- so it is 'safe' like every other call of this module.
foreign import ccall safe "GetDiskFreeSpaceExW"
  c_GetDiskFreeSpaceExW :: CWString -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO CInt
foreign import ccall safe "CreateDirectoryW"
  c_CreateDirectoryW :: CWString -> Ptr () -> IO CInt
foreign import ccall safe "GetFileAttributesW"
  c_GetFileAttributesW :: CWString -> IO Word32
-- [F7a] lane-HPFEED 2026-11-29: GetFileExInfoStandard (0) fills a WIN32_FILE_ATTRIBUTE_DATA from the file's own record.
foreign import ccall safe "GetFileAttributesExW"
  c_GetFileAttributesExW :: CWString -> CInt -> Ptr () -> IO CInt
-- [HUDCACHE-RD] H2 (lane-HPSCENE 2026-12-13): the whole-file read and the directory listing ('readStrict', 'listDir').
foreign import ccall safe "ReadFile"
  c_ReadFile :: ReadFileFn
foreign import ccall safe "FindFirstFileExW"
  c_FindFirstFileExW :: CWString -> CInt -> Ptr () -> CInt -> Ptr () -> Word32 -> IO (Ptr ())
foreign import ccall safe "FindNextFileW"
  c_FindNextFileW :: Ptr () -> Ptr () -> IO CInt
foreign import ccall safe "FindClose"
  c_FindClose :: Ptr () -> IO CInt
foreign import ccall unsafe "GetLastError"
  c_GetLastError :: IO Word32

genericWrite, fileAppendData, createNew, createAlways, openAlways, attrNormal, moveReplaceExisting :: Word32
genericWrite        = 0x40000000
fileAppendData      = 0x00000004
createNew           = 1
createAlways        = 2
openAlways          = 4
attrNormal          = 0x80
moveReplaceExisting = 0x1

shareRead, shareWrite, shareDelete :: Word32
shareRead   = 0x1
shareWrite  = 0x2
shareDelete = 0x4

errFileNotFound, errPathNotFound, errAccessDenied, errSharingViolation, errAlreadyExists, errFileExists :: Word32
errFileNotFound     = 2
errPathNotFound     = 3
errAccessDenied     = 5
errSharingViolation = 32
errAlreadyExists    = 183
errFileExists       = 80

invalidAttributes, attrDirectory :: Word32
invalidAttributes = 0xFFFFFFFF
attrDirectory     = 0x10

-- H2: the read's open, the listing's FindFirstFileExW arguments, its end-of-listing error.
genericRead, openExisting, errNoMoreFiles, findFirstExLargeFetch :: Word32
genericRead           = 0x80000000
openExisting          = 3
errNoMoreFiles        = 18
findFirstExLargeFetch = 2

findExInfoBasic, findExSearchNameMatch :: CInt
findExInfoBasic       = 1   -- no 8.3 short name
findExSearchNameMatch = 0

-- ---------------------------------------------------------------------------------------------------------------
-- Mode
-- ---------------------------------------------------------------------------------------------------------------

-- | 'New' = this module's safe calls (default); 'Old' = the call each site made before.
data Mode = Old | New
  deriving (Eq, Show)

-- | Read once, at first use. @OPENGIRL_SAFEFILE=0@ = 'Old'.
safeFileMode :: Mode
safeFileMode = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SAFEFILE"
  pure (if v == Just "0" then Old else New)
{-# NOINLINE safeFileMode #-}

-- | One startup line, so a log says which arm ran.
announce :: IO ()
announce = do
  putStrLn $ "[SAFEFILE] " ++ (case safeFileMode of
    New -> "ON: cache + small-file writes use safe Win32 calls (opt-out OPENGIRL_SAFEFILE=0)"
    Old -> "OFF (OPENGIRL_SAFEFILE=0): the old Handle / directory calls")
  hFlush stdout

-- | As 'D.doesFileExist': True iff the path names an existing file, not a directory. Mode: 'safeFileMode'.
doesFileExist :: FilePath -> IO Bool
doesFileExist = doesFileExistM safeFileMode
{-# INLINE doesFileExist #-}

-- | [F7a] lane-HPFEED 2026-11-29. The last-access time of a file, or 'Nothing' when it cannot be read.
-- 'New' gives the same value as 'D.getAccessTime': the record's ftLastAccessTime, not the directory
-- listing's copy, which lags. Mode: 'safeFileMode'.
getAccessTime :: FilePath -> IO (Maybe UTCTime)
getAccessTime = getAccessTimeM safeFileMode
{-# INLINE getAccessTime #-}

-- | [CFG-STAT] lane-HPSCENE 2026-12-13. The last-write time of a file, or 'Nothing' when it cannot be read.
-- 'New' gives the same value as 'D.getModificationTime' (config-watch-selftest checks exact equality).
-- Mode: 'safeFileMode'.
getModificationTime :: FilePath -> IO (Maybe UTCTime)
getModificationTime = getModificationTimeM safeFileMode
{-# INLINE getModificationTime #-}

-- | As 'BS.writeFile'. The first argument names the call site (the sharing-violation line).
writeStrict :: String -> FilePath -> BS.ByteString -> IO ()
writeStrict = writeStrictM safeFileMode
{-# INLINE writeStrict #-}

-- | As 'LBS.writeFile'.
writeLazy :: String -> FilePath -> LBS.ByteString -> IO ()
writeLazy = writeLazyM safeFileMode
{-# INLINE writeLazy #-}

-- | As 'LBS.appendFile'.
appendLazy :: String -> FilePath -> LBS.ByteString -> IO ()
appendLazy = appendLazyM safeFileMode
{-# INLINE appendLazy #-}

-- | A whole-file text save, as @withFile p WriteMode (\\h -> hSetEncoding h enc >> hPutStr h t)@; 'Nothing' =
-- the Handle default (the locale encoding).
writeText :: String -> Maybe TextEncoding -> FilePath -> T.Text -> IO ()
writeText = writeTextM safeFileMode
{-# INLINE writeText #-}

-- | As 'writeText', in AppendMode.
appendText :: String -> Maybe TextEncoding -> FilePath -> T.Text -> IO ()
appendText = appendTextM safeFileMode
{-# INLINE appendText #-}

-- | As 'D.renameFile' (MoveFileExW, replace existing).
renameReplace :: FilePath -> FilePath -> IO ()
renameReplace = renameReplaceM safeFileMode
{-# INLINE renameReplace #-}

-- | As 'D.removeFile': a missing file throws.
remove :: FilePath -> IO ()
remove = removeM safeFileMode
{-# INLINE remove #-}

-- | As @doesFileExist p >>= \\e -> when e (removeFile p)@: a missing file (or a directory) is not an error.
removeIfExists :: FilePath -> IO ()
removeIfExists = removeIfExistsM safeFileMode
{-# INLINE removeIfExists #-}

-- | @(bytes free to the caller, size of the volume)@ for the drive that holds a folder; 'Nothing' when the read fails
-- (the folder is missing, the drive is gone). "Free to the caller" counts a disk quota. A 'safe' call: it may be made
-- from any thread but never under a lock another thread needs, and not from hs-render on a per-frame path.
driveFreeAndTotal :: FilePath -> IO (Maybe (Integer, Integer))
driveFreeAndTotal dir = (withCWString dir $ \p -> alloca $ \avail -> alloca $ \total -> do
  ok <- c_GetDiskFreeSpaceExW p avail total nullPtr
  if ok /= 0
    then do a <- peek avail
            t <- peek total
            pure (Just (fromIntegral a, fromIntegral t))
    else pure Nothing)
  `catch` \(_ :: SomeException) -> pure Nothing
{-# INLINE driveFreeAndTotal #-}

-- | Bytes free to the caller on the drive that holds a folder.
driveFreeBytes :: FilePath -> IO (Maybe Integer)
driveFreeBytes dir = fmap fst <$> driveFreeAndTotal dir
{-# INLINE driveFreeBytes #-}

-- | True when a WHOLE-FILE write of this module ('writeStrict', 'writeLazy') failed in its WriteFile, that is AFTER
-- this module's own open had created the file: what is on disk is then a short file of ours. False for a failed open
-- (a sharing violation, access denied): that file, if any, belongs to whoever holds it and must not be deleted.
-- Reads the location 'failWin' stamps on the error; not meaningful for the append calls.
isWriteAfterOpenError :: SomeException -> Bool
isWriteAfterOpenError e = case fromException e :: Maybe IOException of
  Just ioe -> "SafeFile.WriteFile" `isPrefixOf` ioeGetLocation ioe
  Nothing  -> False
{-# INLINE isWriteAfterOpenError #-}

-- | As @'D.createDirectoryIfMissing' True@.
createDirectoryIfMissing :: FilePath -> IO ()
createDirectoryIfMissing = createDirectoryIfMissingM safeFileMode
{-# INLINE createDirectoryIfMissing #-}

-- ---------------------------------------------------------------------------------------------------------------
-- Both modes
-- ---------------------------------------------------------------------------------------------------------------

writeStrictM :: Mode -> String -> FilePath -> BS.ByteString -> IO ()
writeStrictM Old _ p b = BS.writeFile p b
writeStrictM New s p b = withOpen (openWhole "writeStrict" s p) (\h -> writeAll p h b)

writeLazyM :: Mode -> String -> FilePath -> LBS.ByteString -> IO ()
writeLazyM Old _ p b = LBS.writeFile p b
writeLazyM New s p b = withOpen (openWhole "writeLazy" s p) (\h -> mapM_ (writeAll p h) (LBS.toChunks b))

appendLazyM :: Mode -> String -> FilePath -> LBS.ByteString -> IO ()
appendLazyM Old _ p b = LBS.appendFile p b
appendLazyM New s p b = withOpen (openAppend "appendLazy" s p) (\h -> mapM_ (writeAll p h) (LBS.toChunks b))

writeTextM :: Mode -> String -> Maybe TextEncoding -> FilePath -> T.Text -> IO ()
writeTextM Old _ me p t = withFile p WriteMode (\h -> mapM_ (hSetEncoding h) me >> TIO.hPutStr h t)
writeTextM New s me p t = do
  b <- encodingOr me >>= \e -> textBytes e t
  withOpen (openWhole "writeText" s p) (\h -> writeAll p h b)

appendTextM :: Mode -> String -> Maybe TextEncoding -> FilePath -> T.Text -> IO ()
appendTextM Old _ me p t = withFile p AppendMode (\h -> mapM_ (hSetEncoding h) me >> TIO.hPutStr h t)
appendTextM New s me p t = do
  b <- encodingOr me >>= \e -> textBytes e t
  withOpen (openAppend "appendText" s p) (\h -> writeAll p h b)

renameReplaceM :: Mode -> FilePath -> FilePath -> IO ()
renameReplaceM Old a b = D.renameFile a b
renameReplaceM New a b = do
  ok <- withCWString a $ \wa -> withCWString b $ \wb -> c_MoveFileExW wa wb moveReplaceExisting
  when (ok == 0) $ c_GetLastError >>= failWin "renameReplace" a

removeM :: Mode -> FilePath -> IO ()
removeM Old p = D.removeFile p
removeM New p = do
  ok <- withCWString p c_DeleteFileW
  when (ok == 0) $ c_GetLastError >>= failWin "remove" p

removeIfExistsM :: Mode -> FilePath -> IO ()
removeIfExistsM Old p = do
  ex <- D.doesFileExist p
  when ex (D.removeFile p)
removeIfExistsM New p = do
  ok <- withCWString p c_DeleteFileW
  when (ok == 0) $ do
    e <- c_GetLastError
    if e == errFileNotFound || e == errPathNotFound
      then pure ()
      else do
        -- the old doesFileExist answered False for a directory, so the old call did nothing there
        isDir <- isDirectory p
        if e == errAccessDenied && isDir then pure () else failWin "removeIfExists" p e

-- | 'New' = one SAFE GetFileAttributesW: True iff it answers (not INVALID_FILE_ATTRIBUTES) and the directory bit
-- is clear. Any failure answers False, as the old call did (it catches every IOError). Two differences from the
-- old call, neither reachable on the paths it serves (the replay bundle, 2026-11-11):
--
-- * no link follow: a symlink answers its own attributes (the old CreateFileW opened the target). Bundle files
--   are never links.
-- * no @\\\\?\\@ prefix: the old call furnished one so a path past MAX_PATH (260) still resolved; this one does
--   not. Bundle paths are well under 260 characters.
doesFileExistM :: Mode -> FilePath -> IO Bool
doesFileExistM Old p = D.doesFileExist p
doesFileExistM New p = do
  a <- withCWString p c_GetFileAttributesW
  pure (a /= invalidAttributes && (a .&. attrDirectory) == 0)

-- | [F7a] lane-HPFEED 2026-11-29. 'Old' = directory's getAccessTime (an UNSAFE CreateFileW +
-- GetFileInformationByHandle, which holds the capability while a held volume blocks it; the FRZFIX class).
-- 'New' = one SAFE GetFileAttributesExW. It reads the same ftLastAccessTime from the file's own record, and
-- disk-cap-trim-selftest's F7a arm checks the two are exactly equal. Any failure = 'Nothing' (the old one threw).
-- Same two differences as 'doesFileExistM' New (no link follow, no @\\\\?\\@ prefix); cache files are never
-- links, and cache paths are well under 260 characters.
getAccessTimeM :: Mode -> FilePath -> IO (Maybe UTCTime)
getAccessTimeM Old p = do
  r <- try (D.getAccessTime p) :: IO (Either SomeException UTCTime)
  pure (either (const Nothing) Just r)
getAccessTimeM New p =
  -- WIN32_FILE_ATTRIBUTE_DATA, 36 bytes: dwFileAttributes @0, ftCreationTime @4, ftLastAccessTime @12 (low DWORD)
  -- and @16 (high), ftLastWriteTime @20, nFileSizeHigh @28, nFileSizeLow @32.
  allocaBytes 36 $ \buf -> do
    ok <- withCWString p $ \cp -> c_GetFileAttributesExW cp 0 buf
    if ok == 0
      then pure Nothing
      else do
        lo <- peekByteOff buf 12 :: IO Word32
        hi <- peekByteOff buf 16 :: IO Word32
        pure (Just (fileTimeToUTC ((fromIntegral hi `shiftL` 32) .|. fromIntegral lo)))

-- | [CFG-STAT] lane-HPSCENE 2026-12-13 (J1 rank 1 / J5). 'Old' = directory's getModificationTime (the same UNSAFE
-- open + GetFileInformationByHandle family as its getAccessTime above, so a held volume holds the capability and the
-- next GC sync waits for it). 'New' = the same one SAFE GetFileAttributesExW as 'getAccessTimeM', reading
-- ftLastWriteTime (low DWORD @20, high @24) from the file's own record. Any failure = 'Nothing' (the old one threw).
-- Same two differences as 'getAccessTimeM' New: no link follow (a symlinked viewer_config.json would report the
-- LINK's time, so an edit of its target would not hot-reload) and no @\\\\?\\@ prefix (a resolved path past 260
-- characters answers 'Nothing'; config-watch-selftest uses exactly that to tell the two routes apart).
getModificationTimeM :: Mode -> FilePath -> IO (Maybe UTCTime)
getModificationTimeM Old p = do
  r <- try (D.getModificationTime p) :: IO (Either SomeException UTCTime)
  pure (either (const Nothing) Just r)
getModificationTimeM New p =
  allocaBytes 36 $ \buf -> do
    ok <- withCWString p $ \cp -> c_GetFileAttributesExW cp 0 buf
    if ok == 0
      then pure Nothing
      else do
        lo <- peekByteOff buf 20 :: IO Word32
        hi <- peekByteOff buf 24 :: IO Word32
        pure (Just (fileTimeToUTC ((fromIntegral hi `shiftL` 32) .|. fromIntegral lo)))

-- | [UPLOAD] 2026-12-22. When a file was written last and how many bytes it has, from one SAFE GetFileAttributesExW.
-- 'Nothing' = there is no such file, it cannot be reached, or it is a folder. The upload window asks this once a second
-- about the file of a creator, which can lie on a network drive that is asleep. Same two differences as
-- 'getModificationTimeM' New; a model whose path has 260 characters or more
-- cannot be opened (Windows refuses it), and the window says so.
getTimeAndSize :: FilePath -> IO (Maybe (UTCTime, Integer))
getTimeAndSize p = case safeFileMode of
  Old -> either (\(_ :: IOException) -> Nothing) Just <$> try ((,) <$> D.getModificationTime p <*> D.getFileSize p)
  New -> allocaBytes 36 $ \buf -> do
    ok <- withCWString p $ \cp -> c_GetFileAttributesExW cp 0 buf
    if ok == 0 then pure Nothing else do
      let word32At at = peekByteOff buf at :: IO Word32
          both hi lo  = (\h l -> (fromIntegral h `shiftL` 32) .|. fromIntegral l) <$> word32At hi <*> word32At lo :: IO Word64
      attributes <- word32At 0
      written    <- both 24 20
      bytes      <- both 28 32
      pure (if attributes .&. attrDirectory /= 0 then Nothing else Just (fileTimeToUTC written, toInteger bytes))

-- | FILETIME (100 ns since 1601-01-01) -> UTCTime, the same conversion directory's getAccessTime applies on
-- Windows. Moved here from Viewer.DiskCacheCap (its fast walk uses it too), so there is one copy.
fileTimeToUTC :: Word64 -> UTCTime
fileTimeToUTC ft = posixSecondsToUTCTime
  (realToFrac (fromIntegral (toInteger ft - 116444736000000000) / 10000000 :: Rational))

createDirectoryIfMissingM :: Mode -> FilePath -> IO ()
createDirectoryIfMissingM Old p = D.createDirectoryIfMissing True p
createDirectoryIfMissingM New p0
  | null p0   = pure ()   -- the old call: no path components, nothing to create
  | otherwise = go (dropTrailingPathSeparator p0)
  where
    go d = do
      ok <- withCWString d $ \w -> c_CreateDirectoryW w nullPtr
      when (ok == 0) $ do
        e <- c_GetLastError
        if e == errAlreadyExists || e == errFileExists || e == errAccessDenied
          then do
            -- an existing DIRECTORY is the success case (a drive root answers access-denied); a file there is
            -- the old call's error too
            isDir <- isDirectory d
            when (not isDir) $ failWin "createDirectoryIfMissing" d e
          else if e == errPathNotFound && takeDirectory d /= d
            then do
              go (takeDirectory d)
              ok2 <- withCWString d $ \w -> c_CreateDirectoryW w nullPtr
              when (ok2 == 0) $ do
                e2 <- c_GetLastError
                isDir <- isDirectory d
                when (not isDir) $ failWin "createDirectoryIfMissing" d e2
            else failWin "createDirectoryIfMissing" d e

-- ---------------------------------------------------------------------------------------------------------------
-- [HUDCACHE-RD] H2 (lane-HPSCENE 2026-12-13; Envy's AMEND on hudini/H_PREREG_2026-12-13.md): a whole-file read and a
-- directory listing with no GHC Handle and no directory-package call, so a held volume holds only the calling OS
-- thread. Before H2 this module had no read: 'BS.readFile' closes through base's UNSAFE c_close, and
-- 'D.listDirectory' is the Win32 package's UNSAFE FindFirstFile / FindNextFile. Gates: safe-read-selftest G0 (the
-- same bytes / names as the old calls on fixtures) and G5 (a GC completes while a reader is blocked inside this
-- read; NEG: the same read through an UNSAFE ReadFile holds the GC).
-- ---------------------------------------------------------------------------------------------------------------

-- | Why a whole-file read gave no bytes. 'ReadAbsent' = the file or its directory is not there (Win32 2 / 3: the old
-- call's doesNotExist class). 'ReadFailed' = it could not be read (a sharing / lock violation, access denied, a device
-- error, a directory), with the error text.
data ReadFail = ReadAbsent | ReadFailed !String
  deriving (Eq, Show)

-- | kernel32 ReadFile's type. 'readStrictVia' takes one so a selftest can run the SAME read through an UNSAFE import
-- (G5's negative control); this module only ever passes its own safe import.
type ReadFileFn = Ptr () -> Ptr Word8 -> Word32 -> Ptr Word32 -> Ptr () -> IO CInt

-- | This module's own SAFE ReadFile import: the one 'readStrictEM' 'New' reads with. Exported so G5's positive arm
-- can stamp its entry time and run exactly this read ('readStrictVia' a wrapper around it).
safeReadFileFn :: ReadFileFn
safeReadFileFn = c_ReadFile
{-# INLINE safeReadFileFn #-}

-- | As 'BS.readFile', but Nothing when the file is absent or unreadable. Mode: 'safeFileMode'.
readStrict :: FilePath -> IO (Maybe BS.ByteString)
readStrict p = either (const Nothing) Just <$> readStrictE p
{-# INLINE readStrict #-}

-- | 'readStrict' that says why there are no bytes. Mode: 'safeFileMode'.
readStrictE :: FilePath -> IO (Either ReadFail BS.ByteString)
readStrictE = readStrictEM safeFileMode
{-# INLINE readStrictE #-}

-- | 'Old' = 'BS.readFile' (a doesNotExist error = 'ReadAbsent', any other 'IOException' = 'ReadFailed').
-- 'New' = 'readStrictVia' this module's safe ReadFile.
readStrictEM :: Mode -> FilePath -> IO (Either ReadFail BS.ByteString)
readStrictEM Old p = do
  r <- try (BS.readFile p)
  pure $ case r of
    Right bs -> Right bs
    Left (e :: IOException)
      | isDoesNotExistError e -> Left ReadAbsent
      | otherwise             -> Left (ReadFailed (show e))
readStrictEM New p = readStrictVia safeReadFileFn p

-- | Open sharing read + write (the old call's open shared the same: @_SH_DENYNO@, see "Sharing"), read to the end of
-- the file with @rd@ in 64 KiB chunks, close. Every call but @rd@ is this module's safe import. A writer holding the
-- file open sharing READ (this module's in-place rewrite of an existing file) does not stop it; a FRESH file mid-write
-- (share 0) is 'ReadFailed' with Win32 32, where the old call failed too. Same two differences as 'doesFileExistM'
-- New: no @\\\\?\\@ prefix (paths stay under 260 characters), and a link is not followed for the existence answer
-- (the open itself follows it).
readStrictVia :: ReadFileFn -> FilePath -> IO (Either ReadFail BS.ByteString)
readStrictVia rd p =
  bracket (tryOpen genericRead (shareRead .|. shareWrite) openExisting p)
          (either (const (pure ())) (void . c_CloseHandle))
          (\r -> case r of
              Left e
                | e == errFileNotFound || e == errPathNotFound -> pure (Left ReadAbsent)
                | otherwise -> pure (Left (failText "CreateFileW" e))
              Right h -> readToEnd rd h)

-- | ReadFile until it returns 0 bytes (end of file). A failed ReadFile = 'ReadFailed' with its error.
readToEnd :: ReadFileFn -> Ptr () -> IO (Either ReadFail BS.ByteString)
readToEnd rd h = do
  errRef <- newIORef Nothing
  alloca $ \pn -> do
    let go acc = do
          chunk <- BSI.createAndTrim readChunk $ \buf -> do
            ok <- rd h buf (fromIntegral readChunk) pn nullPtr
            if ok == 0
              then do { e <- c_GetLastError; writeIORef errRef (Just e); pure 0 }
              else fromIntegral <$> peek pn
          failed <- readIORef errRef
          case failed of
            Just e -> pure (Left (failText "ReadFile" e))
            Nothing
              | BS.null chunk -> pure (Right (BS.concat (reverse acc)))
              | otherwise     -> go (chunk : acc)
    go []
  where
    readChunk = 65536 :: Int

-- | What 'readAtMost' found.
data Capped = CappedWhole !BS.ByteString | CappedTooLong !Integer

-- | [UPLOAD] 2026-12-22. A whole file, unless it is longer than @most@ bytes: its size is asked before any memory is taken, and
-- not one byte more than this size is read. For files that belong to somebody's work and can lie anywhere:
--
-- * every call is SAFE, so a drive that is asleep holds only this thread;
-- * the file is shared for reading, writing AND deleting, so the program that saves it again meanwhile (Blender, or one that
--   writes a new file and gives it the old name) never fails because of us;
-- * a file that has grown since is cut at the old size, one that has shrunk gives what is there. The upload window looks at the
--   time and the size again afterwards and reads it once more;
-- * a folder, a file that is not there and a path of more than 260 characters are 'ReadAbsent'.
readAtMost :: Int -> FilePath -> IO (Either ReadFail Capped)
readAtMost most p = case safeFileMode of
  Old -> either (\e -> Left (if isDoesNotExistError e then ReadAbsent else ReadFailed (show e))) Right <$> try (do
    size <- D.getFileSize p
    if size > toInteger most then pure (CappedTooLong size) else CappedWhole . BS.take most <$> BS.readFile p)
  New -> getTimeAndSize p >>= \found -> case found of
    Nothing -> pure (Left ReadAbsent)
    Just (_, size)
      | size > toInteger most -> pure (Right (CappedTooLong size))
      | otherwise -> bracket (tryOpen genericRead (shareRead .|. shareWrite .|. shareDelete) openExisting p)
                             (either (const (pure ())) (void . c_CloseHandle))
                             (either (pure . Left . failText "CreateFileW") (readUpTo (fromInteger size)))

-- | So many bytes, or fewer when the file ends before. One buffer for all of it, filled in steps, so that a thread that is told
-- to stop does so between two of them.
readUpTo :: Int -> Ptr () -> IO (Either ReadFail Capped)
readUpTo size h = do
  errRef <- newIORef Nothing
  bytes <- alloca $ \pn -> BSI.createAndTrim size $ \buf ->
    let go at
          | at >= size = pure at
          | otherwise  = do
              ok <- c_ReadFile h (buf `plusPtr` at) (fromIntegral (min step (size - at))) pn nullPtr
              if ok == 0
                then do { e <- c_GetLastError; writeIORef errRef (Just e); pure 0 }
                else peek pn >>= \n -> if n == 0 then pure at else go (at + fromIntegral n)
    in go 0
  maybe (Right (CappedWhole bytes)) (Left . failText "ReadFile") <$> readIORef errRef
  where step = 4194304 :: Int

-- | As 'D.listDirectory' (every name but @.@ and @..@, in the order FindNextFile gives them, as the old call's), but
-- Nothing where the old call threw: a missing directory, a file, an unreadable one. Mode: 'safeFileMode'.
listDir :: FilePath -> IO (Maybe [FilePath])
listDir = listDirM safeFileMode
{-# INLINE listDir #-}

-- | 'Old' = 'D.listDirectory' (an 'IOException' = Nothing). 'New' = safe FindFirstFileExW / FindNextFileW /
-- FindClose. No @\\\\?\\@ prefix (as 'readStrictVia').
listDirM :: Mode -> FilePath -> IO (Maybe [FilePath])
listDirM Old d = do
  r <- try (D.listDirectory d)
  pure (either (\(_ :: IOException) -> Nothing) Just r)
listDirM New d
  | null d    = pure Nothing   -- the old call: "" names no directory
  | otherwise =
      -- WIN32_FIND_DATAW, 592 bytes: dwFileAttributes @0, 3 FILETIMEs @4, nFileSizeHigh/Low @28/@32, 2 reserved
      -- DWORDs @36/@40, cFileName WCHAR[260] @44, cAlternateFileName WCHAR[14] @564.
      allocaBytes 592 $ \fd ->
        bracket (do h <- withCWString (d </> "*") $ \w ->
                          c_FindFirstFileExW w findExInfoBasic fd findExSearchNameMatch nullPtr findFirstExLargeFetch
                    e <- if ptrToIntPtr h == -1 then c_GetLastError else pure 0
                    pure (h, e))
                (\(h, _) -> when (ptrToIntPtr h /= -1) (void (c_FindClose h)))
                (\(h, e) -> if ptrToIntPtr h /= -1 then go h fd []
                            else if e == errFileNotFound   -- 2 = no entry at all: empty only if d IS a directory
                              then (\isDir -> if isDir then Just [] else Nothing) <$> isDirectory d
                              else pure Nothing)
  where
    go h fd acc = do
      n <- peekCWString (fd `plusPtr` 44)
      let acc' = if n == "." || n == ".." then acc else n : acc
      ok <- c_FindNextFileW h fd
      if ok /= 0 then go h fd acc' else do
        e <- c_GetLastError
        pure (if e == errNoMoreFiles then Just (reverse acc') else Nothing)

failText :: String -> Word32 -> ReadFail
failText fn e = ReadFailed ("SafeFile." ++ fn ++ ": Win32 error " ++ show e)

-- ---------------------------------------------------------------------------------------------------------------
-- Opens (see "Sharing" in the module header)
-- ---------------------------------------------------------------------------------------------------------------

-- | Open, run, close ('bracket': a failed write still closes).
withOpen :: IO (Ptr ()) -> (Ptr () -> IO a) -> IO a
withOpen open act = bracket open (void . c_CloseHandle) act

-- | A whole-file write's open: a fresh file exclusively; an existing one in place, sharing read.
openWhole :: String -> String -> FilePath -> IO (Ptr ())
openWhole fn site p = do
  r <- tryOpen genericWrite 0 createNew p
  case r of
    Right h -> pure h
    Left e
      | e == errFileExists -> openShared fn site p genericWrite shareRead createAlways
      | otherwise          -> failWin fn p e

-- | An append's open: sharing read + write, as before.
openAppend :: String -> String -> FilePath -> IO (Ptr ())
openAppend fn site p = openShared fn site p fileAppendData (shareRead .|. shareWrite) openAlways

-- | Open with @share@; on a sharing violation, retry sharing read + write + delete and log it once per site.
openShared :: String -> String -> FilePath -> Word32 -> Word32 -> Word32 -> IO (Ptr ())
openShared fn site p access share disposition = do
  r <- tryOpen access share disposition p
  case r of
    Right h -> pure h
    Left e
      | e == errSharingViolation -> do
          r2 <- tryOpen access (shareRead .|. shareWrite .|. shareDelete) disposition p
          noteSharing site fn p (either Just (const Nothing) r2)
          either (failWin fn p) pure r2
      | otherwise -> failWin fn p e

tryOpen :: Word32 -> Word32 -> Word32 -> FilePath -> IO (Either Word32 (Ptr ()))
tryOpen access share disposition p = do
  h <- withCWString p $ \w -> c_CreateFileW w access share nullPtr disposition attrNormal nullPtr
  if ptrToIntPtr h == -1 then Left <$> c_GetLastError else pure (Right h)

-- | A path as the log file may show it (people send us that file). A chat log or export has the person's or group's
-- name in its file name: @im_Jane Doe_2026-12-21.log@ prints as @im_(name).log@. Every other path is unchanged.
logPath :: FilePath -> FilePath
logPath p = case [ pre | pre <- ["im_", "chat_"], take (length pre) file == pre, named (dropExtension (drop (length pre) file)) ] of
  pre : _ -> take (length p - length file) p ++ pre ++ "(name)" ++ takeExtension file
  []      -> p
  where
    file = takeFileName p
    named s = s /= "history" && any (`notElem` ("0123456789-" :: String)) s   -- im_history.txt, chat_2026-12-21.log

-- | Call sites a sharing violation was logged for: one line per site per process.
sharingLogged :: IORef [String]
sharingLogged = unsafePerformIO (newIORef [])
{-# NOINLINE sharingLogged #-}

noteSharing :: String -> String -> FilePath -> Maybe Word32 -> IO ()
noteSharing site fn p retryErr = do
  first <- atomicModifyIORef' sharingLogged (\ss -> if site `elem` ss then (ss, False) else (site : ss, True))
  when first $ do
    putStrLn ("[SAFEFILE] sharing violation (Win32 32) at " ++ site ++ " (" ++ fn ++ " " ++ logPath p
              ++ "): another handle holds the file; retried sharing read+write+delete, no stricter than the old"
              ++ " call: " ++ maybe "OK, written" (\e -> "FAILED Win32 " ++ show e ++ ", the write throws") retryErr
              ++ " (logged once per site)")
    hFlush stdout

-- | The call sites a sharing violation has been logged for (safe-file-selftest).
sharingViolationSites :: IO [String]
sharingViolationSites = readIORef sharingLogged

-- ---------------------------------------------------------------------------------------------------------------
-- Cache reads (Envy [130957] ruling, 2026-11-06)
-- ---------------------------------------------------------------------------------------------------------------

-- | Run a cache-file read; an 'IOException' from it becomes @miss@ (the caller's re-download branch), logged.
--
-- A fresh file is written in place under share 0 (see "Sharing"), so a reader that opens it mid-write -- another
-- viewer on the same cache dir, or another thread of this one -- is refused (Win32 32). The old calls threw there
-- too in-process (GHC's own lock); across processes the old reader got the partial bytes. A file evicted between the
-- caller's exists check and this open throws the same way. Each is a MISS that re-fetches, never a fetch failure
-- ('markFailed') or a throw out of the fetch. Only 'IOException' is caught: an async exception (a killed fetch thread)
-- still propagates. Not mode-selected: the opt-out restores the old writes; this read was a throw under both.
-- Logged per event for the first 20 in a process, then every 100th with the running count ('readMissCount').
missOnIOError :: String -> FilePath -> a -> IO a -> IO a
missOnIOError site p miss act = do
  r <- try act
  case r of
    Right v -> pure v
    Left e -> do
      n <- atomicModifyIORef' readMisses (\k -> (k + 1, k + 1))
      when (n <= 20 || n `mod` 100 == 0) $ do
        putStrLn ("[SAFEFILE] cache read failed at " ++ site ++ " (" ++ p ++ "): " ++ show (e :: IOException)
                  ++ " -> disk miss, re-fetch (#" ++ show n ++ (if n == 20 then "; from here every 100th" else "") ++ ")")
        hFlush stdout
      pure miss

readMisses :: IORef Int
readMisses = unsafePerformIO (newIORef 0)
{-# NOINLINE readMisses #-}

-- | How many cache reads 'missOnIOError' turned into a miss in this process (safe-file-selftest).
readMissCount :: IO Int
readMissCount = readIORef readMisses

-- ---------------------------------------------------------------------------------------------------------------
-- internals
-- ---------------------------------------------------------------------------------------------------------------

-- | The bytes a text-mode Handle with encoding @enc@ writes for @t@ on Windows: every @'\\n'@ becomes @"\\r\\n"@
-- (nativeNewlineMode), then @enc@'s own encoder.
textBytes :: TextEncoding -> T.Text -> IO BS.ByteString
textBytes enc t = GF.withCStringLen enc (crlf (T.unpack t)) BS.packCStringLen
  where
    crlf = concatMap (\c -> if c == '\n' then "\r\n" else [c])

encodingOr :: Maybe TextEncoding -> IO TextEncoding
encodingOr = maybe getLocaleEncoding pure

isDirectory :: FilePath -> IO Bool
isDirectory p = do
  a <- withCWString p c_GetFileAttributesW
  pure (a /= invalidAttributes && (a .&. attrDirectory) /= 0)

-- | The Win32 error of a failed open-for-write of @p@ (0 = it opened; the file is then closed, and left as
-- CREATE_ALWAYS made it). Test seam for case E1: GetLastError read across a safe call.
lastErrorOfOpen :: FilePath -> IO Word32
lastErrorOfOpen p = do
  h <- withCWString p $ \w -> c_CreateFileW w genericWrite 0 nullPtr createAlways attrNormal nullPtr
  if ptrToIntPtr h == -1 then c_GetLastError else c_CloseHandle h >> pure 0

-- | Write every byte (WriteFile may write less than asked; loop). An empty string writes nothing.
writeAll :: FilePath -> Ptr () -> BS.ByteString -> IO ()
writeAll p h bs = BSU.unsafeUseAsCStringLen bs $ \(cp, n) -> alloca $ \pw -> go (castPtr cp) n pw
  where
    go :: Ptr Word8 -> Int -> Ptr Word32 -> IO ()
    go _ 0 _ = pure ()
    go ptr n pw = do
      let k = min n 0x40000000
      ok <- c_WriteFile h ptr (fromIntegral k) pw nullPtr
      if ok == 0
        then c_GetLastError >>= failWin "WriteFile" p
        else do
          w <- fromIntegral <$> peek pw
          if w <= 0 then failWin "WriteFile (0 bytes written)" p 29 else go (ptr `plusPtr` w) (n - w) pw

failWin :: String -> FilePath -> Word32 -> IO a
failWin fn p e = ioError (mkIOError (errType e) ("SafeFile." ++ fn ++ ": Win32 error " ++ show e) Nothing (Just p))

-- | The class the old call's error had: Win32 -> errno (the CRT's / Win32 package's mapping) -> IOErrorType.
errType :: Word32 -> IOErrorType
errType e
  | e == errFileNotFound || e == errPathNotFound = doesNotExistErrorType
  | e == errAlreadyExists || e == errFileExists  = alreadyExistsErrorType
  | e == errAccessDenied                         = permissionErrorType
  | e == errSharingViolation || e == 33          = permissionErrorType     -- sharing / lock violation -> EACCES
  | e == 112 || e == 39                          = fullErrorType           -- disk full / handle disk full
  | otherwise                                    = userErrorType

-- | The last bytes of a cache file are all zero: the PC lost power before Windows had written the data. The file then has
-- its full length, and what was not written reads as zeros. A mesh from the server never ends like that: of the 28,319 in
-- our recordings and one cache none ends in more than one zero. Some tiny textures do: they are filled up with zeros
-- behind their end mark (FF D9, which can't occur inside the picture data), and are whole.
{-# INLINE zeroTail #-}
zeroTail :: BS.ByteString -> Bool
zeroTail d = BS.all (== 0) (BS.takeEnd 64 d) && not (endMark `BS.isSuffixOf` BS.dropWhileEnd (== 0) d)
  where endMark = BS.pack [0xFF, 0xD9]

-- | The bytes of a cache file, or none when it lost its end ('zeroTail'): then it counts as no file and is fetched again.
-- Logged like 'missOnIOError': the first 20 in a process, then every 100th. A file that is broken in this way on the
-- server too (1 of the 24,429 textures in our recordings) is never a hit and is downloaded each time it is read from the
-- disk. That is harmless; if one ever loops, the log shows the same path again and again.
-- Here and not in Viewer.MeshCache: mesh-hit-selftest links that module's two readers without the engine.
intactOrEmpty :: String -> FilePath -> BS.ByteString -> IO BS.ByteString
intactOrEmpty site p d
  | BS.null d || not (zeroTail d) = pure d   -- no bytes = no file: a miss, but nothing is damaged
  | otherwise = do
      n <- atomicModifyIORef' cutFiles (\k -> (k + 1, k + 1))
      when (n <= 20 || n `mod` 100 == 0) $ do
        putStrLn ("[SAFEFILE] cache file lost its end at " ++ site ++ " (" ++ p ++ "): the last of its "
                  ++ show (BS.length d) ++ " bytes are zeros -> disk miss, re-fetch (#" ++ show n
                  ++ (if n == 20 then "; from here every 100th" else "") ++ ")")
        hFlush stdout
      pure BS.empty

cutFiles :: IORef Int
cutFiles = unsafePerformIO (newIORef 0)
{-# NOINLINE cutFiles #-}

-- | How many cache files 'intactOrEmpty' refused in this process (mesh-hit-selftest).
cutFileCount :: IO Int
cutFileCount = readIORef cutFiles
