{-# LANGUAGE ForeignFunctionInterface #-}
-- | Viewer.CrashMap — crash_phase.bin + crash_state.txt as REAL memory-mapped files (lane-HP 2026-10-30;
-- design memory/lanes/lane-HP_CRASHMAP_DESIGN_2026-10-30.md, Envy ACCEPTED ED55A505).
--
-- Before this module both files were plain NoBuffering Handles: every 'pokePhase' was an hSeek + a 1-byte hPut
-- (SetFilePointerEx + WriteFile behind the Handle MVar) on hs-render, ~40 blocking writes to the kit volume per
-- frame. The 10-30 BoxName hang dumps caught hs-render parked inside that WriteFile while every write to D: was held.
--
-- Now a poke is a store into a mapped, VirtualLock'd page. The view and the file cache share the same physical
-- page, so a reader sees the last store the moment the process dies (AV, TerminateProcess), and the OS writes the
-- dirty page out on its own threads. That is the same durability as the old WriteFile (cache only, no flush).
-- The file + mapping handles are deliberately never closed: the view must outlive any crash; process death
-- closes them.
--
-- Failure is never fatal: one loud [CRASHMAP] line per file, then a malloc'd scratch buffer takes the stores, so
-- only that run's post-mortem file is lost. The crashPhasePtr cell (VEH + hang watchdog) is not this module's.
module Viewer.CrashMap
  ( openCrashMap
  , crashStateBytes
  , renderStateLine
  , writeStateLine
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Unsafe as BU
import Data.Word (Word8, Word32)
import Foreign.C.String (CWString, withCWString)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, ptrToIntPtr)
import System.IO (hFlush, stdout)

foreign import ccall unsafe "CreateFileW"
  c_CreateFileW :: CWString -> Word32 -> Word32 -> Ptr () -> Word32 -> Word32 -> Ptr () -> IO (Ptr ())
foreign import ccall unsafe "CreateFileMappingW"
  c_CreateFileMappingW :: Ptr () -> Ptr () -> Word32 -> Word32 -> Word32 -> CWString -> IO (Ptr ())
foreign import ccall unsafe "MapViewOfFile"
  c_MapViewOfFile :: Ptr () -> Word32 -> Word32 -> Word32 -> CSize -> IO (Ptr ())
foreign import ccall unsafe "VirtualLock"
  c_VirtualLock :: Ptr () -> CSize -> IO CInt
foreign import ccall unsafe "GetLastError"
  c_GetLastError :: IO Word32

-- | crash_state.txt is always this long: one line, space-padded, '\n' last.
crashStateBytes :: Int
crashStateBytes = 64
{-# INLINE crashStateBytes #-}

-- | Map @path@ (created / truncated, @size@ bytes, zero-filled) read-write and lock the view into the working
-- set. Returns the view; on any failure, a zeroed malloc'd scratch buffer of the same size (never fatal).
openCrashMap :: FilePath -> Int -> IO (Ptr Word8)
openCrashMap path size = withCWString path $ \wpath -> do
  h <- c_CreateFileW wpath (genericRead + genericWrite) (shareRead + shareWrite + shareDelete) nullPtr
                     createAlways fileAttributeNormal nullPtr
  if ptrToIntPtr h == invalidHandle
    then failed "CreateFileW"
    else do
      m <- c_CreateFileMappingW h nullPtr pageReadWrite 0 (fromIntegral size) nullPtr
      if m == nullPtr
        then failed "CreateFileMappingW"
        else do
          v <- c_MapViewOfFile m fileMapWrite 0 0 (fromIntegral size)
          if v == nullPtr
            then failed "MapViewOfFile"
            else do
              ok <- c_VirtualLock v (fromIntegral size)
              if ok /= 0
                then say ("[CRASHMAP] mapped file=" ++ path ++ " bytes=" ++ show size ++ " locked=1")
                else do
                  e <- c_GetLastError
                  say ("[CRASHMAP] VirtualLock FAILED file=" ++ path ++ " err=" ++ show e
                       ++ " (continuing unlocked; mapped bytes=" ++ show size ++ ")")
              pure (castPtr v)
  where
    failed step = do
      e <- c_GetLastError
      say ("[CRASHMAP] FAILED file=" ++ path ++ " step=" ++ step ++ " err=" ++ show e
           ++ " -> malloc scratch: no post-mortem file this run (crashPhasePtr cell still feeds VEH + watchdog)")
      p <- mallocBytes size
      fillBytes p 0 size
      pure p
    say s = putStrLn s >> hFlush stdout
    genericRead = 0x80000000; genericWrite = 0x40000000
    shareRead = 1; shareWrite = 2; shareDelete = 4
    createAlways = 2; fileAttributeNormal = 0x80
    pageReadWrite = 0x04; fileMapWrite = 0x0002
    invalidHandle = -1
{-# INLINE openCrashMap #-}

-- | The 64-byte crash_state.txt image of one line: the first 63 chars, space-padded, then '\n'. ASCII input.
renderStateLine :: String -> BS.ByteString
renderStateLine s =
  let body = BS8.pack (take (crashStateBytes - 1) s)
  in BS.concat [body, BS8.replicate (crashStateBytes - 1 - BS.length body) ' ', BS8.singleton '\n']
{-# INLINE renderStateLine #-}

-- | Store one line into a crash_state view (from 'openCrashMap' with 'crashStateBytes'). A memory copy only.
writeStateLine :: Ptr Word8 -> String -> IO ()
writeStateLine view s =
  BU.unsafeUseAsCStringLen (renderStateLine s) $ \(src, n) -> copyBytes view (castPtr src) n
{-# INLINE writeStateLine #-}
