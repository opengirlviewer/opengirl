{-# LANGUAGE ForeignFunctionInterface #-}
-- | LOGQ R1 (lane-MAT 2026-10-30): the Haskell half of engine/logq.cpp (read that header for the mechanism).
--
-- 'logqInit' runs FIRST in main, before any output: fd 1 / fd 2 move onto in-process pipes drained by C++ threads, so
-- no Haskell or C++ writer ever waits on the disk / console / pipe the launcher gave us. Under GHC's POSIX io manager
-- (the one this exe runs: -with-rtsopts has no --io-manager) a Handle on fd 1 is c_safe_write -> ucrt _write on the
-- SAME fd table the engine DLL swapped, so no Handle needs touching. 'logqGuard' proves it at runtime (A3).
--
-- Exit needs nothing here: the engine flushes from the process exit table (GHC's exit and its fatal path both reach
-- exit() after hs_exit has flushed the Handles).
--
-- PIN: logqInit / logqGuard run once at startup on the main thread and force nothing lazy. No sole-forcer domain.
module Logq (logqInit, logqGuard, logqOriginalStdoutHandle) where

import Control.Monad (unless, when)
import Data.Bits (xor)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word32, Word64)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt(..))
import Foreign.Ptr (Ptr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.SubSystem (IoSubSystem(..), ioSubSystem)
import Numeric (showHex)
import System.IO (Handle, hFlush, hPutStrLn, stderr, stdout)
import System.IO.Unsafe (unsafePerformIO)
import qualified Viewer.ReplayProcess as RP

foreign import ccall safe   "Logq_Init"               c_logqInit       :: IO CInt
foreign import ccall unsafe "Logq_OriginalFd"         c_logqOrigFd     :: CInt -> IO CInt
foreign import ccall unsafe "Logq_ProbeArm"           c_logqProbeArm   :: CInt -> Word64 -> IO ()
foreign import ccall safe   "Logq_ProbeWait"          c_logqProbeWait  :: CInt -> Word32 -> IO CInt
foreign import ccall safe   "Logq_ReportBypass"       c_logqBypass     :: CString -> IO ()
foreign import ccall unsafe "Logq_OriginalStdHandle"  c_logqOrigStdH   :: CInt -> IO (Ptr ())

-- | The OS HANDLE that held stdout before LOGQ installed its pipe (the launcher's log file), or nullPtr when the
-- stdout channel is not installed. Read by the crash bundler (BETA row 6) to record this run's log path.
logqOriginalStdoutHandle :: IO (Ptr ())
logqOriginalStdoutHandle = c_logqOrigStdH 1
{-# INLINE logqOriginalStdoutHandle #-}

{-# NOINLINE installedRef #-}
installedRef :: IORef Int
installedRef = unsafePerformIO (newIORef 0)

-- | Install LOGQ on fd 2 + fd 1 and hand the original targets to Viewer.ReplayProcess (children get those, never the
-- pipes). Never call it in worker mode: a worker's stdout is the parent's handshake pipe. Returns the channel count
-- (0 = off: OPENGIRL_LOGQ=0, or no std handles).
logqInit :: IO Int
logqInit = do
  n <- fromIntegral <$> c_logqInit
  writeIORef installedRef n
  -- Under WinIO a UseHandle over a CRT fd is not a native Handle; children then keep the stock Inherit (BYPASS says so).
  when (n > 0 && ioSubSystem == IoPOSIX) $ do
    o1 <- c_logqOrigFd 1
    o2 <- c_logqOrigFd 2
    RP.setLogqOriginalFds o1 o2
  pure n

-- | The WinIO guard (PREREG AMENDMENT A3), after hSetBuffering / hSetEncoding: (i) the io manager must be POSIX;
-- (ii) a nonce written through each Haskell Handle must reach that channel's drain within 2 s. Either failing prints
-- a loud "[LOGQ] BYPASS ..." on the ORIGINAL stderr (repeated with every 60-s [LOGQ] line).
logqGuard :: IO ()
logqGuard = do
  n <- readIORef installedRef
  when (n > 0) $ do
    t <- getMonotonicTimeNSec
    out <- probe stdout 1 "out" (t `xor` 0x6f7574)
    err <- probe stderr 2 "err" (t `xor` 0x657272)
    let reasons = [ "io-manager=native" | ioSubSystem == IoNative ]
               ++ [ "probe=missed ch=out" | out == 0 ]
               ++ [ "probe=missed ch=err" | err == 0 ]
    unless (null reasons) $ withCString (unwords reasons) c_logqBypass
  where
    probe :: Handle -> CInt -> String -> Word64 -> IO CInt
    probe h fd name nonce = do
      c_logqProbeArm fd nonce
      hPutStrLn h ("[LOGQ] probe ch=" ++ name ++ " nonce=" ++ hex16 nonce)
      hFlush h
      c_logqProbeWait fd 2000          -- 1 seen, 0 missed, -1 channel not piped (nothing to prove)
    hex16 w = let s = showHex w "" in replicate (16 - length s) '0' ++ s
