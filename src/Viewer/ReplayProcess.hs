{-# LANGUAGE CPP #-}
module Viewer.ReplayProcess
  ( module Base
  , callCommand
  , callProcess
  , createProcess
  , createProcess_
  , readCreateProcess
  , readCreateProcessWithExitCode
  , readProcess
  , readProcessWithExitCode
  , runCommand
  , runInteractiveCommand
  , runInteractiveProcess
  , runProcess
  , spawnCommand
  , spawnProcess
  , rawSystem
  , system
  , withCreateProcess
  , setLogqOriginalFds
    -- * A console with no window
  , NoWindowProcess
  , spawnNoWindow
  , getNoWindowExitCode
  , windowsCommandLine
  ) where

import Control.Exception (SomeException, finally, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Foreign.C.Types (CInt(..))
#if defined(mingw32_HOST_OS)
import Data.Int (Int32)
import Data.Word (Word32)
import Foreign.C.String (CWString, withCWString)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Utils (fillBytes, maybeWith)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek, peekByteOff, pokeByteOff)
#endif
import GHC.IO.Device (IODeviceType(Stream))
import GHC.IO.Handle.FD (fdToHandle')
import System.Exit (ExitCode(..))
import System.IO (Handle, IOMode(WriteMode), hClose, stdin, stdout, stderr)
import System.IO.Error (ioeSetErrorString, mkIOError, userErrorType)
import System.IO.Unsafe (unsafePerformIO)
import System.Process as Base hiding
  ( callCommand, callProcess, createProcess, createProcess_
  , rawSystem, readCreateProcess, readCreateProcessWithExitCode, readProcess
  , readProcessWithExitCode, runCommand, runInteractiveCommand
  , runInteractiveProcess, runProcess, spawnCommand, spawnProcess, system
  , withCreateProcess
  )
import qualified System.Process as Raw
import Viewer.ReplayEgressPolicy (guardEgress)

-- ---------------------------------------------------------------------------
-- LOGQ R1 (lane-MAT 2026-10-30): children get the ORIGINAL stdout / stderr.
--
-- engine/logq.cpp moves fd 1 / fd 2 onto in-process pipes (app/Logq.hs, first thing in main). Those pipe ends are
-- non-inheritable, and `Inherit` would hand a child GetStdHandle = the pipe: an invalid handle in the child, or, if it
-- ever were inheritable, a write end that keeps the drain alive past our exit. So every std_out / std_err = Inherit
-- that goes through this module becomes UseHandle over a fresh _dup of the original target (the file, pipe or console
-- the launcher gave us), closed again once the spawn is done. Before Logq registers (worker processes, OPENGIRL_LOGQ=0,
-- the WinIO io manager, selftests) the IORef is Nothing and every call is exactly the stock one.
-- ---------------------------------------------------------------------------

{-# NOINLINE logqOriginalFdsRef #-}
logqOriginalFdsRef :: IORef (Maybe (CInt, CInt))
logqOriginalFdsRef = unsafePerformIO (newIORef Nothing)

-- | Called once by app/Logq.hs after Logq_Init: the CRT fds holding fd 1's and fd 2's original targets (-1 = that
-- channel is not piped).
setLogqOriginalFds :: CInt -> CInt -> IO ()
{-# INLINE setLogqOriginalFds #-}
setLogqOriginalFds o1 o2 = writeIORef logqOriginalFdsRef (Just (o1, o2))

foreign import ccall unsafe "_dup" c_dup :: CInt -> IO CInt

withLogqStd :: Raw.CreateProcess -> (Raw.CreateProcess -> IO a) -> IO a
withLogqStd cp act = do
  m <- readIORef logqOriginalFdsRef
  case m of
    Nothing -> act cp
    Just (o1, o2) -> do
      (out', h1) <- swapInherit o1 (Raw.std_out cp)
      (err', h2) <- swapInherit o2 (Raw.std_err cp)
      act cp { Raw.std_out = out', Raw.std_err = err' }
        `finally` mapM_ closeQuiet (maybe [] pure h1 ++ maybe [] pure h2)
  where
    swapInherit o Raw.Inherit | o >= 0 = do
      fd <- c_dup o
      if fd < 0
        then pure (Raw.Inherit, Nothing)
        else do
          -- Stream: no fstat and no Handle lock-table entry (two spawns at once must not collide on one file).
          h <- fdToHandle' fd (Just Stream) False "<logq-original>" WriteMode True
          pure (Raw.UseHandle h, Just h)
    swapInherit _ s = pure (s, Nothing)
    closeQuiet h = (try (hClose h) :: IO (Either SomeException ())) >> pure ()

-- The stock functions, rebuilt over a CreateProcess so withLogqStd can see their std streams (process-1.6 shapes).

closeCallerHandle :: Maybe Handle -> IO ()
closeCallerHandle (Just h) | h /= stdin && h /= stdout && h /= stderr = hClose h
closeCallerHandle _ = pure ()

failedProcess :: String -> String -> [String] -> Int -> IO a
failedProcess fun cmd args r =
  ioError (mkIOError userErrorType fun Nothing Nothing
             `ioeSetErrorString` (cmd ++ concatMap ((' ' :) . show) args ++ " (exit " ++ show r ++ "): failed"))

waitCreated :: String -> Raw.CreateProcess -> IO ExitCode
waitCreated fun cp = withLogqStd cp $ \cp' -> do
  (_, _, _, ph) <- Raw.createProcess_ fun cp'
  Raw.waitForProcess ph

spawnCreated :: String -> Raw.CreateProcess -> IO Raw.ProcessHandle
spawnCreated fun cp = withLogqStd cp $ \cp' -> do
  (_, _, _, ph) <- Raw.createProcess_ fun cp'
  pure ph

callCommand :: String -> IO ()
{-# INLINE callCommand #-}
callCommand command = guardEgress "process.create" $ do
  r <- waitCreated "callCommand" (Raw.shell command) { Raw.delegate_ctlc = True }
  case r of
    ExitSuccess -> pure ()
    ExitFailure n -> failedProcess "callCommand" command [] n

callProcess :: FilePath -> [String] -> IO ()
{-# INLINE callProcess #-}
callProcess command args = guardEgress "process.create" $ do
  r <- waitCreated "callProcess" (Raw.proc command args) { Raw.delegate_ctlc = True }
  case r of
    ExitSuccess -> pure ()
    ExitFailure n -> failedProcess "callProcess" command args n

createProcess
  :: Raw.CreateProcess
  -> IO (Maybe Handle, Maybe Handle, Maybe Handle, Raw.ProcessHandle)
{-# INLINE createProcess #-}
createProcess cp = guardEgress "process.create" (withLogqStd cp Raw.createProcess)

createProcess_
  :: String
  -> Raw.CreateProcess
  -> IO (Maybe Handle, Maybe Handle, Maybe Handle, Raw.ProcessHandle)
{-# INLINE createProcess_ #-}
createProcess_ label cp =
  guardEgress "process.create" (withLogqStd cp (Raw.createProcess_ label))

readCreateProcess :: Raw.CreateProcess -> String -> IO String
{-# INLINE readCreateProcess #-}
readCreateProcess cp input =
  guardEgress "process.create" (withLogqStd cp (\cp' -> Raw.readCreateProcess cp' input))

readCreateProcessWithExitCode
  :: Raw.CreateProcess -> String -> IO (ExitCode, String, String)
{-# INLINE readCreateProcessWithExitCode #-}
readCreateProcessWithExitCode cp input =
  guardEgress "process.create" (withLogqStd cp (\cp' -> Raw.readCreateProcessWithExitCode cp' input))

readProcess :: FilePath -> [String] -> String -> IO String
{-# INLINE readProcess #-}
readProcess command args input = readCreateProcess (Raw.proc command args) input

readProcessWithExitCode
  :: FilePath -> [String] -> String -> IO (ExitCode, String, String)
{-# INLINE readProcessWithExitCode #-}
readProcessWithExitCode command args input =
  guardEgress "process.create" (Raw.readProcessWithExitCode command args input)

runCommand :: String -> IO Raw.ProcessHandle
{-# INLINE runCommand #-}
runCommand command = guardEgress "process.create" (spawnCreated "runCommand" (Raw.shell command))

runInteractiveCommand
  :: String -> IO (Handle, Handle, Handle, Raw.ProcessHandle)
{-# INLINE runInteractiveCommand #-}
runInteractiveCommand command =
  guardEgress "process.create" (Raw.runInteractiveCommand command)

runInteractiveProcess
  :: FilePath
  -> [String]
  -> Maybe FilePath
  -> Maybe [(String, String)]
  -> IO (Handle, Handle, Handle, Raw.ProcessHandle)
{-# INLINE runInteractiveProcess #-}
runInteractiveProcess command args cwd env =
  guardEgress "process.create" (Raw.runInteractiveProcess command args cwd env)

runProcess
  :: FilePath
  -> [String]
  -> Maybe FilePath
  -> Maybe [(String, String)]
  -> Maybe Handle
  -> Maybe Handle
  -> Maybe Handle
  -> IO Raw.ProcessHandle
{-# INLINE runProcess #-}
runProcess command args cwd env mIn mOut mErr = guardEgress "process.create" $ do
  let std = maybe Raw.Inherit Raw.UseHandle
  ph <- spawnCreated "runProcess" (Raw.proc command args)
          { Raw.cwd = cwd, Raw.env = env
          , Raw.std_in = std mIn, Raw.std_out = std mOut, Raw.std_err = std mErr }
  -- runProcess's contract: the Handles passed in are closed (std handles excepted).
  mapM_ closeCallerHandle [mIn, mOut, mErr]
  pure ph

spawnCommand :: String -> IO Raw.ProcessHandle
{-# INLINE spawnCommand #-}
spawnCommand command = guardEgress "process.create" (spawnCreated "spawnCommand" (Raw.shell command))

spawnProcess :: FilePath -> [String] -> IO Raw.ProcessHandle
{-# INLINE spawnProcess #-}
spawnProcess command args =
  guardEgress "process.create" (spawnCreated "spawnProcess" (Raw.proc command args))

rawSystem :: String -> [String] -> IO ExitCode
{-# INLINE rawSystem #-}
rawSystem command args =
  guardEgress "process.create" (waitCreated "rawSystem" (Raw.proc command args) { Raw.delegate_ctlc = True })

system :: String -> IO ExitCode
{-# INLINE system #-}
system command =
  guardEgress "process.create" (waitCreated "system" (Raw.shell command) { Raw.delegate_ctlc = True })

withCreateProcess
  :: Raw.CreateProcess
  -> (Maybe Handle
      -> Maybe Handle
      -> Maybe Handle
      -> Raw.ProcessHandle
      -> IO a)
  -> IO a
{-# INLINE withCreateProcess #-}
withCreateProcess cp action =
  guardEgress "process.create" (withLogqStd cp (\cp' -> Raw.withCreateProcess cp' action))

-- ---------------------------------------------------------------------------
-- [SUITE-NOWIN] A child whose console has NO window (CREATE_NO_WINDOW).
--
-- System.Process can start a console program three ways from here: with its own visible console
-- (create_new_console), sharing ours, or DETACHED (detach_console). The Suite window is a GUI process with no
-- console, so the second also opens a visible one, and a DETACHED powershell.exe exits 0 without running its script
-- (found on the real exe, 12-15). CREATE_NO_WINDOW gives the child a real console that is never shown: the script
-- runs, its output goes nowhere, and the windows it opens itself (a terminal, the viewer) appear as usual.
-- No handle is inherited (bInheritHandles = FALSE) and no std handles are passed: the child's std handles are its
-- own hidden console's, so LOGQ's pipes (above) never reach it. The same process.create guard as every spawn here.
-- Exit code: polled, never waited on (the Suite's frame loop asks once a frame).
-- Not Windows: a plain spawn (there is no console window to hide), so callers need no #if of their own.
-- ---------------------------------------------------------------------------

#if defined(mingw32_HOST_OS)
-- | A started child. The process HANDLE while it runs; its exit code once seen (the handle is then closed).
newtype NoWindowProcess = NoWindowProcess (IORef (Either (Ptr ()) ExitCode))

foreign import ccall safe "CreateProcessW"
  c_CreateProcessW :: CWString -> CWString -> Ptr () -> Ptr () -> CInt -> Word32 -> Ptr () -> CWString
                   -> Ptr () -> Ptr () -> IO CInt
foreign import ccall unsafe "GetLastError" c_nwGetLastError :: IO Word32
foreign import ccall unsafe "WaitForSingleObject" c_nwWaitForSingleObject :: Ptr () -> Word32 -> IO Word32
foreign import ccall unsafe "GetExitCodeProcess" c_nwGetExitCodeProcess :: Ptr () -> Ptr Word32 -> IO CInt
foreign import ccall unsafe "CloseHandle" c_nwCloseHandle :: Ptr () -> IO CInt

-- | Start @exe args@ (cwd = the first argument, if given) with a console that has no window. Throws an IOError
-- naming the Windows error code when CreateProcessW refuses.
spawnNoWindow :: Maybe FilePath -> FilePath -> [String] -> IO NoWindowProcess
{-# INLINE spawnNoWindow #-}
spawnNoWindow dir exe args = guardEgress "process.create" $
  -- lpCommandLine must be writable (CreateProcessW may edit it in place): withCWString's buffer is ours.
  withCWString (windowsCommandLine (exe : args)) $ \cmdW ->
  maybeWith withCWString dir $ \dirW ->
  allocaBytes startupInfoSize $ \si ->
  allocaBytes processInfoSize $ \pinfo -> do
    fillBytes si 0 startupInfoSize
    pokeByteOff si 0 (fromIntegral startupInfoSize :: Word32)     -- STARTUPINFOW.cb; nothing else set
    fillBytes pinfo 0 processInfoSize
    ok <- c_CreateProcessW nullPtr cmdW nullPtr nullPtr 0 createNoWindow nullPtr dirW si pinfo
    if ok == 0
      then do
        err <- c_nwGetLastError
        ioError (mkIOError userErrorType "spawnNoWindow" Nothing Nothing
                   `ioeSetErrorString` (exe ++ ": CreateProcessW failed, Windows error " ++ show err))
      else do
        hProcess <- peekByteOff pinfo 0 :: IO (Ptr ())
        hThread <- peekByteOff pinfo 8 :: IO (Ptr ())
        _ <- c_nwCloseHandle hThread
        NoWindowProcess <$> newIORef (Left hProcess)
  where
    startupInfoSize = 104      -- sizeof(STARTUPINFOW), x64
    processInfoSize = 24       -- sizeof(PROCESS_INFORMATION), x64: hProcess, hThread, dwProcessId, dwThreadId
    createNoWindow = 0x08000000 :: Word32

-- | 'Nothing' while it runs; its exit code once it has ended (asked again: the same code, no system call).
getNoWindowExitCode :: NoWindowProcess -> IO (Maybe ExitCode)
{-# INLINE getNoWindowExitCode #-}
getNoWindowExitCode (NoWindowProcess ref) = do
  st <- readIORef ref
  case st of
    Right code -> pure (Just code)
    Left h -> do
      w <- c_nwWaitForSingleObject h 0
      if w == 258                                                    -- WAIT_TIMEOUT: still running
        then pure Nothing
        else do
          code <- if w /= 0                                          -- not WAIT_OBJECT_0: the handle is unusable
            then pure (ExitFailure (-1))
            else alloca $ \cp -> do
              okCode <- c_nwGetExitCodeProcess h cp
              n <- peek cp
              pure $ if okCode == 0 then ExitFailure (-1)
                     else if n == 0 then ExitSuccess
                     else ExitFailure (fromIntegral (fromIntegral n :: Int32))
          _ <- c_nwCloseHandle h
          writeIORef ref (Right code)
          pure (Just code)
#else
newtype NoWindowProcess = NoWindowProcess Raw.ProcessHandle

spawnNoWindow :: Maybe FilePath -> FilePath -> [String] -> IO NoWindowProcess
{-# INLINE spawnNoWindow #-}
spawnNoWindow dir exe args =
  guardEgress "process.create" (NoWindowProcess <$> spawnCreated "spawnNoWindow" (Raw.proc exe args) { Raw.cwd = dir })

getNoWindowExitCode :: NoWindowProcess -> IO (Maybe ExitCode)
{-# INLINE getNoWindowExitCode #-}
getNoWindowExitCode (NoWindowProcess ph) = Raw.getProcessExitCode ph
#endif

-- | One Windows command line from an argv list, so that the C runtime's (and CommandLineToArgvW's) split gives the
-- list back: an argument with no space, tab, newline or double quote (and not empty) goes as it is; any other is
-- quoted, its double quotes escaped and the backslashes in front of a double quote (or of the closing one) doubled.
windowsCommandLine :: [String] -> String
{-# INLINE windowsCommandLine #-}
windowsCommandLine = unwords . map quote
  where
    quote a
      | not (null a) && not (any (`elem` " \t\n\v\"") a) = a
      | otherwise = '"' : body a
    body s = case span (== '\\') s of
      (bs, []) -> bs ++ bs ++ "\""
      (bs, '"' : rest) -> bs ++ bs ++ "\\\"" ++ body rest
      (bs, c : rest) -> bs ++ c : body rest
