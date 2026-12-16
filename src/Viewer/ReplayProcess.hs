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
  ) where

import Control.Exception (SomeException, finally, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Foreign.C.Types (CInt(..))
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
