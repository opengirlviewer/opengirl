{-# LANGUAGE ScopedTypeVariables #-}
-- | safe-read-selftest -- [HUDCACHE-RD] H2 gates G0 + G5 (lane-HPSCENE 2026-12-13; Envy's AMEND on
-- LocalDir/hpscene_tools/hudini/H_PREREG_2026-12-13.md, ruling H_PREREG_2026-12-13.ENVY_READ.md beside it).
--
-- The real Viewer.SafeFile, New mode explicitly ('readStrictEM' New, 'listDirM' New), against the old calls.
--   G0 READ    bytes equal to BS.readFile: an empty file, 1 byte, exactly one 64 KiB chunk, 200 KiB (4 chunks), a
--              non-ASCII name (Latin-1, CJK and an astral-plane character), and a file ANOTHER PROCESS holds open for
--              write sharing READ (this exe re-run as the holder).
--   G0 ABSENT  a missing file and a file under a missing directory = ReadAbsent, where BS.readFile throws
--              doesNotExist.
--   G0 UNREAD  a file another process holds sharing nothing = ReadFailed, not ReadAbsent, where BS.readFile throws a
--              non-doesNotExist error (the "[HUDCACHE] read failed" line depends on this split).
--   G0 LIST    the names equal listDirectory's (compared sorted, so no filesystem's order can fail it) for the
--              fixture dir and an empty dir; Nothing where listDirectory throws (a missing dir, a file).
--   G5         the oracle that DISCRIMINATES (CLAUDE.md rule 3). A reader thread blocks inside the read on a named
--              pipe whose server end a Win32 timer-queue thread closes 4 s after it is armed (armed before the reader
--              is forked): no Haskell code releases it, so a GC sync cannot hold up the release. NO BLIND WAIT
--              (de-time fix 2026-12-13: the entry-stamp fix still waited a blind 300 ms after the stamp, and on a
--              loaded BoxName the reader was not yet inside ReadFile 300 ms later; NEG flaked once, held 9 ms). Main
--              polls in 1 ms steps until EITHER the reader is provably inside the kernel read (its ReadFile entry
--              stamp is set AND GetThreadIOPendingFlag on its OS thread reads TRUE; measured on BoxName 30/30: FALSE
--              before the read, TRUE while it blocks, FALSE after; AND the ReadFile exit stamp is still unset when
--              read AFTER the flag) OR the read has already ended (main could not run while it was pending, the
--              usual NEG path). The exit stamp is load-bearing (dd0f9fa5a's in-build NEG FAIL, BoxName 17:25): the
--              flag is per THREAD, not per call; after an unsafe read the reader closes the pipe through a SAFE
--              CloseHandle (its only I/O after the read), which frees its capability and ends main's GC sync wait;
--              the flag read TRUE then (inferred: the close's own request), so main took the close for the read
--              (+4008.7 ms, the read's end +4008.7 ms) and the +3500 clause failed a NEG that held.
--              Only then does main run performGC. No entry stamp within 3000 ms = FAIL, never a pass. All times
--              are from the timer's arm; the close is at arm + 4000 ms (checked with 100 ms timer slack).
--              POS: 'readStrictVia' the module's own safe ReadFile ('safeReadFileFn', what 'readStrictEM' New reads
--                   with): main saw the reader inside, the GC returned while the reader was STILL inside (the flag
--                   reads TRUE after performGC), and the read lasted until the close.
--              NEG: 'readStrictVia' an UNSAFE ReadFile import (the same read; only the import differs): the GC
--                   returned no earlier than the close, the read lasted until the close, and if main did see the
--                   reader inside, it asked for the GC by arm + 3500 ms (so a safe import, whose GC returns at once,
--                   cannot pass). A NEG that does not hold = FAIL: the oracle would not discriminate.
--              A slow box only delays main, the reader and the GC; with the exit stamp, that cannot turn a NEG
--              pass into a fail (without it, it did: see above).
-- Exit 0 = PASS. About 10 s. RTS -N4 -xn (the viewer's nonmoving GC).
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkOS, threadDelay)
import Control.Concurrent.MVar (isEmptyMVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, evaluate, try)
import Control.Monad (unless, void, when)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicWriteIORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import Data.Maybe (isJust, isNothing)
import Data.Word (Word32, Word64)
import Foreign.C.String (CWString, withCWString)
import Foreign.C.Types (CInt(..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (FunPtr, Ptr, intPtrToPtr, nullPtr, ptrToIntPtr)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectory, getTemporaryDirectory, listDirectory, removeDirectoryRecursive)
import System.Environment (getArgs, getExecutablePath)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (BufferMode(..), hClose, hFlush, hGetLine, hSetBuffering, stdout)
import System.IO.Error (isDoesNotExistError)
import System.Mem (performGC)
import System.Process (CreateProcess(..), StdStream(..), createProcess, proc, waitForProcess)
import Viewer.SafeFile (Mode(..), ReadFail(..), ReadFileFn, listDirM, readStrictEM, readStrictVia, safeReadFileFn)

-- The test's own calls. Not part of the module under test.
foreign import ccall safe "CreateFileW"
  t_CreateFileW :: CWString -> Word32 -> Word32 -> Ptr () -> Word32 -> Word32 -> Ptr () -> IO (Ptr ())
foreign import ccall safe "CloseHandle"
  t_CloseHandle :: Ptr () -> IO CInt
foreign import ccall safe "CreateNamedPipeW"
  t_CreateNamedPipeW :: CWString -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Ptr () -> IO (Ptr ())
foreign import ccall safe "CreateTimerQueueTimer"
  t_CreateTimerQueueTimer
    :: Ptr (Ptr ()) -> Ptr () -> FunPtr (Ptr () -> IO CInt) -> Ptr () -> Word32 -> Word32 -> Word32 -> IO CInt
foreign import ccall safe "DeleteTimerQueueTimer"
  t_DeleteTimerQueueTimer :: Ptr () -> Ptr () -> Ptr () -> IO CInt
-- CloseHandle as the timer callback. WAITORTIMERCALLBACK is (PVOID param, BOOLEAN fired); x64 Windows has one calling
-- convention, so the param arrives in RCX = CloseHandle's HANDLE, the BOOLEAN in RDX is ignored, and so is the BOOL
-- returned. The pool thread closes the pipe's server end with no Haskell code on it.
foreign import ccall "&CloseHandle"
  t_CloseHandlePtr :: FunPtr (Ptr () -> IO CInt)
-- G5's negative control: kernel32 ReadFile imported UNSAFE.
foreign import ccall unsafe "ReadFile"
  t_ReadFileUnsafe :: ReadFileFn
-- G5's precondition (de-time fix): is the reader's OS thread inside an I/O request right now? Plain queries, no wait.
foreign import ccall unsafe "GetThreadIOPendingFlag"
  t_GetThreadIOPendingFlag :: Ptr () -> Ptr CInt -> IO CInt
foreign import ccall unsafe "OpenThread"
  t_OpenThread :: Word32 -> CInt -> Word32 -> IO (Ptr ())
foreign import ccall unsafe "GetCurrentThreadId"
  t_GetCurrentThreadId :: IO Word32

threadQueryInformation :: Word32
threadQueryInformation = 0x0040

-- | TRUE = the thread has an I/O request pending (it is inside a blocking ReadFile). A failed query = False.
ioPending :: Ptr () -> IO Bool
ioPending th = alloca $ \p -> do
  ok <- t_GetThreadIOPendingFlag th p
  v <- peek p
  pure (ok /= 0 && v /= 0)

genericWrite, openExisting, attrNormal :: Word32
genericWrite = 0x40000000
openExisting = 3
attrNormal   = 0x80

type Results = IORef [(String, Bool)]

check :: Results -> String -> Bool -> String -> IO ()
check ref name ok detail = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name ++ (if null detail then "" else ": " ++ detail))
  hFlush stdout
  modifyIORef' ref ((name, ok) :)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    ["--hold", share, path] -> holder share path
    _                       -> runAll

-- | The second PROCESS of the sharing cases: open @path@ for write, sharing READ ("read") or nothing ("none"), print
-- HELD, keep it open until stdin closes.
holder :: String -> FilePath -> IO ()
holder share path = do
  let sh = if share == "read" then 0x1 else 0
  h <- withCWString path $ \w -> t_CreateFileW w genericWrite sh nullPtr openExisting attrNormal nullPtr
  if ptrToIntPtr h == -1
    then putStrLn "OPENFAIL" >> hFlush stdout >> exitFailure
    else do
      putStrLn "HELD" >> hFlush stdout
      _ <- getContents >>= evaluate . length
      void (t_CloseHandle h)

-- | Run @act@ while another process holds @path@ open (see 'holder').
withHolder :: String -> FilePath -> IO a -> IO a
withHolder share path act = do
  exe <- getExecutablePath
  (Just hin, Just hout, _, ph) <-
    createProcess (proc exe ["--hold", share, path]) { std_in = CreatePipe, std_out = CreatePipe }
  l <- hGetLine hout
  when (l /= "HELD") $ ioError (userError ("holder " ++ share ++ " " ++ path ++ ": " ++ l))
  r <- act
  hClose hin
  _ <- waitForProcess ph
  pure r

runAll :: IO ()
runAll = do
  ref <- newIORef []
  tmp <- getTemporaryDirectory
  stamp <- getMonotonicTimeNSec
  let dir = tmp </> ("safe-read-selftest-" ++ show stamp)
      bytes k = BS.pack [ fromIntegral ((i * 131 + 7) `mod` 251 :: Int) | i <- [0 .. k - 1] ]
      nonAscii = "na\x00EFve-\x00FC-\x65E5\x672C-\x1F600.bin"
      files = [ ("empty.bin", 0), ("one.bin", 1), ("chunk.bin", 65536), ("big.bin", 200 * 1024 + 17)
              , (nonAscii, 3000), ("held.bin", 5000), ("locked.bin", 777) ]
  createDirectory dir
  createDirectory (dir </> "sub")
  createDirectory (dir </> "emptydir")
  mapM_ (\(n, k) -> BS.writeFile (dir </> n) (bytes k)) files

  -- G0 READ
  let readSame name p = do
        o <- try (BS.readFile p)
        n <- readStrictEM New p
        case (o, n) of
          (Right a, Right b) ->
            check ref name (a == b) (show (BS.length a) ++ " bytes old, " ++ show (BS.length b) ++ " new")
          (Left (e :: IOException), _) -> check ref name False ("the old call threw: " ++ show e ++ "; new: " ++ showR n)
          (_, Left f) -> check ref name False ("new: " ++ show f)
  mapM_ (\(n, _) -> unless (n `elem` ["held.bin", "locked.bin"]) $ readSame ("G0 read " ++ show n) (dir </> n)) files
  withHolder "read" (dir </> "held.bin") $ readSame "G0 read held.bin (another process: write, sharing READ)" (dir </> "held.bin")

  -- G0 ABSENT / UNREADABLE
  let absent name p = do
        o <- try (BS.readFile p)
        n <- readStrictEM New p
        let oldOk = either (\(e :: IOException) -> isDoesNotExistError e) (const False) o
        check ref name (oldOk && n == Left ReadAbsent) ("old doesNotExist=" ++ show oldOk ++ ", new " ++ showR n)
  absent "G0 absent missing file" (dir </> "missing.bin")
  absent "G0 absent missing dir" (dir </> "no_dir" </> "x.bin")
  withHolder "none" (dir </> "locked.bin") $ do
    o <- try (BS.readFile (dir </> "locked.bin"))
    n <- readStrictEM New (dir </> "locked.bin")
    let oldOk = either (\(e :: IOException) -> not (isDoesNotExistError e)) (const False) o
        newOk = case n of { Left (ReadFailed _) -> True; _ -> False }
    check ref "G0 unreadable locked.bin (another process: write, sharing nothing)" (oldOk && newOk)
      ("old " ++ either (\(e :: IOException) -> "threw " ++ show e) (const "read it") o ++ ", new " ++ showR n)

  -- G0 LIST
  let listSame name d = do
        o <- try (listDirectory d)
        n <- listDirM New d
        case (o, n) of
          (Right a, Just b) -> check ref name (sort a == sort b) (show (length a) ++ " names old, " ++ show (length b) ++ " new")
          (Left (_ :: IOException), Nothing) -> check ref name True "both refused"
          _ -> check ref name False ("old " ++ either (\(e :: IOException) -> "threw " ++ show e) show o ++ ", new " ++ show n)
  listSame "G0 list fixture dir" dir
  listSame "G0 list empty dir" (dir </> "emptydir")
  listSame "G0 list missing dir" (dir </> "no_dir")
  listSame "G0 list a file" (dir </> "one.bin")
  nl <- listDirM New dir
  check ref "G0 list has the non-ASCII name" (maybe False (nonAscii `elem`) nl) ""

  -- G5
  let closeMs = 4000 - 100 :: Double   -- the close is no earlier than arm + 4000 ms; 100 ms timer slack
      g5Detail a = "reader inside " ++ maybe "never seen (the read ended first)" (\t -> "seen at +" ++ ms t) (g5Inside a)
        ++ "; flag after the GC " ++ show (g5After a) ++ "; GC returned at +" ++ ms (g5GcEnd a) ++ " (performGC "
        ++ ms (g5Gc a) ++ "); read returned at +" ++ ms (g5ReadEnd a) ++ "; entry stamp "
        ++ maybe "none" (\t -> "+" ++ ms t) (g5Entry a) ++ "; ReadFile returned at "
        ++ maybe "none" (\t -> "+" ++ ms t) (g5Exit a) ++ "; all from the arm, close at +4000 (" ++ g5Result a ++ ")"
  pos <- g5Arm "pos" safeReadFileFn
  case pos of
    Left why -> check ref "G5 POS safe read: GC not held" False why
    Right a  -> check ref "G5 POS safe read: GC not held"
                  (isJust (g5Inside a) && g5After a && g5ReadEnd a >= closeMs) (g5Detail a)
  neg <- g5Arm "neg" t_ReadFileUnsafe
  case neg of
    Left why -> check ref "G5 NEG unsafe read: GC held (the oracle discriminates)" False why
    Right a  -> check ref "G5 NEG unsafe read: GC held (the oracle discriminates)"
                  (g5GcEnd a >= closeMs && g5ReadEnd a >= closeMs && maybe True (<= 3500) (g5Inside a)) (g5Detail a)

  when ("safe-read-selftest-" `isInfixOf` dir) $ removeDirectoryRecursive dir
  rs <- readIORef ref
  let bad = [ n | (n, False) <- reverse rs ]
  if null bad
    then putStrLn ("safe-read-selftest: PASS (" ++ show (length rs) ++ " checks)") >> exitSuccess
    else do
      putStrLn ("safe-read-selftest: FAIL (" ++ show (length bad) ++ " of " ++ show (length rs) ++ "): " ++ show bad)
      exitFailure
  where
    showR (Right b) = "Right " ++ show (BS.length b) ++ " bytes"
    showR (Left f)  = "Left " ++ show f
    ms x = show (fromIntegral (round (x * 10) :: Int) / 10 :: Double) ++ " ms"

-- | One G5 arm's numbers, in ms from the timer's arm (the pipe closes at arm + 4000). inside = when main saw the reader
-- inside the kernel read (Nothing = the read ended first: main could not run while it was pending); after = the
-- reader's I/O-pending flag right after performGC returned; gcEnd = when performGC returned; gc = its own ms;
-- readEnd = when the read returned; entry = the reader's ReadFile entry stamp; exit = when that first ReadFile call
-- returned (before the handle's close); result = the read's result.
data G5 = G5
  { g5Inside  :: !(Maybe Double)
  , g5After   :: !Bool
  , g5GcEnd   :: !Double
  , g5Gc      :: !Double
  , g5ReadEnd :: !Double
  , g5Entry   :: !(Maybe Double)
  , g5Exit    :: !(Maybe Double)
  , g5Result  :: !String
  }

-- | One G5 arm. A named pipe's server end is armed to close in 4000 ms on a timer-queue thread BEFORE the reader is
-- forked; a bound reader thread opens the client end and reads it with 'readStrictVia' @fn@ (blocked until the
-- close). @fn@ is wrapped: its FIRST call stamps the entry time (an unsafe clock read and an IORef write; no safe call
-- between the stamp and @fn@), then calls @fn@, then stamps the exit when that call returns; the reader publishes its
-- own OS thread handle before the read. Main polls (1 ms steps) until the reader is INSIDE the kernel read (entry
-- stamp set AND its I/O-pending flag TRUE AND, read after the flag, no exit stamp yet) or the read has ended (exit
-- stamp set or the reader done: main could not run while it was pending); only then performGC. No stamp within
-- 3000 ms, or neither
-- outcome 10 s after the arm = Left (the arm FAILS, never passes). No blind wait anywhere.
g5Arm :: String -> ReadFileFn -> IO (Either String G5)
g5Arm tag fn = do
  stamp <- getMonotonicTimeNSec
  let name = "\\\\.\\pipe\\bgb-safe-read-" ++ tag ++ "-" ++ show stamp
  srv <- withCWString name $ \w -> t_CreateNamedPipeW w 0x2 0 1 4096 4096 0 nullPtr   -- OUTBOUND, byte, blocking
  when (ptrToIntPtr srv == -1) $ ioError (userError ("G5 " ++ tag ++ ": CreateNamedPipeW failed"))
  alloca $ \pTimer -> do
    tArm <- getMonotonicTimeNSec   -- taken BEFORE the arm, so the close is no earlier than tArm + 4000 ms
    ok <- t_CreateTimerQueueTimer pTimer nullPtr t_CloseHandlePtr srv 4000 0 0x8   -- WT_EXECUTEONLYONCE
    when (ok == 0) $ do
      void (t_CloseHandle srv)
      ioError (userError ("G5 " ++ tag ++ ": CreateTimerQueueTimer failed"))
    timer <- peek pTimer
    entryRef <- newIORef (Nothing :: Maybe Word64)
    exitRef <- newIORef (Nothing :: Maybe Word64)   -- set when the FIRST ReadFile call returns (unsafe clock + IORef)
    thRef <- newIORef nullPtr
    let wrapped h b n pn o = do
          seen <- readIORef entryRef
          case seen of
            Just _  -> fn h b n pn o
            Nothing -> do
              getMonotonicTimeNSec >>= \t -> atomicWriteIORef entryRef (Just t)
              r <- fn h b n pn o
              getMonotonicTimeNSec >>= \t -> atomicWriteIORef exitRef (Just t)
              pure r
    done <- newEmptyMVar
    _ <- forkOS $ do
      -- a bound thread keeps ONE OS thread for its whole life, so this handle is the thread that calls ReadFile
      th <- t_GetCurrentThreadId >>= t_OpenThread threadQueryInformation 0
      atomicWriteIORef thRef th
      r <- readStrictVia wrapped name
      te <- getMonotonicTimeNSec
      putMVar done (te, either show (\bs -> show (BS.length bs) ++ " bytes") r)
    tPoll <- getMonotonicTimeNSec
    -- Right (Just t) = main saw the reader inside the kernel read at t; Right Nothing = the read ended first
    let waitInside = do
          seen <- readIORef entryRef
          th <- readIORef thRef
          pending <- case seen of
            Just _ | th /= nullPtr -> ioPending th
            _                      -> pure False
          -- read AFTER the flag: TRUE with the first ReadFile not yet returned = that TRUE was the read itself (the
          -- flag is per thread, so a later call's I/O, e.g. the pipe's CloseHandle, would read TRUE too)
          exited <- isJust <$> readIORef exitRef
          ended <- not <$> isEmptyMVar done
          now <- getMonotonicTimeNSec
          if pending && not exited then pure (Right (Just now))
            else if exited || ended then pure (Right Nothing)
            else if isNothing seen && now - tPoll > 3000000000
              then pure (Left "reader never entered the read within 3000 ms")
            else if now - tArm > 10000000000
              then pure (Left "reader neither seen inside the read nor done 10 s after the arm")
            else threadDelay 1000 >> waitInside
    w <- waitInside
    -- each branch waits for the read to return (the close ends it), then for the callback, then frees the timer
    let finish = do
          (te, rs) <- takeMVar done
          void (t_DeleteTimerQueueTimer nullPtr timer (intPtrToPtr (-1)))
          th <- readIORef thRef
          when (th /= nullPtr) $ void (t_CloseHandle th)
          pure (te, rs)
    case w of
      Left why -> do
        (_, rs) <- finish
        pure (Left (why ++ " (" ++ rs ++ ")"))
      Right mIn -> do
        tGc <- getMonotonicTimeNSec
        performGC
        t2 <- getMonotonicTimeNSec
        th <- readIORef thRef
        after <- if th /= nullPtr then ioPending th else pure False
        (te, rs) <- finish
        mEntry <- readIORef entryRef
        mExit <- readIORef exitRef
        let msA t = fromIntegral (toInteger t - toInteger tArm) / 1e6 :: Double
        pure (Right (G5 { g5Inside = msA <$> mIn, g5After = after, g5GcEnd = msA t2
                        , g5Gc = fromIntegral (toInteger t2 - toInteger tGc) / 1e6, g5ReadEnd = msA te
                        , g5Entry = msA <$> mEntry, g5Exit = msA <$> mExit, g5Result = rs }))
