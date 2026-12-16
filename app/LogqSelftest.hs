{-# LANGUAGE ForeignFunctionInterface #-}
-- | logq-selftest: LOGQ R1 selftests (lane-MAT 2026-10-30). No viewer, no GPU, no network.
--
-- lane-BUG gates (a)-(c) + PREREG AMENDMENT A2-A5 + Envy (e), each with a negative control that must fire:
--   frames    (a)  blocked target 60 s: frame-gap p99 vs a free-target run, drops counted, exit within the cap.
--                  NEG: OPENGIRL_LOGQ=0 on the same blocked target -> the frame loop stalls.
--   il        (b)  8 threads (4 Haskell hPutBuf / 3 C++ printf+fflush / 1 raw WriteFile), 20,000 lines each,
--                  1 B .. 256 KB log-uniform: 0 torn / corrupt, per-thread seq in order, 0 drops. NEG: the verifier
--                  is fed a torn stream and must flag it.
--   pp        (e)  Haskell / C++ lines alternately from ONE OS thread come out strictly alternating. NEG: a swapped
--                  pair must be flagged.
--   av, abort (c)  10,000 H/C lines, then an AV (GHC's fatal path -> exit()) / abort() while the writer is blocked
--                  on its target for 1 s: every line reaches the target, in order. NEG: TerminateProcess instead.
--   probe     A3   without / with +RTS --io-manager=native: no BYPASS / a loud BYPASS.
--   kill      A4   kill -9 with the writer free: 0 lost; with the target blocked: lost = exactly the ring depth.
--   spawn     A5   a child alive at our exit: exit within 3 s, the child's stderr in the ORIGINAL target after we
--                  exit, no inheritable LOGQ pipe. NEG: the raw System.Process spawn (stock Inherit).
--
-- The parent never installs LOGQ itself; every case runs this same exe as a child with std handles the parent owns.
-- Usage: logq-selftest [--quick] [--only <case>] [--dir <dir>]   (--quick skips the 2-minute frames case)
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkOS, threadDelay, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally)
import Control.Monad (forM, forM_, forever, unless, when)
import qualified Data.ByteString.Char8 as B
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, sort)
import Data.Word (Word32, Word64)
import Foreign.C.String (CString, CWString, withCString, withCWString)
import Foreign.C.Types (CInt(..), CLLong(..), CUInt(..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.Environment (getArgs, getExecutablePath, setEnv, unsetEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO
import qualified System.Process as SP
import qualified Viewer.ReplayProcess as RP
import qualified Logq

-- ---- helpers (cbits/logq_selftest.cpp) ----
foreign import ccall unsafe "lqt_pending_out"   c_pending      :: IO CLLong
foreign import ccall unsafe "lqt_make_line"     c_makeLine     :: CInt -> CInt -> Ptr () -> CInt -> IO CInt
foreign import ccall safe   "lqt_writers_start" c_writersStart :: CInt -> CInt -> CInt -> CInt -> IO ()
foreign import ccall safe   "lqt_writers_join"  c_writersJoin  :: IO ()
foreign import ccall unsafe "lqt_setvbuf_big"   c_setvbufBig   :: IO ()
foreign import ccall unsafe "lqt_cprint"        c_cprint       :: CString -> IO ()
foreign import ccall unsafe "lqt_signal_done"   c_signalDone   :: IO ()
foreign import ccall unsafe "lqt_force_av"      c_forceAV      :: IO ()
foreign import ccall unsafe "lqt_force_abort"   c_forceAbort   :: IO ()
foreign import ccall unsafe "lqt_self_terminate" c_selfTerm    :: IO ()
foreign import ccall unsafe "lqt_pipe"          c_pipe         :: CUInt -> Ptr (Ptr ()) -> IO (Ptr ())
foreign import ccall unsafe "lqt_file"          c_file         :: CWString -> CInt -> IO (Ptr ())
foreign import ccall unsafe "lqt_close"         c_close        :: Ptr () -> IO ()
foreign import ccall unsafe "lqt_spawn"         c_spawn        :: CWString -> Ptr () -> Ptr () -> Ptr CUInt -> IO (Ptr ())
foreign import ccall safe   "lqt_wait"          c_wait         :: Ptr () -> CUInt -> Ptr CInt -> IO CInt
foreign import ccall safe   "lqt_kill"          c_kill         :: Ptr () -> IO ()
foreign import ccall unsafe "lqt_reader_start"  c_readerStart  :: Ptr () -> CUInt -> CInt -> IO (Ptr ())
foreign import ccall safe   "lqt_reader_join"   c_readerJoin   :: Ptr () -> CUInt -> IO CInt
foreign import ccall unsafe "lqt_reader_total"  c_readerTotal  :: Ptr () -> IO CLLong
foreign import ccall unsafe "lqt_reader_len"    c_readerLen    :: Ptr () -> IO CLLong
foreign import ccall unsafe "lqt_reader_data"   c_readerData   :: Ptr () -> IO CString
foreign import ccall unsafe "lqt_reader_il"     c_readerIL     :: Ptr () -> Ptr CLLong -> IO ()
foreign import ccall unsafe "lqt_il_negctl"     c_ilNegctl     :: IO CInt
foreign import ccall safe   "lqt_section_open"  c_sectionOpen  :: CUInt -> CUInt -> IO (Ptr ())
foreign import ccall unsafe "lqt_section_read"  c_sectionRead  :: Ptr () -> Ptr CLLong -> IO ()
foreign import ccall safe   "lqt_done_wait"     c_doneWait     :: CUInt -> CUInt -> IO CInt
foreign import ccall unsafe "lqt_qpc"           c_qpc          :: IO CLLong

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  args <- getArgs
  case args of
    ("child-il" : _)          -> childIL
    ("child-pp" : _)          -> childPP
    ("child-av" : m : _)      -> childAV m
    ("child-probe" : _)       -> childSetup
    ("child-kill" : m : _)    -> childKill (m == "block")
    ("child-spawner" : m : _) -> childSpawner (m == "rp")
    ("child-sleeper" : _)     -> childSleeper
    ("child-frames" : s : r : res : _) -> childFrames (read s) (read r) res
    _                        -> parent args

-- =====================================================================================================================
-- children
-- =====================================================================================================================

childSetup :: IO ()
childSetup = do
  _ <- Logq.logqInit
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  Logq.logqGuard

cline :: String -> IO ()
cline s = withCString s c_cprint

lineCap :: Int
lineCap = 32 + 262143 + 8

childIL :: IO ()
childIL = do
  c_setvbufBig
  childSetup
  let n = 20000 :: Int
  c_writersStart 4 3 7 (fromIntegral n)          -- C++ printf+fflush tags 4,5,6; raw WriteFile tag 7
  dones <- forM [0 .. 3 :: Int] $ \t -> do
    mv <- newEmptyMVar
    _ <- forkOS (hsWriter t n `finally` putMVar mv ())
    pure mv
  mapM_ takeMVar dones
  c_writersJoin
  where
    hsWriter t n = allocaBytes lineCap $ \buf -> forM_ [0 .. n - 1] $ \s -> do
      pace
      len <- c_makeLine (fromIntegral t) (fromIntegral s) buf (fromIntegral lineCap)
      hPutBuf stdout buf (fromIntegral len)   -- LineBuffering: one _write per line (flushed under the Handle lock)
    pace = do
      p <- c_pending
      when (p > 16 * 1024 * 1024) (threadDelay 1000 >> pace)

childPP :: IO ()
childPP = do
  childSetup
  forM_ [0 .. 9999 :: Int] $ \i -> do
    putStrLn ("[PP] H " ++ show i)
    hFlush stdout
    cline ("[PP] C " ++ show i)

childAV :: String -> IO ()
childAV m = do
  childSetup
  forM_ [0 .. 4999 :: Int] $ \i -> do
    putStrLn ("[AV] H " ++ show i)
    hFlush stdout
    cline ("[AV] C " ++ show i)
  case m of
    "av"    -> c_forceAV
    "abort" -> c_forceAbort
    _       -> c_selfTerm
  threadDelay 5000000

childKill :: Bool -> IO ()
childKill block = do
  childSetup
  let (tag, pad) = if block then ("[KB] ", replicate 1000 'x') else ("[KF] ", replicate 40 'x')
  forM_ [0 .. 1999 :: Int] $ \i -> putStrLn (tag ++ show i ++ " " ++ pad) >> hFlush stdout
  c_signalDone
  forever (threadDelay 1000000)

childSpawner :: Bool -> IO ()
childSpawner viaRP = do
  childSetup
  exe <- getExecutablePath
  ph <- if viaRP then RP.spawnProcess exe ["child-sleeper"] else SP.spawnProcess exe ["child-sleeper"]
  mpid <- SP.getPid ph
  putStrLn ("[SP] spawned pid=" ++ show mpid)
  hFlush stdout

childSleeper :: IO ()
childSleeper = do
  hPutStrLn stderr "[GC] hello" >> hFlush stderr
  threadDelay 3000000
  hPutStrLn stderr "[GC] late" >> hFlush stderr

childFrames :: Int -> Int -> FilePath -> IO ()
childFrames secs rateKB res = do
  childSetup
  writeFile res ""
  t0 <- getMonotonicTimeNSec
  gaps <- newIORef []
  maxWork <- newIORef (0 :: Word64)
  let period = 16666667 :: Word64
      frames = secs * 60
      nBurst = (rateKB * 1024) `div` 60 `div` 1006
      body = replicate 190 'h'
      kline = replicate 1000 'k'
      loop i prev
        | i >= frames = pure ()
        | otherwise = do
            start <- getMonotonicTimeNSec
            when (i > 0) $ modifyIORef' gaps ((start - prev) :)
            putStrLn ("[FR] H " ++ show i ++ " " ++ body)
            hFlush stdout
            cline ("[FR] C " ++ show i ++ " " ++ body)
            forM_ [1 .. nBurst] $ \j ->
              if even j then putStrLn ("[FB] " ++ kline) >> hFlush stdout else cline ("[FB] " ++ kline)
            end <- getMonotonicTimeNSec
            modifyIORef' maxWork (max (end - start))
            when (i `mod` 60 == 0) $ appendFile res ("f=" ++ show i ++ " ms=" ++ show ((end - t0) `div` 1000000) ++ "\n")
            let deadline = t0 + fromIntegral (i + 1) * period
            now <- getMonotonicTimeNSec
            when (deadline > now) $ threadDelay (fromIntegral ((deadline - now) `div` 1000))
            loop (i + 1) start
  loop 0 t0
  gs <- sort <$> readIORef gaps
  mw <- readIORef maxWork
  let ms x = fromIntegral x / 1.0e6 :: Double
      pct p = if null gs then 0 else ms (gs !! min (length gs - 1) (floor (p * fromIntegral (length gs) :: Double)))
  appendFile res ("done frames=" ++ show frames ++ " p50Ms=" ++ show (pct 0.5) ++ " p99Ms=" ++ show (pct 0.99)
                  ++ " maxMs=" ++ show (if null gs then 0 else ms (last gs)) ++ " maxWorkMs=" ++ show (ms mw) ++ "\n")

-- =====================================================================================================================
-- parent
-- =====================================================================================================================

data Res = Res String Bool String   -- case, pass, detail

rPass :: Res -> Bool
rPass (Res _ ok _) = ok

parent :: [String] -> IO ()
parent args = do
  hSetBuffering stdout LineBuffering
  exe <- getExecutablePath
  tmp <- getTemporaryDirectory
  t <- getMonotonicTimeNSec
  let dir = case dropWhile (/= "--dir") args of (_ : d : _) -> d; _ -> tmp </> ("logq_selftest_" ++ show (t `mod` 1000000007))
      only = case dropWhile (/= "--only") args of (_ : c : _) -> Just c; _ -> Nothing
      quick = "--quick" `elem` args
      want c = maybe True (== c) only
  createDirectoryIfMissing True dir
  putStrLn ("[LOGQ-SELFTEST] exe=" ++ exe ++ " dir=" ++ dir)
  rs <- fmap concat . sequence $
    [ if want "il"    then caseIL exe dir else pure []
    , if want "pp"    then casePP exe dir else pure []
    , if want "av"    then caseAV exe dir else pure []
    , if want "probe" then caseProbe exe dir else pure []
    , if want "kill"  then caseKill exe dir else pure []
    , if want "spawn" then caseSpawn exe dir else pure []
    , if want "frames" && not quick then caseFrames exe dir else pure []
    ]
  let nPass = length (filter rPass rs)
  putStrLn ("[LOGQ-SELFTEST] VERDICT " ++ (if nPass == length rs && not (null rs) then "PASS" else "FAIL")
            ++ " " ++ show nPass ++ "/" ++ show (length rs) ++ (if quick then " (quick: frames skipped)" else ""))
  if nPass == length rs && not (null rs) then exitSuccess else exitFailure

report :: String -> Bool -> String -> IO Res
report c ok s = do
  putStrLn ("[LOGQ-SELFTEST] " ++ c ++ " " ++ (if ok then "PASS" else "FAIL") ++ " " ++ s)
  pure (Res c ok s)

quoteArg :: String -> String
quoteArg a = if any (== ' ') a then "\"" ++ a ++ "\"" else a

mkPipe :: Word32 -> IO (Ptr (), Ptr ())
mkPipe sz = alloca $ \pw -> do
  r <- c_pipe (fromIntegral sz) pw
  w <- peek pw
  pure (r, w)

mkFile :: FilePath -> IO (Ptr ())
mkFile p = withCWString p (\cp -> c_file cp 1)

spawnChild :: FilePath -> [String] -> Ptr () -> Ptr () -> IO (Ptr (), CUInt)
spawnChild exe as hOut hErr =
  withCWString (unwords (map quoteArg (exe : as))) $ \cl -> alloca $ \pp -> do
    ph <- c_spawn cl hOut hErr pp
    when (ph == nullPtr) (fail ("spawn failed: " ++ unwords as))
    pid <- peek pp
    pure (ph, pid)

-- | Wait for exit; Just code, or Nothing on timeout.
waitExit :: Ptr () -> Word32 -> IO (Maybe Int)
waitExit ph ms = alloca $ \pc -> do
  ok <- c_wait ph (fromIntegral ms) pc
  if ok /= 0 then Just . fromIntegral <$> peek pc else pure Nothing

readerBytes :: Ptr () -> IO B.ByteString
readerBytes r = do
  n <- c_readerLen r
  p <- c_readerData r
  if n <= 0 || p == nullPtr then pure B.empty else B.packCStringLen (p, fromIntegral n)

sectionRead :: Ptr () -> IO [Integer]
sectionRead s = allocaArray 24 $ \a -> c_sectionRead s a >> map fromIntegral <$> peekArray 24 a

nowMs :: IO Double
nowMs = (\t -> fromIntegral t / 1.0e6) <$> getMonotonicTimeNSec

-- | Lines with the given prefix, in order.
tagged :: B.ByteString -> B.ByteString -> [B.ByteString]
tagged pre = filter (B.isPrefixOf pre) . map (B.filter (/= '\r')) . B.lines

-- | Strict H/C alternation over n indices: the number of positions that break it (0 = in order and complete).
alternationErrors :: String -> Int -> [B.ByteString] -> Int
alternationErrors tag n ls =
  let want = concat [ [B.pack (tag ++ " H " ++ show i), B.pack (tag ++ " C " ++ show i)] | i <- [0 .. n - 1] ]
      bad = length (filter id (zipWith (/=) want ls))
  in bad + abs (length want - length ls)

-- ---------------------------------------------------------------------------------------------------------------------
caseIL :: FilePath -> FilePath -> IO [Res]
caseIL exe dir = do
  neg <- c_ilNegctl
  rNeg <- report "il-negctl" (neg == 1) "(the verifier flags a planted torn line and passes the clean stream)"
  (rd, wr) <- mkPipe 65536
  errH <- mkFile (dir </> "il.err")
  t0 <- nowMs
  (ph, pid) <- spawnChild exe ["child-il"] wr errH
  c_close wr >> c_close errH
  sec <- c_sectionOpen pid 5000
  rdr <- c_readerStart rd 0 1
  code <- waitExit ph 900000
  when (code == Nothing) (c_kill ph)
  _ <- c_readerJoin rdr 60000
  t1 <- nowMs
  il <- allocaArray 28 $ \a -> c_readerIL rdr a >> map fromIntegral <$> peekArray 28 a :: IO [Integer]
  sv <- if sec == nullPtr then pure (replicate 24 0) else sectionRead sec
  total <- c_readerTotal rdr
  let cnt = take 8 il; seqE = take 8 (drop 8 il); cor = take 8 (drop 16 il)
      torn = il !! 24; other = il !! 25; overlong = il !! 26; tailB = il !! 27
      drops = sv !! 6 + sv !! 14
      ucrtOK = and [ cnt !! k == 20000 && seqE !! k == 0 && cor !! k == 0 | k <- [0 .. 6] ]
      ok = code == Just 0 && ucrtOK && torn == 0 && overlong == 0 && tailB == 0 && drops == 0
  r <- report "il" ok
    ("exit=" ++ show code ++ " secs=" ++ show (round ((t1 - t0) / 1000) :: Int) ++ " MB=" ++ show (total `div` 1048576)
     ++ " count=" ++ show cnt ++ " seqErr=" ++ show seqE ++ " corrupt=" ++ show cor ++ " torn=" ++ show torn
     ++ " logqLines=" ++ show other ++ " overlong=" ++ show overlong ++ " tail=" ++ show tailB ++ " drops=" ++ show drops
     ++ " raw(tag7): count=" ++ show (cnt !! 7) ++ " seqErr=" ++ show (seqE !! 7) ++ " corrupt=" ++ show (cor !! 7))
  pure [rNeg, r]

-- ---------------------------------------------------------------------------------------------------------------------
casePP :: FilePath -> FilePath -> IO [Res]
casePP exe dir = do
  let negLs = map B.pack ["[PP] H 0", "[PP] C 0", "[PP] C 1", "[PP] H 1"]
  rNeg <- report "pp-negctl" (alternationErrors "[PP]" 2 negLs > 0 && alternationErrors "[PP]" 2 (sortPair negLs) == 0)
            "(a swapped H/C pair is flagged; the ordered list is clean)"
  outH <- mkFile (dir </> "pp.out")
  errH <- mkFile (dir </> "pp.err")
  (ph, _) <- spawnChild exe ["child-pp"] outH errH
  c_close outH >> c_close errH
  code <- waitExit ph 60000
  when (code == Nothing) (c_kill ph)
  out <- B.readFile (dir </> "pp.out")
  let ls = tagged (B.pack "[PP] ") out
      errs = alternationErrors "[PP]" 10000 ls
  r <- report "pp" (code == Just 0 && errs == 0)
         ("exit=" ++ show code ++ " lines=" ++ show (length ls) ++ " orderErrors=" ++ show errs)
  pure [rNeg, r]
  where
    sortPair [a, b, c, d] = [a, b, d, c]
    sortPair xs = xs

-- ---------------------------------------------------------------------------------------------------------------------
-- The target is a 4 KB pipe the parent starts reading only 1 s after the spawn, so at the crash the writer is blocked
-- with ~150 KB in the ring: only the exit / abort flush can get those lines out.
caseAV :: FilePath -> FilePath -> IO [Res]
caseAV exe dir = do
  ra <- run "av"
  rb <- run "abort"
  rn <- run "term"
  pure [ra, rb, rn]
  where
    run m = do
      (rd, wr) <- mkPipe 4096
      errH <- mkFile (dir </> ("av_" ++ m ++ ".err"))
      (ph, _) <- spawnChild exe ["child-av", m] wr errH
      c_close wr >> c_close errH
      rdr <- c_readerStart rd 1000 0
      code <- waitExit ph 30000
      when (code == Nothing) (c_kill ph)
      _ <- c_readerJoin rdr 20000
      out <- readerBytes rdr
      err <- B.readFile (dir </> ("av_" ++ m ++ ".err"))
      let ls = tagged (B.pack "[AV] ") out
          errs = alternationErrors "[AV]" 5000 ls
          lastOK = drop (length ls - 100) ls
                   == drop 9900 (concat [ [B.pack ("[AV] H " ++ show i), B.pack ("[AV] C " ++ show i)] | i <- [0 .. 4999 :: Int] ])
          final = any (\l -> B.isPrefixOf (B.pack "[LOGQ] ch=out") l && B.isInfixOf (B.pack "final=1") l) (B.lines out)
          ghcAV = B.isInfixOf (B.pack "Access violation") err
          common = "exit=" ++ show code ++ " lines=" ++ show (length ls) ++ " orderErrors=" ++ show errs
                   ++ " last100=" ++ show lastOK ++ " finalLine=" ++ show final
      case m of
        "av"    -> report "av" (errs == 0 && lastOK && final && ghcAV) (common ++ " ghcAccessViolationLine=" ++ show ghcAV)
        "abort" -> report "abort" (errs == 0 && lastOK) common
        _       -> report "av-negctl" (length ls < 5000) (common ++ " (TerminateProcess must LOSE the ring: fires when < 5000 of 10000 arrive)")

-- ---------------------------------------------------------------------------------------------------------------------
caseProbe :: FilePath -> FilePath -> IO [Res]
caseProbe exe dir = do
  r1 <- run "probe" []
  r2 <- run "probe-native" ["+RTS", "--io-manager=native", "-RTS"]
  pure [r1, r2]
  where
    run name rts = do
      outH <- mkFile (dir </> (name ++ ".out"))
      errH <- mkFile (dir </> (name ++ ".err"))
      (ph, _) <- spawnChild exe (rts ++ ["child-probe"]) outH errH
      c_close outH >> c_close errH
      code <- waitExit ph 30000
      when (code == Nothing) (c_kill ph)
      out <- B.readFile (dir </> (name ++ ".out"))
      err <- B.readFile (dir </> (name ++ ".err"))
      let has s b = B.isInfixOf (B.pack s) b
          on = has "[LOGQ] on" out && has "exitHook=1" out && has "abortHook=1" out
          probeLine = has "[LOGQ] probe ch=out nonce=" out && has "[LOGQ] probe ch=err nonce=" err
          bypass = has "[LOGQ] BYPASS" err
          native = has "[LOGQ] BYPASS io-manager=native" err
          rejected = has "unknown RTS option" err || (has "--io-manager" err && not native)
          d = "exit=" ++ show code ++ " on=" ++ show on ++ " probeLines=" ++ show probeLine ++ " bypass=" ++ show bypass
      if null rts
        then report "probe" (code == Just 0 && on && probeLine && not bypass) d
        else if rejected
          then putStrLn "[LOGQ-SELFTEST] probe-native SKIP (this RTS rejects --io-manager=native)" >> pure (Res name True "SKIP")
          else report "probe-native" (native && code == Just 0) (d ++ " nativeBypass=" ++ show native)

-- ---------------------------------------------------------------------------------------------------------------------
caseKill :: FilePath -> FilePath -> IO [Res]
caseKill exe dir = do
  rf <- run False
  rb <- run True
  pure [rf, rb]
  where
    run block = do
      let name = if block then "kill-block" else "kill-free"
          tag = B.pack (if block then "[KB] " else "[KF] ")
      (rd, wr) <- mkPipe 4096
      errH <- mkFile (dir </> (name ++ ".err"))
      (ph, pid) <- spawnChild exe ["child-kill", if block then "block" else "free"] wr errH
      c_close wr >> c_close errH
      sec <- c_sectionOpen pid 5000                    -- the guard opens the section BEFORE the kill
      rdr0 <- if block then pure nullPtr else c_readerStart rd 0 0
      done <- c_doneWait pid 20000
      threadDelay 300000
      qKill <- fromIntegral <$> c_qpc :: IO Integer
      c_kill ph
      sv <- if sec == nullPtr then pure (replicate 24 0) else sectionRead sec
      rdr <- if block then c_readerStart rd 0 0 else pure rdr0
      _ <- c_readerJoin rdr 20000
      total <- fromIntegral <$> c_readerTotal rdr :: IO Integer
      out <- readerBytes rdr
      let got = length (tagged tag out)
          (accL, accB, wrL, wrB, inW) = (sv !! 8, sv !! 9, sv !! 10, sv !! 11, sv !! 12)   -- ch=out
          qpf = max 1 (sv !! 17)
          stalledMs = if inW == 0 then 0 else ((qKill - inW) * 1000) `div` qpf   -- [LOGQ-KILL] writerStalledMs
          lostL = accL - wrL
          lostB = accB - wrB
          d = "done=" ++ show done ++ " received=" ++ show total ++ " writtenBytes=" ++ show wrB ++ " lostBytes=" ++ show lostB
              ++ " lostLines=" ++ show lostL ++ " tagLinesReceived=" ++ show got ++ " writerStalledMs=" ++ show stalledMs
      if block
        then report name (sec /= nullPtr && done == 1 && total == wrB && lostL == fromIntegral (2000 - got) && lostL > 0)
               (d ++ " (exact: received == writtenBytes and lostLines == 2000 - received tag lines; lost > 0)")
        else report name (sec /= nullPtr && done == 1 && lostB == 0 && lostL == 0 && got == 2000 && total == wrB) d

-- ---------------------------------------------------------------------------------------------------------------------
caseSpawn :: FilePath -> FilePath -> IO [Res]
caseSpawn exe dir = do
  r1 <- run True
  r2 <- run False
  pure [r1, r2]
  where
    run viaRP = do
      let name = if viaRP then "spawn" else "spawn-negctl"
      outH <- mkFile (dir </> (name ++ ".out"))
      errH <- mkFile (dir </> (name ++ ".err"))
      t0 <- nowMs
      (ph, _) <- spawnChild exe ["child-spawner", if viaRP then "rp" else "raw"] outH errH
      c_close outH >> c_close errH
      code <- waitExit ph 15000
      t1 <- nowMs
      when (code == Nothing) (c_kill ph)
      let waitLate n = do
            e <- B.readFile (dir </> (name ++ ".err"))
            if B.isInfixOf (B.pack "[GC] late") e || n <= (0 :: Int) then pure e else threadDelay 250000 >> waitLate (n - 1)
      err <- waitLate 40
      out <- B.readFile (dir </> (name ++ ".out"))
      let hello = B.isInfixOf (B.pack "[GC] hello") err
          late = B.isInfixOf (B.pack "[GC] late") err
          noLeak = B.isInfixOf (B.pack "inheritLeak=0") out
          exitMs = t1 - t0
          d = "exit=" ++ show code ++ " exitMs=" ++ show (round exitMs :: Int) ++ " gcHello=" ++ show hello
              ++ " gcLateAfterOurExit=" ++ show late ++ " inheritLeak0=" ++ show noLeak
      if viaRP
        then report name (code == Just 0 && exitMs < 3000 && hello && late && noLeak) d
        else report name (not late) (d ++ " (stock Inherit hands the child our pipe value: its late line must be lost)")

-- ---------------------------------------------------------------------------------------------------------------------
caseFrames :: FilePath -> FilePath -> IO [Res]
caseFrames exe dir = do
  (f0, _, _, _) <- run "frames-free" False False 60
  (f1, drops, exitAfter, code1) <- run "frames-blocked" True False 60
  (fn, _, _, _) <- run "frames-negctl" True True 8
  let field k s = case [ drop (length k + 1) w | w <- words s, (k ++ "=") `isPrefixOf` w ] of
                    (v : _) -> read v :: Double
                    _ -> -1
      p99a = field "p99Ms" f0; p99b = field "p99Ms" f1; maxb = field "maxMs" f1
      bar = max (1.25 * p99a) (p99a + 2)
      lastF s = maximum (0 : [ read (drop 2 w) :: Int | w <- words s, "f=" `isPrefixOf` w ])
  ra <- report "frames" (code1 == Just 0 && p99a > 0 && p99b <= bar && maxb < 100 && drops > 0 && exitAfter <= 3500)
          ("free.p99Ms=" ++ show p99a ++ " blocked.p99Ms=" ++ show p99b ++ " bar=" ++ show bar ++ " blocked.maxMs=" ++ show maxb
           ++ " drops=" ++ show drops ++ " exitAfterLoopMs=" ++ show (round exitAfter :: Int) ++ " exit=" ++ show code1)
  rn <- report "frames-negctl" (lastF fn < 120)
          ("OPENGIRL_LOGQ=0 on the blocked target: last progress frame=" ++ show (lastF fn) ++ " of ~480 (fires when < 120)")
  pure [ra, rn]
  where
    run :: String -> Bool -> Bool -> Int -> IO (String, Integer, Double, Maybe Int)
    run name blocked logqOff secs = do
      (rd, wr) <- mkPipe 4096
      errH <- mkFile (dir </> (name ++ ".err"))
      let res = dir </> (name ++ ".res")
      when logqOff (setEnv "OPENGIRL_LOGQ" "0")
      t0 <- nowMs
      (ph, pid) <- spawnChild exe ["child-frames", show secs, "1024", res] wr errH
      when logqOff (unsetEnv "OPENGIRL_LOGQ")
      c_close wr >> c_close errH
      sec <- if logqOff then pure nullPtr else c_sectionOpen pid 5000
      rdr <- if blocked then pure nullPtr else c_readerStart rd 0 2
      code <- waitExit ph (if logqOff then 10000 else fromIntegral (secs * 1000 + 30000))
      t1 <- nowMs
      when (code == Nothing) (c_kill ph)
      unless (rdr == nullPtr) (c_readerJoin rdr 10000 >> pure ())
      sv <- if sec == nullPtr then pure (replicate 24 0) else sectionRead sec
      s <- readFile res
      length s `seq` pure (s, sv !! 6 + sv !! 14, (t1 - t0) - fromIntegral secs * 1000, code)   -- dropBytes err + out
