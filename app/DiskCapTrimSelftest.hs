-- | disk-cap-trim-selftest (lane-BUG 2026-11-12, TRIMFIX).
--
-- The real 'Viewer.DiskCacheCap' eviction sweep, run over real files with an INJECTED index.
--
-- The bug: the sweep re-reads each candidate's access time and KEEPS the file when the real
-- time is newer than the indexed one. With one sweep, an index whose times all lag the disk
-- (the fast walk's listing after a session that read the cache) keeps EVERY file and stops
-- above the low mark. Seen on BoxName: trim 9.45 GB -> 5.54 GB under a 5.0 GB cap, low 4.5 GB.
--
--   A  NEG  lagging index, 1 sweep (the old code)   -> must STOP SHORT (nothing deleted)
--   B  FIX  lagging index, the shipped sweep bound  -> must reach the low mark
--   C  ORDER (same run as B)                        -> the deleted files are the OLDEST by real
--                                                      access time; the newest half survives
--   D  CTRL accurate index, 1 sweep                 -> reaches the low mark (the old code was
--                                                      right whenever the index did not lag)
--   E  CTRL already at / under the low mark         -> deletes nothing
--
-- [DISKCAP-SCOPE 2026-11-25] the index scope, the one key form, the failed delete:
--   L  COLD = WARM: noted writes into an empty root, then a fresh walk -> the same Haskell total;
--                   the engine trees (files written with no note) are not indexed
--   L2 NEG the walk with nothing excluded (the scope before)           -> counts the engine trees
--   M  WARM HIT spelled as the writers spell it                        -> refreshes the walked entry
--   M2 WARM REWRITE of a walked file at a new size                     -> the total moves by the delta only
--   N  FAILED DELETE (an indexed file already gone)                    -> its bytes leave the total
--
-- [F22 + F7a] lane-HPFEED 2026-11-29 (paper lane-HPFEED_FETCHHOLD_DIAG_PAPER_2026-11-29.md sec 22.11 / 22.12):
--   P1 F22 FIX  j2c + ".partial" marker pairs, markers oldest -> no marker deleted while its j2c is on disk
--   P2 F22 FIX  (same run) exact survivors; markers go WITH their j2c; a stale marker entry is skipped
--   PN F22 NEG  the go before F22, same tree                            -> 3 marked j2c lose their markers
--   P3 F22 FIX  (same run) an INDEXED orphan marker with the oldest atime -> KEPT (never a victim alone, paper 22.18)
--   PN3 F22 NEG (the PN run) the pre-F22 go                            -> deletes that orphan marker
--   R1 F22 FIX  an UNINDEXED marker newer than the deleted j2c (TEX-WB's marker-first write) -> KEPT (paper 22.16)
--   RN F22 NEG  9a3b971cf's by-path marker delete, same tree            -> the new marker is deleted
--   Q  F7a EQ   SF.getAccessTime (safe) == directory getAccessTime, 40 files, sub-second times
--   Q2 F7a NEG  the same comparison against directory's value + 1 s     -> all 40 unequal
--   Q3 F7a      a missing file = Nothing in both modes; Q4 the opt-out (Old) = directory's value
--
-- [RTREAD] lane-HPFEED 2026-11-29 (paper sec 22.21): the render-thread stats read never blocks on the index
--   S  RTREAD FIX  the index held 200 ms (as a trim holds it): the peek returns in < 50 ms with the cached value (R1, Envy 07f3a801)
--   S2 RTREAD      an unheld peek returns the FRESH value (the cache follows a successful read)
--   SN RTREAD NEG  the blocking read under the same hold                -> waits >= 150 ms
--
-- [TRIM-OFFLOCK] lane-HPFEED 2026-11-30 (paper lane-HPFEED_TRIM_OFFLOCK_PAPER_2026-11-29.md sec 4 / 7 / 8): the trim no
-- longer runs inside the index hold. Groups O2 / O5 / O6 / O7 (always, temp dir), O1 / O3 / O8 (with --dir).
-- See the [TRIM-OFFLOCK] block above 'main'.
--
-- [DISKGUARD-UI] lane-DEVTOOLS 2026-12-04 (Envy [227edc]): pure text, no files. TX1-TX8 the notice words (PAUSED vs
-- clamped), the GB to free, the Preferences line in all five states, and the WHEN of the notice = master's condition.
-- TX2 is the NEG: master's one sentence for a paused cache, run through the same PAUSED predicate, must fail it.
-- TX9 HEAP: the stored guard reading is a constructor with 0 thunks after each kind of write; TX10 = its NEG (the old
-- atomicModifyIORef' publish leaves a selector thunk); TX11 the notice latch (paused once even after clamped, max 2).
-- TX12 (r3): with dcsFree held, hs-render's readout (diskFreeStats) returns in < 10 ms with the last reading; TX12N = its
-- NEG (the blocking readFree read times out behind the same hold).
--
-- Usage: disk-cap-trim-selftest [--dir DIR]. --dir DIR (absent or empty, on a volume with ~3.6 GB
-- booked) adds the scale cases. Exit 0 = PASS, 1 = FAIL, 2 = VOID, 3 = usage.
-- No args: a few seconds; --dir: about a minute.
module Main (main) where

import qualified OpenGirl.Env
import           Control.Monad      (forM, forM_, unless, when)
import qualified Data.ByteString    as BS
import           Data.Int           (Int64)
import           Data.IORef
import           Data.Time.Calendar (fromGregorian)
import           Data.Time.Clock    (UTCTime (..), addUTCTime)
import           System.Directory   (createDirectoryIfMissing, doesFileExist,
                                     getAccessTime, getTemporaryDirectory,
                                     removePathForcibly, setAccessTime,
                                     doesDirectoryExist, getFileSize, listDirectory,
                                     getCurrentDirectory, setCurrentDirectory)
import           System.Exit        (exitFailure, exitSuccess)
import           System.FilePath    ((</>), takeDirectory)
import           System.IO          (hFlush, stdout)
import           System.IO.Error    (mkIOError, fullErrorType, permissionErrorType, userErrorType)
import           Control.Exception  (toException)
import           Data.Maybe         (isNothing)
import           Data.List          (isSuffixOf)                                   -- [F22] lane-HPFEED
import qualified Viewer.SafeFile    as SF                                          -- [F7a] lane-HPFEED
import           Viewer.DiskCacheCap (SweepRule (..), evictDownRuleForTest)       -- [F22] lane-HPFEED
import           Viewer.DiskCacheCap (diskCapStatsPeekSt, holdIndexForTest)       -- [RTREAD] lane-HPFEED
import           Control.Concurrent  (forkIO)                                      -- [RTREAD]
import           Control.Concurrent.MVar (newEmptyMVar, takeMVar, putMVar)         -- [RTREAD]
import           GHC.Clock           (getMonotonicTimeNSec)                        -- [RTREAD]
import           Control.Concurrent  (threadDelay)                                 -- [TRIM-OFFLOCK] lane-HPFEED
import           Control.Concurrent.MVar (MVar, newMVar, readMVar, tryPutMVar, tryTakeMVar) -- [TRIM-OFFLOCK]
import           Control.Exception   (BlockedIndefinitelyOnMVar (..), SomeException, fromException, try) -- [TRIM-OFFLOCK]
import           Control.Monad       (replicateM)                                  -- [TRIM-OFFLOCK]
import           Data.List           (sort)                                        -- [TRIM-OFFLOCK]
import           Data.Maybe          (isJust, listToMaybe)                         -- [TRIM-OFFLOCK]
import           Data.Word           (Word64)                                      -- [TRIM-OFFLOCK]
import           System.Directory    (removeDirectory, removeFile)                 -- [TRIM-OFFLOCK]
import           System.Environment  (getArgs)                                     -- [TRIM-OFFLOCK]
import           System.Exit         (ExitCode (..), exitWith)                     -- [TRIM-OFFLOCK]
import           System.Timeout      (timeout)                                     -- [TRIM-OFFLOCK]
import           Viewer.DiskCacheCap (DiskCapState, StepHook, noteCacheWriteRuleForTest)  -- [TRIM-OFFLOCK]
import           Viewer.DiskCacheCap (DiskGuardView (..), DiskGuardShow (..), diskNoticeText, diskGuardLine,
                                      diskFreeUpGB, NoticeKind (..), noticeLatch, freeViewForTest)
                                                                                   -- [DISKGUARD-UI] lane-DEVTOOLS
import           Data.List           (isInfixOf)                                   -- [DISKGUARD-UI]
import           Viewer.DiskCacheCap (holdFreeForTest, diskFreeStats, installCapForTest) -- [DISKGUARD-UI r3] TX12
import qualified GHC.Exts.Heap       as H                                          -- [DISKGUARD-UI] TX9 / TX10

import           Viewer.DiskCacheCap (evictDownForTest, evictMaxPasses,
                                      newDiskCapStateForTest, cacheWriteAdmitSt, noteCacheWriteSt,
                                      noteCacheWriteFailedWith, diskFreeStatsSt, diskCapStatsSt,
                                      walkWindowAdmitWith, cacheWriteAdmitPeek,
                                      noteCacheHitSt, indexWalkWith, engineTrees, entryForTest)

nFiles :: Int
nFiles = 40

fileSz :: Int64
fileSz = 1000

lowMark :: Int64
lowMark = 20000          -- half of the 40 x 1000 bytes

-- | Fresh directory of 'nFiles' files; file i gets REAL access time base + i minutes.
mkTree :: FilePath -> IO [FilePath]
mkTree = mkTreeN nFiles

-- | 'mkTree' with @n@ files.
mkTreeN :: Int -> FilePath -> IO [FilePath]
mkTreeN n dir = do
  removePathForcibly dir
  createDirectoryIfMissing True dir
  forM [0 .. n - 1] $ \i -> do
    let p = dir </> ("f" ++ (if i < 10 then "0" else "") ++ show i ++ ".bin")
    BS.writeFile p (BS.replicate (fromIntegral fileSz) 0x42)
    setAccessTime p (addUTCTime (fromIntegral (i * 60)) base)
    pure p
  where base = UTCTime (fromGregorian 2026 6 1) 0

-- | An index time far older than any real access time above: every entry LAGS.
lagTime :: UTCTime
lagTime = UTCTime (fromGregorian 2020 1 1) 0

survivors :: [FilePath] -> IO [Bool]
survivors = mapM doesFileExist

-- | Bytes really in a directory: the cache's share of the fake volume in the free-disk arms.
dirBytes :: FilePath -> IO Int64
dirBytes dir = do
  ok <- doesDirectoryExist dir
  if not ok then pure 0 else do
    fs <- listDirectory dir
    sum <$> mapM (\f -> fromIntegral <$> getFileSize (dir </> f)) fs

-- ===== [TRIM-OFFLOCK] lane-HPFEED 2026-11-30 (begin). Paper memory/lanes/lane-HPFEED_TRIM_OFFLOCK_PAPER_2026-11-29.md
-- sec 4 / 7 / 8; Envy READ 38A8CBCB + GLANCE of sec 8 D53D3A3D. The trim takes the index for ONE victim at a time and
-- 'sweepLock' (one trimmer) for its whole run. Every wait below is under T = 60 s: a timeout or a
-- BlockedIndefinitelyOnMVar prints "FAIL DEADLOCK? <case> <wait>" = a FAIL, never a VOID (R4). VOID = a setup that did
-- not reach its files, or a trim that did not run / did not reach its pause step.
-- 'sweepLock' is process-global, so the cases run one after another.
--   O2  same-path race (rider 1): a trim paused after victim 3; a LATER victim v is re-fetched (1500 B, atime OLD or
--       fresh) and noted. NEW: v on disk + indexed at 1500 B.
--   O6  forced pass 2 (R3): pass 1 keeps every file. NEW: >= 2 passes, evicted > 0, reaches low.
--   O7a a second over-cap note during a paused trim returns < 50 ms.
--   O7b disk-set cap: a loser leaves fvAdmit as it was; the trimmer sets it from its fresh read. No NEG (disclosed).
--   O5  after every case: each tracked path indexed iff on disk at the indexed size; index total == on-disk bytes of
--       the indexed files + the index-only bytes; entry count matches; evicted == tracked files gone.
--   O1  (--dir) N = 8000 real files x 434714 B + index-only filler to the cap; one over-cap note = one trim of 7901
--       files. 20 hits fired from the step hook inside the trim. NEW: wait median < 5 ms AND max < 50 ms.
--       O3 prints trim ms, files, pick ms, per-step gap median / max, msPerFile.
--   O8  (--dir) lock-order stress during one O1-scale trim (NEW): every thread finishes within T, then O5.

data Off = Off
  { oCheck :: String -> Bool -> String -> IO ()   -- main's counted 'check'
  , oVoid  :: String -> IO ()                     -- a VOID reason
  , oFail  :: String -> IO ()                     -- a FAIL line outside a check (counts as failed)
  , oDead  :: IORef Int                           -- FAIL DEADLOCK? lines printed
  }

offT :: Int
offT = 60 * 1000000

offDead :: Off -> String -> IO ()
offDead o s = modifyIORef' (oDead o) (+ 1) >> oFail o ("DEADLOCK? " ++ s)

offWait :: Off -> String -> String -> IO a -> IO (Maybe a)
offWait o cs w act = do
  r <- try (timeout offT act)
  case r of
    Right (Just a)                 -> pure (Just a)
    Right Nothing                  -> Nothing <$ offDead o (cs ++ " " ++ w ++ " (timeout, T = 60 s)")
    Left BlockedIndefinitelyOnMVar -> Nothing <$ offDead o (cs ++ " " ++ w ++ " (BlockedIndefinitelyOnMVar)")

offFork :: IO a -> IO (MVar (Either SomeException a))
offFork act = do
  mv <- newEmptyMVar
  _ <- forkIO (try act >>= putMVar mv)
  pure mv

offJoin :: Off -> String -> String -> MVar (Either SomeException a) -> IO (Maybe a)
offJoin o cs w mv = do
  r <- offWait o cs w (takeMVar mv)
  case r of
    Nothing        -> pure Nothing
    Just (Right a) -> pure (Just a)
    Just (Left e)
      | Just BlockedIndefinitelyOnMVar <- fromException e
                   -> Nothing <$ offDead o (cs ++ " " ++ w ++ " (BlockedIndefinitelyOnMVar in its thread)")
      | otherwise  -> Nothing <$ oFail o (cs ++ " " ++ w ++ " threw: " ++ show e)

offMs :: Word64 -> Word64 -> Double
offMs a b = fromIntegral (b - a) / 1e6

offF1, offF3 :: Double -> String
offF1 x = show (fromIntegral (round (x * 10) :: Integer) / 10 :: Double)
offF3 x = show (fromIntegral (round (x * 1000) :: Integer) / 1000 :: Double)

offMedMax :: [Double] -> (Double, Double)
offMedMax [] = (0, 0)
offMedMax xs = let s = sort xs in (s !! (length s `div` 2), last s)

-- | A trim on its own thread, paused ONCE at step @at@ (the hook runs with no lock held).
data Paused = Paused { pEv :: MVar Bool, pResume :: MVar (), pDone :: MVar (Either SomeException ()) }

offStartPaused :: Int -> (StepHook -> IO ()) -> IO Paused
offStartPaused at trim = do
  tok    <- newMVar ()
  ev     <- newEmptyMVar
  resume <- newEmptyMVar
  done   <- newEmptyMVar
  let hook i = when (i == at) $ do
        t <- tryTakeMVar tok
        case t of
          Just () -> tryPutMVar ev True >> takeMVar resume
          Nothing -> pure ()
  _ <- forkIO $ do
    r <- try (trim hook)
    putMVar done r
    () <$ tryPutMVar ev False          -- the call returned before the pause step (VOID), or after it (unread)
  pure (Paused ev resume done)

-- | Just True = paused at the step; Just False = the trim returned first; Nothing = FAIL DEADLOCK? printed.
offAwaitPause :: Off -> String -> Paused -> IO (Maybe Bool)
offAwaitPause o cs p = offWait o cs "pause" (takeMVar (pEv p))

offResume :: Paused -> IO ()
offResume p = () <$ tryPutMVar (pResume p) ()

data Small = Small { smReal :: [FilePath], smFill :: [(FilePath, Int64)], smTrig :: FilePath, smCap :: Int64 }

-- | A small cache in @dir@: @nReal@ real 1000 B files indexed 2030 + i s (later than any real access time, so the
-- access-time re-check never keeps one), @nFill@ index-only entries (2031 + j s, no file), cap = their sum (not over),
-- and a 1000 B trigger file on disk. The case's note of the trigger (indexed "now" = the first victim) pushes the index
-- over = one trim to 0.9 x cap. 40 + 160: the trim takes the trigger + 20 real files.
offSmall :: FilePath -> Int -> Int -> IO (Small, [(FilePath, (Int64, UTCTime))])
offSmall dir nReal nFill = do
  removePathForcibly dir
  createDirectoryIfMissing True dir
  let tR   = UTCTime (fromGregorian 2030 1 1) 0
      tF   = UTCTime (fromGregorian 2031 1 1) 0
      rp i = dir </> ("r" ++ (if i < 10 then "0" else "") ++ show i ++ ".j2c")
      fp j = dir </> "fill" </> ("f" ++ show j ++ ".j2c")
      trig = dir </> "trig.j2c"
  forM_ (trig : map rp [0 .. nReal - 1]) $ \p -> BS.writeFile p (BS.replicate (fromIntegral fileSz) 0x42)
  let es = [ (rp i, (fileSz, addUTCTime (fromIntegral i) tR)) | i <- [0 .. nReal - 1] ]
        ++ [ (fp j, (fileSz, addUTCTime (fromIntegral j) tF)) | j <- [0 .. nFill - 1] ]
  pure ( Small (map rp [0 .. nReal - 1]) [ (fp j, fileSz) | j <- [0 .. nFill - 1] ] trig
               (fromIntegral (nReal + nFill) * fileSz)
       , es )

-- | O5 accounting. @orig@ = tracked files on disk at setup (evictions come only from these), @extra@ = tracked files
-- written later, @io@ = index-only entries (no file by construction) with their sizes.
offO5 :: DiskCapState -> [FilePath] -> [FilePath] -> [(FilePath, Int64)] -> IO (Bool, String)
offO5 st orig extra io = do
  (nF, tot, _, ev, _) <- diskCapStatsSt st
  rows <- forM (orig ++ extra) $ \p -> do
    e  <- entryForTest st p
    ex <- doesFileExist p
    sz <- if ex then fromIntegral <$> getFileSize p else pure (-1)
    pure (p, fmap fst e, ex, sz :: Int64)
  ios <- forM io $ \(p, s) -> (\e -> (fmap fst e == Just s, s)) <$> entryForTest st p
  origOn <- length . filter id <$> mapM doesFileExist orig
  let bad  = [ p | (p, e, ex, sz) <- rows, maybe ex (\s -> not ex || s /= sz) e ]
      dB   = sum [ sz | (_, Just _, True, sz) <- rows ]
      nIdx = length [ () | (_, Just _, _, _) <- rows ]
      ioB  = sum [ s | (True, s) <- ios ]
      nIo  = length (filter fst ios)
      gone = length orig - origOn
      ok   = null bad && tot == dB + ioB && nF == nIdx + nIo && ev == gone
  pure (ok, "indexTotal=" ++ show tot ++ " onDiskIndexed=" ++ show dB ++ " indexOnly=" ++ show ioB ++ " entries="
            ++ show nF ++ "/" ++ show (nIdx + nIo) ++ " evicted=" ++ show ev ++ " gone=" ++ show gone
            ++ " mismatched=" ++ show (length bad) ++ concatMap (' ' :) (take 2 bad))

-- | O2, the same-path race (rider 1). Paused after victim 3 (trigger, r00, r01); v = r09, a LATER victim.
offO2 :: Off -> FilePath -> String -> SweepRule -> Bool -> IO ()
offO2 o root tag rule oldAtime = do
  let cs = "O2 " ++ tag
  (sm, es) <- offSmall (root </> ("oo2" ++ tag)) 40 160
  st <- newDiskCapStateForTest (smCap sm) 0 0 0 (\_ -> pure Nothing) es
  let v = smReal sm !! 9
  p  <- offStartPaused 3 (\h -> noteCacheWriteRuleForTest rule h st (smTrig sm) fileSz)
  mE <- offAwaitPause o cs p
  case mE of
    Nothing    -> offResume p
    Just False -> oVoid o (cs ++ ": the trim ended before step 3")
    Just True  -> do
      BS.writeFile v (BS.replicate 1500 0x43)                 -- the re-fetch: a fresh file at a new size
      when oldAtime $ setAccessTime v lagTime                 -- the worst case: the atime re-check cannot save it
      mN <- offWait o cs "re-fetch note" (noteCacheWriteSt st v 1500)
      offResume p
      mD <- offJoin o cs "trim" (pDone p)
      when (isJust mN && isJust mD) $ do
        onV <- doesFileExist v
        szV <- if onV then getFileSize v else pure (-1)
        eV  <- entryForTest st v
        (ok5, d5) <- offO5 st (smTrig sm : smReal sm) [] (smFill sm)
        let det = "v onDisk=" ++ show onV ++ " size=" ++ show szV ++ " indexed=" ++ show (fmap fst eV)
        oCheck o (cs ++ " FIX v kept on disk + indexed at its new size")
               (onV && szV == 1500 && fmap fst eV == Just 1500) det
        oCheck o ("O5 " ++ cs ++ " accounting exact") ok5 d5

-- | O6, a forced pass 2 (R3). 40 real files indexed at lagTime (2020), REAL atimes newer (mkTreeN), and a trigger whose
-- atime is set to 2030: pass 1 keeps every file by construction; pass 2 (fresh snapshot) sorts by the real times.
offO6 :: Off -> FilePath -> String -> SweepRule -> IO ()
offO6 o root tag rule = do
  let cs  = "O6 " ++ tag
      dir = root </> ("oo6" ++ tag)
      low = 36000 :: Int64                                    -- round (40000 x 0.9): the test state's low mark
  ps <- mkTreeN nFiles dir
  let trig = dir </> "trig.j2c"
  BS.writeFile trig (BS.replicate (fromIntegral fileSz) 0x42)
  setAccessTime trig (UTCTime (fromGregorian 2030 1 1) 0)
  st <- newDiskCapStateForTest (fromIntegral nFiles * fileSz) 0 0 0 (\_ -> pure Nothing)
          [ (p, (fileSz, lagTime)) | p <- ps ]
  passes <- newIORef (0 :: Int)
  m <- offWait o cs "trim"
         (noteCacheWriteRuleForTest rule (\i -> when (i == 0) (modifyIORef' passes (+ 1))) st trig fileSz)
  when (isJust m) $ do
    np <- readIORef passes
    (_, tot, _, ev, _) <- diskCapStatsSt st
    (ok5, d5) <- offO5 st (trig : ps) [] []
    let det = "passes=" ++ show np ++ " evicted=" ++ show ev ++ " total=" ++ show tot ++ " low=" ++ show low
    oCheck o (cs ++ " FIX >= 2 passes, reaches low") (np >= 2 && ev > 0 && tot <= low) det
    oCheck o ("O5 " ++ cs ++ " accounting exact") ok5 d5

-- | O7a: a second over-cap note (production 'noteCacheWriteSt') while a trim is paused after step 3.
offO7a :: Off -> FilePath -> String -> SweepRule -> IO ()
offO7a o root tag rule = do
  let cs  = "O7a " ++ tag
      dir = root </> ("oo7a" ++ tag)
  (sm, es) <- offSmall dir 40 160
  st <- newDiskCapStateForTest (smCap sm) 0 0 0 (\_ -> pure Nothing) es
  let lo = dir </> "loser.j2c"
  BS.writeFile lo (BS.replicate 5000 0x44)       -- 5000 B: its insert is OVER the cap (203000 > 200000)
  p  <- offStartPaused 3 (\h -> noteCacheWriteRuleForTest rule h st (smTrig sm) fileSz)
  mE <- offAwaitPause o cs p
  case mE of
    Nothing    -> offResume p
    Just False -> oVoid o (cs ++ ": the trim ended before step 3")
    Just True  -> do
      lres <- offFork $ do
        t0 <- getMonotonicTimeNSec
        noteCacheWriteSt st lo 5000
        t1 <- getMonotonicTimeNSec
        pure (offMs t0 t1)
      early <- timeout 300000 (readMVar lres)                -- did the loser return while the trim was still paused?
      offResume p
      mL <- offJoin o cs "loser note" lres
      mD <- offJoin o cs "trim" (pDone p)
      case (mL, mD) of
        (Just ms, Just ()) -> do
          (ok5, d5) <- offO5 st (smTrig sm : lo : smReal sm) [] (smFill sm)
          let det = "loserMs=" ++ offF1 ms ++ " returnedWhilePaused=" ++ show (isJust early)
          oCheck o (cs ++ " FIX the loser returns < 50 ms while the trim is paused") (ms < 50 && isJust early) det
          oCheck o ("O5 " ++ cs ++ " accounting exact") ok5 d5
        _ -> pure ()

-- | O7b (NEW only; no NEG, disclosed): the injected volume reader records fvAdmit at each read. The loser's read runs
-- right after its busy return; the trimmer's right after its post-sweep admit decision.
--   index: marker m 8000 B (never a victim alone), r0 / r1 1000 B; reserve 1e9; first read free = reserve + 2000 =>
--   capE 12000 (< the 100000 cap), admit True. Trimmer: t 3000 B => 13000 > 12000 => trim (low 10800), paused after
--   step 1 (t deleted). In the pause: loser l 4000 B (its read: free = reserve + 1000 => capE 15000, admit True), then
--   an index-only x 4000 B (holdIndexForTest: no read). Resume: r0, r1 go, m is skipped => total 16000 > capE 15000
--   < cap => the trimmer sets fvAdmit False, seen at its own read.
offO7b :: Off -> FilePath -> IO ()
offO7b o root = do
  let cs   = "O7b NEW"
      dir  = root </> "oo7b"
      tR   = UTCTime (fromGregorian 2030 1 1) 0
      resv = 1000000000 :: Int64
      mk q n = BS.writeFile q (BS.replicate n 0x42)
      fm = dir </> "m.j2c.partial"
      r0 = dir </> "r0.j2c"
      r1 = dir </> "r1.j2c"
      ft = dir </> "t.j2c"
      fl = dir </> "l.j2c"
      fx = dir </> "x.j2c"
  removePathForcibly dir
  createDirectoryIfMissing True dir
  mk fm 8000 >> mk r0 1000 >> mk r1 1000 >> mk ft 3000
  freeRef <- newIORef (resv + 2000)
  stRef   <- newIORef (Nothing :: Maybe DiskCapState)
  seen    <- newIORef ([] :: [Maybe Bool])
  let reader _ = do
        ms <- readIORef stRef
        forM_ ms $ \s -> diskFreeStatsSt s >>= \r -> modifyIORef' seen (fmap (\(_, _, _, a, _) -> a) r :)
        f <- readIORef freeRef
        pure (Just (f, 0))
  st <- newDiskCapStateForTest 100000 resv 0 (maxBound `div` 4) reader
          [ (r0, (1000, tR)), (r1, (1000, addUTCTime 1 tR)), (fm, (8000, addUTCTime 2 tR)) ]
  writeIORef stRef (Just st)
  _   <- cacheWriteAdmitSt st                                -- the first volume read (seen: Nothing, no reading yet)
  pre <- diskFreeStatsSt st
  case pre of
    Just (_, _, 12000, True, _) -> do
      p  <- offStartPaused 1 (\h -> noteCacheWriteRuleForTest SweepF22 h st ft 3000)
      mE <- offAwaitPause o cs p
      case mE of
        Nothing    -> offResume p
        Just False -> oVoid o (cs ++ ": the trim ended before step 1")
        Just True  -> do
          mk fl 4000
          writeIORef freeRef (resv + 1000)
          before <- diskFreeStatsSt st
          mL   <- offWait o cs "loser note" (noteCacheWriteSt st fl 4000)
          held <- newEmptyMVar
          mX   <- offWait o cs "index-only insert" (holdIndexForTest st fx 4000 held 0)
          offResume p
          mD   <- offJoin o cs "trim" (pDone p)
          when (isJust mL && isJust mX && isJust mD) $ do
            sn <- reverse <$> readIORef seen
            (_, tot, _, _, _) <- diskCapStatsSt st
            let admB = fmap (\(_, _, _, a, _) -> a) before
                det  = "admitBefore=" ++ show admB ++ " admitAtReads=" ++ show sn ++ " totalAfter=" ++ show tot
                (aL, aT) = case sn of
                  [_, x, y] -> (x, y)
                  _         -> (Nothing, Nothing)              -- not 3 reads: both checks FAIL, det shows them
            oCheck o (cs ++ " a loser leaves fvAdmit as it was") (admB == Just True && aL == Just True) det
            oCheck o (cs ++ " the trimmer sets fvAdmit False from its fresh read") (aT == Just False && tot == 16000) det
            (ok5, d5) <- offO5 st [fm, r0, r1, ft] [fl] [(fx, 4000)]
            oCheck o ("O5 " ++ cs ++ " accounting exact") ok5 d5
    _ -> oVoid o (cs ++ ": the first volume read did not give capE 12000 + admit True: " ++ show pre)

offSzB :: Int64
offSzB = 434714                    -- dw0's mean file size (step 0)

offNReal, offCapFiles :: Int
offNReal    = 8000                 -- Envy: N = 8000 real victim files
offCapFiles = 79000                -- cap = 79000 x 434714 B (32.0 GiB): one over-cap note = one trim of 7901 files

data Scale = Scale { scSt :: DiskCapState, scReal :: [FilePath], scTrig :: FilePath, scFill :: [(FilePath, Int64)]
                   , scOnDisk :: Int }

-- | The O1-scale cache in @sub@: 8000 real files + a trigger in sub\real, indexed 2030 + i s, and 71000 index-only
-- filler entries (2031 + j s) up to the cap. @resv@ 0 = the free-disk guard off (O1); O8 passes a reserve + its reader.
offScale :: FilePath -> Int64 -> (FilePath -> IO (Maybe (Int64, Int64))) -> IO Scale
offScale sub resv reader = do
  let rdir  = sub </> "real"
      tR    = UTCTime (fromGregorian 2030 1 1) 0
      tF    = UTCTime (fromGregorian 2031 1 1) 0
      nFill = offCapFiles - offNReal
      fp j  = sub </> "fill" </> ("f" ++ show j ++ ".j2c")
      blob  = BS.replicate (fromIntegral offSzB) 0x42
      reals = [ rdir </> ("r" ++ show i ++ ".j2c") | i <- [0 .. offNReal - 1] ]
      trig  = rdir </> "trigger.j2c"
  createDirectoryIfMissing True rdir
  forM_ (reals ++ [trig]) $ \p -> BS.writeFile p blob
  n0 <- length <$> listDirectory rdir
  let es = zipWith (\i p -> (p, (offSzB, addUTCTime (fromIntegral i) tR))) [0 :: Int ..] reals
        ++ [ (fp j, (offSzB, addUTCTime (fromIntegral j) tF)) | j <- [0 .. nFill - 1] ]
  st <- newDiskCapStateForTest (fromIntegral offCapFiles * offSzB) resv 0 (maxBound `div` 4) reader es
  pure (Scale st reals trig [ (fp j, offSzB) | j <- [0 .. nFill - 1] ] n0)

-- | Delete exactly the files a scale case wrote (no recursive delete), then its (now empty) dirs.
offScaleClean :: Scale -> [FilePath] -> [FilePath] -> IO ()
offScaleClean sc extra dirs = do
  forM_ (scTrig sc : scReal sc ++ extra) $ \p -> do
    e <- doesFileExist p
    when e (removeFile p)
  forM_ dirs $ \d -> do
    r <- try (removeDirectory d) :: IO (Either SomeException ())
    either (\e -> putStrLn ("NOTE cleanup left " ++ d ++ ": " ++ show e)) pure r

-- | O1 (+ O3 prints). 20 hits on UNINDEXED keys (the same index acquire as a real hit, no entry moves; as step 0), hit k
-- fired from the step hook at step 200 + 380 k, so every hit lands inside the trim.
offO1 :: Off -> FilePath -> String -> SweepRule -> IO ()
offO1 o dir tag rule = do
  let cs  = "O1 " ++ tag
      sub = dir </> ("o1" ++ tag)
  sc <- offScale sub 0 (\_ -> pure Nothing)
  if scOnDisk sc /= offNReal + 1
    then oVoid o (cs ++ ": setup reached " ++ show (scOnDisk sc) ++ " files, want " ++ show (offNReal + 1))
    else do
      let st    = scSt sc
          fires = [ (200 + 380 * k, k) | k <- [0 .. 19] ]
      gos    <- replicateM 20 newEmptyMVar
      stamps <- newIORef ([] :: [(Int, Word64)])
      firedR <- newIORef ([] :: [Int])  -- [B1 FIX] the hits (k) the hook fired during the trim, each once (a 2nd pass
                                        -- re-visits the steps). A fired MVar is EMPTY again once its thread took it,
                                        -- so a post-trim tryPutMVar cannot tell fired from not (B1's late=20 VOID).
      hits   <- forM (zip [0 :: Int ..] gos) $ \(k, g) -> offFork $ do
        takeMVar g
        h0 <- getMonotonicTimeNSec
        noteCacheHitSt st (sub </> "nohit" </> ("h" ++ show k ++ ".j2c"))
        h1 <- getMonotonicTimeNSec
        pure (offMs h0 h1)
      let hook i = do
            tH <- getMonotonicTimeNSec
            modifyIORef' stamps ((i, tH) :)
            forM_ (lookup i fires) $ \k -> do
              ok <- tryPutMVar (gos !! k) ()
              when ok $ modifyIORef' firedR (\ks -> if k `elem` ks then ks else k : ks)
      t0 <- getMonotonicTimeNSec
      m  <- offWait o cs "trim" (noteCacheWriteRuleForTest rule hook st (scTrig sc) offSzB)
      t1 <- getMonotonicTimeNSec
      nFired <- length <$> readIORef firedR         -- the hook runs on THIS thread (offWait = timeout, same thread)
      mapM_ (\g -> tryPutMVar g ()) gos             -- release every hit the trim never fired, so its join returns
      let late = 20 - nFired                        -- hits the trim never fired
      ws   <- forM (zip [0 :: Int ..] hits) $ \(k, h) -> offJoin o cs ("hit " ++ show k) h
      case (m, sequence ws) of
        (Just (), Just waits) -> do
          sts <- reverse <$> readIORef stamps
          (_, _, _, ev, evB) <- diskCapStatsSt st
          fill0 <- entryForTest st (fst (head (scFill sc)))
          let trimMs = offMs t0 t1
              picks  = [ tH | (0, tH) <- sts ]
              gaps   = zipWith offMs (map snd sts) (drop 1 (map snd sts))
              (gMed, gMax) = offMedMax gaps
              (wMed, wMax) = offMedMax waits
              perF   = if ev > 0 then trimMs / fromIntegral ev else 0
          putStrLn $ "O3 " ++ tag ++ " trimMs=" ++ offF1 trimMs ++ " evicted=" ++ show ev ++ " files " ++ show evB
                  ++ " B pickMs=" ++ maybe "n/a" (offF1 . offMs t0) (listToMaybe picks)
                  ++ " passes=" ++ show (length picks) ++ " stepGapMs median=" ++ offF3 gMed ++ " max=" ++ offF1 gMax
                  ++ " msPerFile=" ++ offF3 perF ++ " msPerFile x files=" ++ offF1 (perF * fromIntegral ev)
          putStrLn $ "O1 " ++ tag ++ " HIT-WAITS ms: " ++ unwords (map offF1 waits)
          hFlush stdout
          let voids = [ "a hit fired after the trim (late=" ++ show late ++ ")" | late > 0 ]
                   ++ [ "TRIM-NOT-AT-SCALE evicted=" ++ show ev ++ " (want 7901)" | ev < 7900 ]
                   ++ [ "the sweep reached the filler" | isNothing fill0 ]
          if not (null voids) then oVoid o (cs ++ ": " ++ unwords voids) else do
            let det = "hitWaitMs median=" ++ offF1 wMed ++ " max=" ++ offF1 wMax ++ " n=20 trimMs=" ++ offF1 trimMs
            oCheck o (cs ++ " FIX hit wait median < 5 ms AND max < 50 ms") (wMed < 5 && wMax < 50) det
            (ok5, d5) <- offO5 st (scTrig sc : scReal sc) [] (scFill sc)
            oCheck o ("O5 " ++ cs ++ " accounting exact") ok5 d5
        _ -> pure ()
  offScaleClean sc [] [sub </> "real", sub]

-- | O8, lock-order stress (NEW, production rule): one O1-scale trim. From its first pick to its step 7000 (of ~7901),
-- 8 threads loop: 4 x hits on the newest filler keys, 2 x write + note, 1 x write + note + a disk-full write-fail drop
-- (its refreshFree too), 1 x the render-thread stats peek. The guard is ON with an injected volume: at the pick the
-- volume reads FULL (free 0), so every note's read clamps the cap below the total = every note is OVER and finds
-- sweepLock busy (the tryTake losers), and every refreshFree finds it busy too. At step 7000 the hook stops the threads,
-- joins them (T) and puts the volume back to plenty, so no second trim follows. The trim's low mark was read at its
-- start. O5's evicted == the ORIGINAL files gone: the loop files are noted after the pick and no pass 2 runs.
offO8 :: Off -> FilePath -> IO ()
offO8 o dir = do
  let cs     = "O8 NEW"
      sub    = dir </> "o8"
      ndir   = sub </> "new"
      wdir   = sub </> "wf"
      resv   = 1000000000 :: Int64
      plenty = resv + 10000000000000
  freeRef <- newIORef plenty
  sc <- offScale sub resv (\_ -> (\f -> Just (f, 0)) <$> readIORef freeRef)
  createDirectoryIfMissing True ndir
  createDirectoryIfMissing True wdir
  let st     = scSt sc
      fills  = map fst (take 1000 (reverse (scFill sc)))
      nP n k = ndir </> ("n" ++ show n ++ "_" ++ show k ++ ".j2c")
      wP k   = wdir </> ("w" ++ show k ++ ".j2c")
      ioeFull q = toException (mkIOError fullErrorType "SafeFile.WriteFile: Win32 error 112" Nothing (Just q))
      blob   = BS.replicate (fromIntegral fileSz) 0x45
  go   <- newEmptyMVar
  stop <- newIORef False
  let loopN :: Int -> Int -> (Int -> IO ()) -> IO Int
      loopN cap pause act = readMVar go >> lp 0
        where lp k = do
                s <- readIORef stop
                if s || k >= cap then pure k else act k >> threadDelay pause >> lp (k + 1)
  ths <- mapM offFork $
       [ loopN 20000 500 (\k -> noteCacheHitSt st (fills !! ((n * 251 + k) `mod` 1000))) | n <- [0 .. 3 :: Int] ]
    ++ [ loopN 300 2000 (\k -> BS.writeFile (nP n k) blob >> noteCacheWriteSt st (nP n k) fileSz) | n <- [0, 1 :: Int] ]
    ++ [ loopN 300 2000 (\k -> do
           BS.writeFile (wP k) blob
           noteCacheWriteSt st (wP k) fileSz
           noteCacheWriteFailedWith (Just st) (wP k) (ioeFull (wP k))) ]
    ++ [ loopN 20000 500 (\_ -> () <$ diskCapStatsPeekSt st) ]
  startedR <- newIORef False
  stoppedR <- newIORef False
  let hook i
        | i == 0 = do                                         -- the first pick: the volume reads full, the stress starts
            s <- readIORef startedR
            unless s $ writeIORef startedR True >> writeIORef freeRef 0 >> (() <$ tryPutMVar go ())
        | i == 7000 = do                                      -- inside the trim: stop, join (T), volume back to plenty
            writeIORef stop True
            r <- timeout offT (mapM readMVar ths)
            when (isNothing r) $ offDead o (cs ++ " in-trim join of the stress threads (timeout, T = 60 s)")
            writeIORef freeRef plenty
            writeIORef stoppedR True
        | otherwise = pure ()
  m <- offWait o cs "trim" (noteCacheWriteRuleForTest SweepF22 hook st (scTrig sc) offSzB)
  writeIORef stop True
  writeIORef freeRef plenty
  _ <- tryPutMVar go ()                                       -- release the threads if the trim never picked
  started <- readIORef startedR
  stopped <- readIORef stoppedR                               -- False = the trim never reached step 7000
  ns <- forM (zip [0 :: Int ..] ths) $ \(k, th) -> offJoin o cs ("thread " ++ show k) th
  (_, _, _, ev, _) <- diskCapStatsSt st
  let newFiles = [ nP n k | (n, Just c) <- zip [0, 1 :: Int] (take 2 (drop 4 ns)), k <- [0 .. c - 1] ]
      wfFiles  = case drop 6 ns of
                   (Just c : _) -> map wP [0 .. c - 1]
                   _            -> []
  if scOnDisk sc /= offNReal + 1 || not started || not stopped || ev < 7900
    then oVoid o (cs ++ ": setup files=" ++ show (scOnDisk sc) ++ " started=" ++ show started ++ " stoppedInTrim="
                  ++ show stopped ++ " evicted=" ++ show ev)
    else when (isJust m) $ do
      oCheck o (cs ++ " every stress thread finished within T") (all isJust ns)
             ("iterations=" ++ show ns ++ " evicted=" ++ show ev)
      (ok5, d5) <- offO5 st (scTrig sc : scReal sc) (newFiles ++ wfFiles) (scFill sc)
      oCheck o ("O5 " ++ cs ++ " accounting exact") ok5 d5
  offScaleClean sc (newFiles ++ wfFiles) [ndir, wdir, sub </> "real", sub]

-- | The groups: the small ones always (temp root); the scale ones with --dir.
offlockGroups :: Off -> FilePath -> Maybe FilePath -> IO ()
offlockGroups o root mdir = do
  offO2 o root "NEW-oldAtime" SweepF22 True
  offO2 o root "NEW-freshAtime" SweepF22 False
  offO6 o root "NEW" SweepF22
  offO7a o root "NEW" SweepF22
  offO7b o root
  forM_ mdir $ \d -> do
    offO1 o d "NEW" SweepF22
    offO8 o d
-- ===== [TRIM-OFFLOCK] (end)

-- | [DISKGUARD-UI] TX9 / TX10 heap walk, after lane-HPSCENE's rlv-b2 selftest (RlvB2Selftest.hs thunksIn / rootKind):
-- unevaluated closures reachable from a value WITHOUT forcing anything (constructors walked through their pointer
-- fields, indirections followed, bounded), and the closure kind at the root.
heapOf :: a -> IO (String, Int)
heapOf x0 = do
  k <- root (H.asBox x0) (0 :: Int)
  n <- walk [H.asBox x0] (0 :: Int) 0
  pure (k, n)
  where
    root (H.Box b) d = do
      c <- H.getClosureData b
      case c of
        H.BlackholeClosure{ H.indirectee = i } | d < 16 -> root i (d + 1)
        H.IndClosure{ H.indirectee = i }       | d < 16 -> root i (d + 1)
        H.ConstrClosure{}   -> pure "constr"
        H.SelectorClosure{} -> pure "SELECTOR-THUNK"
        H.ThunkClosure{}    -> pure "THUNK"
        H.APClosure{}       -> pure "AP-THUNK"
        _                   -> pure "other"
    walk [] _ n = pure n
    walk _ seen n | seen > 100000 = pure n
    walk (H.Box b : rest) seen n = do
      c <- H.getClosureData b
      case c of
        H.ThunkClosure{}                       -> walk rest (seen + 1) (n + 1)
        H.APClosure{}                          -> walk rest (seen + 1) (n + 1)
        H.SelectorClosure{}                    -> walk rest (seen + 1) (n + 1)
        H.APStackClosure{}                     -> walk rest (seen + 1) (n + 1)
        H.BlackholeClosure{ H.indirectee = i } -> walk (i : rest) (seen + 1) n
        H.IndClosure{ H.indirectee = i }       -> walk (i : rest) (seen + 1) n
        H.ConstrClosure{ H.ptrArgs = ps }      -> walk (ps ++ rest) (seen + 1) n
        _                                      -> walk rest (seen + 1) n

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  -- [TRIM-OFFLOCK] lane-HPFEED: no args = as before + the small groups; --dir DIR = + the scale groups (DIR absent or
  -- empty; never the temp dir: 3.5 GB).
  args <- getArgs
  mdir <- case args of
    []                 -> pure Nothing
    ["--dir", d]       -> do
      ex <- doesDirectoryExist d
      fs <- if ex then listDirectory d else pure []
      unless (null fs) $ putStrLn ("usage: --dir " ++ d ++ " is not empty") >> exitWith (ExitFailure 3)
      pure (Just (d, ex))
    _ -> putStrLn "usage: disk-cap-trim-selftest [--dir DIR (absent or empty: the 3.5 GB scale cases)]"
           >> exitWith (ExitFailure 3)
  tmp <- getTemporaryDirectory
  let root = tmp </> "opengirl_diskcap_trim_selftest"
  failed <- newIORef (0 :: Int)
  ranR   <- newIORef (0 :: Int)                                -- [TRIM-OFFLOCK] checks run (the PASS line's count)
  voidsR <- newIORef ([] :: [String])                          -- [TRIM-OFFLOCK]
  deadR  <- newIORef (0 :: Int)                                -- [TRIM-OFFLOCK]
  let check name ok detail = do
        modifyIORef' ranR (+ 1)
        putStrLn $ (if ok then "PASS " else "FAIL ") ++ name ++ "  " ++ detail
        hFlush stdout
        unless ok $ modifyIORef' failed (+ 1)
      off = Off check
                (\v -> putStrLn ("VOID " ++ v) >> hFlush stdout >> modifyIORef' voidsR (v :))
                (\f -> putStrLn ("FAIL " ++ f) >> hFlush stdout >> modifyIORef' failed (+ 1))
                deadR

  -- Precondition: the volume really stores the access times we set (else the test is VOID).
  ps0 <- mkTree (root </> "pre")
  a0  <- getAccessTime (head ps0)
  a1  <- getAccessTime (last ps0)
  let preOk = a0 > lagTime && a1 > a0
  check "PRE access times settable + ordered" preOk (show a0 ++ " < " ++ show a1)

  -- A NEG: the old single sweep on a lagging index stops short.
  psA <- mkTree (root </> "a")
  (totA, leftA, delA) <- evictDownForTest 1 lowMark [ (p, (fileSz, lagTime)) | p <- psA ]
  aliveA <- length . filter id <$> survivors psA
  check "A NEG 1 sweep, lagging index stops short"
        (totA > lowMark && delA == 0 && aliveA == nFiles && leftA == nFiles)
        ("bytes=" ++ show totA ++ " low=" ++ show lowMark ++ " deleted=" ++ show delA
          ++ " onDisk=" ++ show aliveA)

  -- B FIX: the shipped bound reaches the low mark.
  when (evictMaxPasses < 2) $ check "B shipped sweep bound >= 2" False (show evictMaxPasses)
  psB <- mkTree (root </> "b")
  (totB, leftB, delB) <- evictDownForTest evictMaxPasses lowMark [ (p, (fileSz, lagTime)) | p <- psB ]
  svB <- survivors psB
  let aliveB = length (filter id svB)
  check "B FIX shipped bound, lagging index reaches low"
        (totB <= lowMark && delB == 20 && leftB == 20 && aliveB == 20)
        ("bytes=" ++ show totB ++ " low=" ++ show lowMark ++ " deleted=" ++ show delB
          ++ " onDisk=" ++ show aliveB ++ " sweeps<=" ++ show evictMaxPasses)

  -- C ORDER: the 20 oldest by REAL access time went, the 20 newest stayed.
  let wantB = replicate 20 False ++ replicate 20 True
  check "C ORDER oldest-by-real-access deleted, newest kept" (svB == wantB)
        ("survivor pattern oldest->newest = " ++ map (\b -> if b then 'K' else 'x') svB)

  -- D CTRL: an accurate index needs one sweep only.
  psD <- mkTree (root </> "d")
  entsD <- forM psD $ \p -> do t <- getAccessTime p; pure (p, (fileSz, t))
  (totD, _, delD) <- evictDownForTest 1 lowMark entsD
  svD <- survivors psD
  check "D CTRL accurate index, 1 sweep reaches low"
        (totD <= lowMark && delD == 20 && svD == wantB)
        ("bytes=" ++ show totD ++ " deleted=" ++ show delD)

  -- E CTRL: nothing to do at the low mark.
  psE <- mkTree (root </> "e")
  (totE, _, delE) <- evictDownForTest evictMaxPasses (fromIntegral nFiles * fileSz)
                       [ (p, (fileSz, lagTime)) | p <- psE ]
  aliveE <- length . filter id <$> survivors psE
  check "E CTRL at the low mark deletes nothing"
        (delE == 0 && aliveE == nFiles && totE == fromIntegral nFiles * fileSz)
        ("deleted=" ++ show delE ++ " onDisk=" ++ show aliveE)

  -- -------------------------------------------------------------------------------------------------------
  -- [P2] FREE-DISK GUARD ARMS (2026-11-19). The real guard ('newDiskCapStateForTest') over a FAKE volume of
  -- 100000 bytes: free = volume - "other programs" - the bytes really in the arm's directory, so every file the
  -- guard deletes frees fake disk exactly as a real delete would. Reserve R = 20000, slack 1000: the guard aims
  -- for free > 21000. The test state's timed read is always due, so every call reads the fake volume.
  let vol    = 100000 :: Int64
      resR   = 20000 :: Int64
      slackS = 1000 :: Int64
      bigCap = 1000000 :: Int64            -- the fixed cap never binds in F..I
  other <- newIORef (0 :: Int64)
  let reader dir _ = do
        o <- readIORef other
        u <- dirBytes dir
        pure (Just (max 0 (vol - o - u), vol))
      accurate ps = forM ps $ \p -> do t <- getAccessTime p; pure (p, (fileSz, t))
      freeOf  = maybe (-1) (\(a, _, _, _, _) -> a)
      refOf   = maybe 0 (\(_, _, _, _, k) -> k)

  -- F SQUEEZE: other programs take free space down to 10000 (< R); the guard trims until free is above R again.
  psF <- mkTreeN nFiles (root </> "f")
  writeIORef other 50000                         -- free = 100000 - 50000 - 40000 = 10000
  stF <- newDiskCapStateForTest bigCap resR slackS 1 (reader (root </> "f")) =<< accurate psF
  admF <- cacheWriteAdmitSt stF
  (_, totF, _, evF, _) <- diskCapStatsSt stF
  uF <- dirBytes (root </> "f")
  freeF <- freeOf <$> diskFreeStatsSt stF
  check "F SQUEEZE guard trims until free is back above the reserve"
        (evF > 0 && admF && freeF >= resR && totF == uF)
        ("evicted=" ++ show evF ++ " cacheBytes=" ++ show totF ++ " onDisk=" ++ show uF
          ++ " free=" ++ show freeF ++ " R=" ++ show resR ++ " admit=" ++ show admF)

  -- G FULL: cache + free <= R. Everything is evicted, writes pause and each refusal is counted.
  psG <- mkTreeN 15 (root </> "g")
  writeIORef other (vol - 15 * fileSz)           -- free = 0; cache + free = 15000 <= R
  stG <- newDiskCapStateForTest bigCap resR slackS 1 (reader (root </> "g")) =<< accurate psG
  admG <- cacheWriteAdmitSt stG
  (filesG, totG, _, _, _) <- diskCapStatsSt stG
  aliveG <- length . filter id <$> survivors psG
  refG <- refOf <$> diskFreeStatsSt stG
  check "G FULL cache+free <= R: all evicted, writes paused + counted"
        (not admG && filesG == 0 && totG == 0 && aliveG == 0 && refG >= 1)
        ("admit=" ++ show admG ++ " indexFiles=" ++ show filesG ++ " onDisk=" ++ show aliveG
          ++ " refused=" ++ show refG)
  -- G2: space returns (free = 50000); the admit check's own volume read lifts the pause.
  writeIORef other 50000
  admG2 <- cacheWriteAdmitSt stG
  check "G2 UNPAUSE writes resume when space returns" admG2 ("admit=" ++ show admG2)

  -- H FAILED WRITE: the short file is deleted when it is ours (disk full; a write that failed after our own
  -- create) and KEPT after a failed open (a second viewer may be writing that very file right now).
  psH <- mkTreeN 3 (root </> "h")
  writeIORef other 0
  stH <- newDiskCapStateForTest bigCap resR slackS 1 (reader (root </> "h")) =<< accurate psH
  let ioe ty loc p = toException (mkIOError ty loc Nothing (Just p))
  case psH of
    [h0, h1, h2] -> do
      noteCacheWriteFailedWith (Just stH) h0 (ioe fullErrorType "SafeFile.WriteFile: Win32 error 112" h0)
      noteCacheWriteFailedWith (Just stH) h1 (ioe permissionErrorType "SafeFile.writeStrict: Win32 error 32" h1)
      noteCacheWriteFailedWith (Just stH) h2
        (ioe userErrorType "SafeFile.WriteFile (0 bytes written): Win32 error 29" h2)
    _ -> pure ()
  svH <- survivors psH
  (filesH, _, _, _, _) <- diskCapStatsSt stH
  check "H FAILED WRITE full + after-create deleted, failed open kept"
        (svH == [False, True, False] && filesH == 1)
        ("onDisk(full,open,afterCreate)=" ++ show svH ++ " indexFiles=" ++ show filesH)

  -- I NEG: the guard OFF (reserve 0 = OPENGIRL_CACHE_RESERVE_GB=0) under F's squeeze does nothing.
  psI <- mkTreeN nFiles (root </> "i")
  writeIORef other 50000
  stI <- newDiskCapStateForTest bigCap 0 slackS 1 (reader (root </> "i")) =<< accurate psI
  admI <- cacheWriteAdmitSt stI
  noteCacheWriteSt stI (head psI) fileSz
  (_, _, _, evI, _) <- diskCapStatsSt stI
  aliveI <- length . filter id <$> survivors psI
  mI <- diskFreeStatsSt stI
  check "I NEG guard OFF under the same squeeze does nothing"
        (admI && evI == 0 && aliveI == nFiles && isNothing mI)
        ("admit=" ++ show admI ++ " evicted=" ++ show evI ++ " onDisk=" ++ show aliveI)

  -- J READ FAIL: the volume read fails -> the fixed cap alone, writes admitted (the behaviour before the guard).
  psJ <- mkTreeN 10 (root </> "j")
  let capJ = 9500 :: Int64
      newJ = root </> "j" </> "new.bin"
  stJ <- newDiskCapStateForTest capJ resR slackS 1 (\_ -> pure Nothing) =<< accurate psJ
  admJ <- cacheWriteAdmitSt stJ
  BS.writeFile newJ (BS.replicate (fromIntegral fileSz) 0x42)
  noteCacheWriteSt stJ newJ fileSz
  (_, totJ, _, evJ, _) <- diskCapStatsSt stJ
  mJ <- diskFreeStatsSt stJ
  check "J READ FAIL fixed cap only, writes admitted"
        (admJ && isNothing mJ && evJ > 0 && totJ <= capJ)
        ("admit=" ++ show admJ ++ " evicted=" ++ show evJ ++ " cacheBytes=" ++ show totJ ++ " cap=" ++ show capJ)

  -- K WALK WINDOW (P2 deviation 7): before the index is ready the guard reads the volume alone. Low free (10000,
  -- under R + slack = 21000) = refused, and the render-thread peek says the same; enough free (50000) = admitted
  -- and the peek follows; a failed read = admitted (as J). This process never runs initDiskCap, so the peek is
  -- in the walk window.
  admK1 <- walkWindowAdmitWith (Just resR) slackS (\_ -> pure (Just (10000, vol))) "k"
  pkK1  <- cacheWriteAdmitPeek
  admK2 <- walkWindowAdmitWith (Just resR) slackS (\_ -> pure (Just (50000, vol))) "k"
  pkK2  <- cacheWriteAdmitPeek
  admK3 <- walkWindowAdmitWith (Just resR) slackS (\_ -> pure Nothing) "k"
  check "K WALK WINDOW low free refused, enough free + read fail admitted"
        (not admK1 && not pkK1 && admK2 && pkK2 && admK3)
        ("low=" ++ show admK1 ++ "/peek " ++ show pkK1 ++ " enough=" ++ show admK2 ++ "/peek " ++ show pkK2
          ++ " readFail=" ++ show admK3)

  -- L / L2 / M / M2 [DISKCAP-SCOPE 2026-11-25]. A cache root laid out and written as the viewer does it: the
  -- working directory = the arm's directory, the root spelled "cache" (initDiskCap's argument), the paths
  -- spelled as TextureCache / MeshCache spell them ("cache/textures" </> c </> name). The engine trees get
  -- files with NO note, as the engine writes them. COLD = the walk of the empty root, then the noted writes;
  -- WARM = a fresh walk of the same root. The guard is off (reserve 0): these arms test the index alone.
  let rootL = root </> "l"
  removePathForcibly rootL
  createDirectoryIfMissing True (rootL </> "cache")
  cwd0 <- getCurrentDirectory
  setCurrentDirectory rootL
  let hsFiles  = [ ("cache/textures" </> "a" </> "t1.j2c", 3000), ("cache/textures" </> "b" </> "t2.j2c", 2000)
                 , ("cache/meshes" </> "c" </> "m1.mesh", 1500) ] :: [(FilePath, Int64)]
      engFiles = [ ("cache/textures_bc7" </> "0" </> "e1.bc7", 4000), ("cache/ladders" </> "k1.ldr", 2500)
                 , ("cache/ladders" </> "pending" </> "p1.ast", 500) ] :: [(FilePath, Int64)]
      putFile (p, sz) = do
        createDirectoryIfMissing True (takeDirectory p)
        BS.writeFile p (BS.replicate (fromIntegral sz) 0x42)
  cold0 <- indexWalkWith engineTrees "cache"
  stL <- newDiskCapStateForTest bigCap 0 slackS 1 (\_ -> pure Nothing) cold0
  forM_ hsFiles $ \f@(p, sz) -> putFile f >> noteCacheWriteSt stL p sz
  mapM_ putFile engFiles
  (filesCold, totCold, _, _, _) <- diskCapStatsSt stL
  forM_ hsFiles $ \(p, _) -> setAccessTime p lagTime     -- old times, so M's hit has room to move
  warm <- indexWalkWith engineTrees "cache"
  stW <- newDiskCapStateForTest bigCap 0 slackS 1 (\_ -> pure Nothing) warm
  (filesWarm, totWarm, _, _, _) <- diskCapStatsSt stW
  check "L COLD = WARM the same Haskell total, engine trees not indexed"
        (null cold0 && filesCold == 3 && totCold == 6500 && filesWarm == filesCold && totWarm == totCold)
        ("cold files/bytes=" ++ show filesCold ++ "/" ++ show totCold
          ++ " warm=" ++ show filesWarm ++ "/" ++ show totWarm ++ " excluded=" ++ show engineTrees)
  legacy <- indexWalkWith [] "cache"
  let totLegacy = sum (map (fst . snd) legacy)
  check "L2 NEG the walk with nothing excluded counts the engine trees"
        (length legacy == 6 && totLegacy == totWarm + 7000)
        ("files=" ++ show (length legacy) ++ " bytes=" ++ show totLegacy)
  let (pT1, _) = head hsFiles
  eBefore <- entryForTest stW pT1
  noteCacheHitSt stW pT1
  eAfter <- entryForTest stW pT1
  (filesHit, totHit, _, _, _) <- diskCapStatsSt stW
  let hitOk = case (eBefore, eAfter) of
        (Just (s0, t0), Just (s1, t1)) -> s0 == 3000 && s1 == 3000 && t1 > t0
        _                              -> False
  check "M WARM HIT in the writers' spelling refreshes the walked entry"
        (hitOk && filesHit == filesWarm && totHit == totWarm)
        ("before=" ++ show eBefore ++ " after=" ++ show eAfter)
  BS.writeFile pT1 (BS.replicate 3500 0x42)
  noteCacheWriteSt stW pT1 3500
  (filesRw, totRw, _, _, _) <- diskCapStatsSt stW
  check "M2 WARM REWRITE of a walked file moves the total by the delta only"
        (filesRw == filesWarm && totRw == totWarm + 500)
        ("files=" ++ show filesRw ++ " total=" ++ show totRw ++ " warm=" ++ show totWarm)
  setCurrentDirectory cwd0

  -- N FAILED DELETE [DISKCAP-SCOPE]: an indexed file that is already gone (SF.remove throws on a missing file;
  -- a second viewer can delete it) sorts oldest and its delete fails. Its bytes must leave the total with the
  -- entry, so the sweep stops at the low mark with the index total = the bytes on disk. (The branch before
  -- kept them: these numbers would read total 5000 with 4000 on disk and 4 files left.)
  psN <- mkTreeN 10 (root </> "n")
  entsN <- accurate psN
  let goneN = root </> "n" </> "gone.bin"
  (totN, leftN, delN) <- evictDownForTest 1 5000 ((goneN, (fileSz, lagTime)) : entsN)
  uN <- dirBytes (root </> "n")
  aliveN <- length . filter id <$> survivors psN
  check "N FAILED DELETE an already-gone file's bytes leave the total"
        (totN == 5000 && totN == uN && leftN == aliveN && leftN == 5 && delN == 5)
        ("total=" ++ show totN ++ " onDisk=" ++ show uN ++ " indexFiles=" ++ show leftN
          ++ " filesOnDisk=" ++ show aliveN ++ " deleted=" ++ show delN)

  -- ===== [F22] lane-HPFEED 2026-11-29 (begin). A texture's ".partial" marker is never deleted while its j2c is on
  -- disk (deleting it alone turns the j2c prefix into what reads as a complete asset). Real files: 1000-B j2c and
  -- 0-B markers, as the real ones. The index holds the REAL access times, markers OLDEST (as the startup walk leaves
  -- them). t00..t05 = j2c + marker; u00..u04 = j2c alone; o00 = an orphan marker (no j2c); w00 = a j2c on disk that
  -- is NOT indexed (written in the walk window) + its indexed marker. t05's marker is newer than its j2c, so the sweep
  -- meets its stale list entry after deleting it with the j2c. Low = 5000 of 11 x 1000 indexed bytes.
  let base22 = UTCTime (fromGregorian 2026 6 1) 0
      files22 :: [(String, Int, Int)]   -- (name, bytes, minute after base22 = its real and indexed access time)
      files22 = [ ("o00.j2c.partial", 0, 0) ]
             ++ [ ("t0" ++ show i ++ ".j2c.partial", 0, 1 + i) | i <- [0 .. 4] ]
             ++ [ ("w00.j2c.partial", 0, 6), ("w00.j2c", 1000, 7), ("t05.j2c", 1000, 10), ("t05.j2c.partial", 0, 11) ]
             ++ zip3 [ "t00.j2c", "u00.j2c", "t01.j2c", "u01.j2c", "t02.j2c"
                     , "u02.j2c", "t03.j2c", "u03.j2c", "t04.j2c", "u04.j2c" ] (repeat 1000) [12 ..]
      mkF22 dir = do
        removePathForcibly dir
        createDirectoryIfMissing True dir
        forM_ files22 $ \(nm, b, mi) -> do
          BS.writeFile (dir </> nm) (BS.replicate b 0x42)
          setAccessTime (dir </> nm) (addUTCTime (fromIntegral (mi * 60)) base22)
        forM [ (nm, b) | (nm, b, _) <- files22, nm /= "w00.j2c" ] $ \(nm, b) -> do
          t <- getAccessTime (dir </> nm)
          pure (dir </> nm, (fromIntegral b, t))
      isMarker22 nm = ".j2c.partial" `isSuffixOf` nm
      -- The property, read from the DISK: markers that existed before the trim whose j2c is still on disk and
      -- which are gone now (a surviving marked j2c lost its marker = a marker deleted while its j2c was on disk).
      violations22 dir = fmap (length . filter id) $
        forM [ nm | (nm, _, _) <- files22, isMarker22 nm ] $ \mk -> do
          jOn <- doesFileExist (dir </> take (length mk - length ".partial") mk)
          mOn <- doesFileExist (dir </> mk)
          pure (jOn && not mOn)
      onDisk22 dir = fmap (map fst . filter snd) $
        forM [ nm | (nm, _, _) <- files22 ] $ \nm -> (\e -> (nm, e)) <$> doesFileExist (dir </> nm)
      want22 = [ "o00.j2c.partial", "t03.j2c.partial", "t04.j2c.partial", "w00.j2c.partial", "w00.j2c"
               , "u02.j2c", "t03.j2c", "u03.j2c", "t04.j2c", "u04.j2c" ]   -- in files22 order

  -- P FIX: the shipped sweep keeps every marker whose j2c is on disk, and deletes the others' markers WITH the j2c.
  entsP <- mkF22 (root </> "p")
  (keysP, delP, failP) <- evictDownRuleForTest SweepF22 5000 entsP
  vP <- violations22 (root </> "p")
  sP <- onDisk22 (root </> "p")
  uP <- dirBytes (root </> "p")
  check "P1 F22 FIX no marker deleted while its j2c is on disk" (vP == 0)
        ("violations=" ++ show vP ++ " onDisk=" ++ show sP)
  -- deleted = 6 j2c (t05 t00 u00 t01 u01 t02) + the 4 markers of the deleted t's = 10 (o00's orphan marker is KEPT:
  -- a marker is never a victim by itself, paper 22.18); t05's stale marker entry is skipped (failedDeletes 0);
  -- index left = the 10 survivors minus the unindexed w00.j2c = 9.
  -- [P2 BAR] lane-HPFEED 2026-11-29 (paper 22.33): "5000 B left" is the INDEX total (11 indexed j2c - 6 deleted). The disk holds
  -- 1000 B more: w00.j2c is on disk but never indexed (the walk window), and want22 holds 6 j2c of 1000 B. The bar before read
  -- the disk as 5000, which no outcome can meet (it failed with these numbers on both pins, 17:21).
  let ixP = sum [ sz | (k, (sz, _)) <- entsP, k `elem` keysP ] :: Int64
  check "P2 F22 FIX exact: survivors, deleted 10, failedDeletes 0, index 5000 B + unindexed w00 1000 B = 6000 B on disk"
        (sP == want22 && delP == 10 && failP == 0 && ixP == 5000 && uP == 6000 && length keysP == 9
          && not (any (\k -> takeDirectory k /= root </> "p") keysP))
        ("onDisk=" ++ show sP ++ " deleted=" ++ show delP ++ " failedDeletes=" ++ show failP ++ " indexBytes=" ++ show ixP
          ++ " bytesOnDisk=" ++ show uP ++ " indexKeys=" ++ show (length keysP))
  -- P3 (paper 22.18): o00 = an INDEXED orphan marker with the OLDEST atime (the first victim in the list) = KEPT, on disk
  -- and still in the index.
  oP <- doesFileExist (root </> "p" </> "o00.j2c.partial")
  check "P3 F22 FIX an indexed orphan marker with the oldest atime is KEPT"
        (oP && (root </> "p" </> "o00.j2c.partial") `elem` keysP)
        ("onDisk=" ++ show oP ++ " inIndex=" ++ show ((root </> "p" </> "o00.j2c.partial") `elem` keysP))

  -- PN NEG: the go before F22 (SweepPreF22), same tree: it deletes the oldest victims, the markers, ALONE.
  -- t03 / t04 / w00 keep their j2c and lose their markers = 3 violations.
  entsPN <- mkF22 (root </> "pn")
  (_, delPN, _) <- evictDownRuleForTest SweepPreF22 5000 entsPN
  vPN <- violations22 (root </> "pn")
  check "PN F22 NEG the pre-F22 go deletes markers of j2c on disk" (vPN == 3)
        ("violations=" ++ show vPN ++ " (want 3) deleted=" ++ show delPN)
  -- PN3 NEG (P3's): the same pre-F22 run deletes o00's old orphan marker (it is the first victim and its atime has not moved).
  oPN <- doesFileExist (root </> "pn" </> "o00.j2c.partial")
  check "PN3 F22 NEG the pre-F22 go deletes the old orphan marker" (not oPN) ("onDisk=" ++ show oPN ++ " (want False)")

  -- R (Envy READ of 9a3b971cf, paper 22.16): TEX-WB writes a uuid's NEW marker FIRST, while its OLD cold j2c is still
  -- at the path. That marker is NOT indexed (only the walk indexes markers) and is newer than the j2c. The trim
  -- deletes the old j2c and must leave the new marker. x00 = that pair; y00 = a newer indexed j2c. Low = 1000 of 2000.
  let filesR :: [(String, Int, Int, Bool)]   -- (name, bytes, minute after base22, indexed)
      filesR = [ ("x00.j2c", 1000, 0, True), ("x00.j2c.partial", 0, 5, False), ("y00.j2c", 1000, 10, True) ]
      mkR dir = do
        removePathForcibly dir
        createDirectoryIfMissing True dir
        forM_ filesR $ \(nm, b, mi, _) -> do
          BS.writeFile (dir </> nm) (BS.replicate b 0x42)
          setAccessTime (dir </> nm) (addUTCTime (fromIntegral (mi * 60)) base22)
        forM [ (nm, b) | (nm, b, _, True) <- filesR ] $ \(nm, b) -> do
          t <- getAccessTime (dir </> nm)
          pure (dir </> nm, (fromIntegral b, t))
      onDiskR dir = fmap (map fst . filter snd) $
        forM [ nm | (nm, _, _, _) <- filesR ] $ \nm -> (\e -> (nm, e)) <$> doesFileExist (dir </> nm)
  entsR <- mkR (root </> "r")
  (keysR, delR, failR) <- evictDownRuleForTest SweepF22 1000 entsR
  sR <- onDiskR (root </> "r")
  check "R1 F22 FIX an unindexed marker newer than the deleted j2c is KEPT"
        (sR == ["x00.j2c.partial", "y00.j2c"] && delR == 1 && failR == 0 && keysR == [root </> "r" </> "y00.j2c"])
        ("onDisk=" ++ show sR ++ " deleted=" ++ show delR ++ " failedDeletes=" ++ show failR
          ++ " indexKeys=" ++ show (length keysR))
  -- RN NEG: 9a3b971cf's by-path marker delete (SweepF22ByPath), same tree: it deletes the new marker with the old j2c.
  entsRN <- mkR (root </> "rn")
  (_, delRN, _) <- evictDownRuleForTest SweepF22ByPath 1000 entsRN
  sRN <- onDiskR (root </> "rn")
  check "RN F22 NEG the by-path marker delete removes the unindexed new marker"
        (sRN == ["y00.j2c"]) ("onDisk=" ++ show sRN ++ " (want [y00.j2c]) deleted=" ++ show delRN)
  -- ===== [F22] (end)

  -- ===== [F7a] lane-HPFEED 2026-11-29 (begin). The trim's re-check reads the access time with SF.getAccessTime (ONE
  -- safe GetFileAttributesExW) instead of directory's unsafe CreateFileW. Arms A-C above read that re-check, so they
  -- are its regression oracle too. Q EQ: exactly directory's value over 40 files with distinct sub-second times.
  -- Q2 NEG: the same comparison against directory's value + 1 s sees all 40 unequal. Q3: a missing file = Nothing
  -- (tryAccessTime -> epochish, as the old throw did). Q4: the opt-out (Old) = directory's value. A blocking NEG
  -- (the call held by a stuck volume) is not built: there is no cheap way to make CreateFileW block on a build box.
  psQ <- mkTreeN 40 (root </> "q")
  forM_ (zip [0 :: Int ..] psQ) $ \(i, p) ->
    setAccessTime p (addUTCTime (fromIntegral i * 60 + 0.1234567) base22)
  dQ <- mapM getAccessTime psQ
  sQ <- mapM (SF.getAccessTimeM SF.New) psQ
  oQ <- mapM (SF.getAccessTimeM SF.Old) psQ
  let countQ f = length (filter id (zipWith f sQ dQ))
      eqQ   = countQ (\s d -> s == Just d)
      neqQ  = countQ (\s d -> s /= Just (addUTCTime 1 d))
      subQ  = head dQ == addUTCTime 0.1234567 base22          -- the volume kept the sub-second part
      incQ  = and (zipWith (<) dQ (tail dQ))                  -- 40 distinct values
  check "Q F7a EQ SF.getAccessTime (safe) == directory getAccessTime"
        (eqQ == 40 && subQ && incQ)
        ("equal=" ++ show eqQ ++ "/40 subSecondKept=" ++ show subQ ++ " distinct=" ++ show incQ
          ++ " first=" ++ show (head dQ))
  check "Q2 F7a NEG vs directory + 1 s: all unequal" (neqQ == 40) ("unequal=" ++ show neqQ ++ "/40")
  mNew <- SF.getAccessTimeM SF.New (root </> "q" </> "missing.bin")
  mOld <- SF.getAccessTimeM SF.Old (root </> "q" </> "missing.bin")
  check "Q3 F7a MISSING a missing file = Nothing (both modes)" (isNothing mNew && isNothing mOld)
        ("new=" ++ show mNew ++ " old=" ++ show mOld)
  check "Q4 F7a OLD (opt-out) = directory getAccessTime" (map Just dQ == oQ)
        ("equal=" ++ show (length (filter id (zipWith (\o d -> o == Just d) oQ dQ))) ++ "/40")
  -- ===== [F7a] (end)

  -- ===== [RTREAD] lane-HPFEED 2026-11-29 (begin). The perf readout reads the index on hs-render every 60th frame; a trim
  -- holds the index for its whole sweep. The hook holds it 200 ms and puts it back with one more entry, so a FRESH read
  -- after the hold (2 files, 1500 B) differs from the cached one (1 file, 1000 B). Index entries only, no files.
  stS <- newDiskCapStateForTest 100000 0 0 0 (\_ -> pure Nothing) [ (root </> "s" </> "s0.j2c", (1000, base22)) ]
  vS0 <- diskCapStatsPeekSt stS                                   -- unheld: caches (1, 1000)
  heldS <- newEmptyMVar
  doneS <- newEmptyMVar
  _ <- forkIO (holdIndexForTest stS (root </> "s" </> "s1.j2c") 500 heldS 200000 >> putMVar doneS ())
  takeMVar heldS
  tS0 <- getMonotonicTimeNSec
  vS1 <- diskCapStatsPeekSt stS
  tS1 <- getMonotonicTimeNSec
  takeMVar doneS
  let fb (f, b, _, _, _) = (f, b)
      msS = fromIntegral (tS1 - tS0) / 1e6 :: Double
  check "S RTREAD FIX a held index: the peek returns in < 50 ms with the cached value"
        (msS < 50 && fb vS1 == (1, 1000) && fb vS0 == (1, 1000))
        ("ms=" ++ show msS ++ " peek=" ++ show (fb vS1) ++ " before=" ++ show (fb vS0))
  vS2 <- diskCapStatsPeekSt stS
  check "S2 RTREAD an unheld peek returns the fresh value" (fb vS2 == (2, 1500)) ("peek=" ++ show (fb vS2) ++ " (want (2,1500))")
  -- SN NEG: the blocking read ('diskCapStatsSt', what the readout used before) under the same 200 ms hold.
  heldN <- newEmptyMVar
  doneN <- newEmptyMVar
  _ <- forkIO (holdIndexForTest stS (root </> "s" </> "s2.j2c") 500 heldN 200000 >> putMVar doneN ())
  takeMVar heldN
  tN0 <- getMonotonicTimeNSec
  vN1 <- diskCapStatsSt stS
  tN1 <- getMonotonicTimeNSec
  takeMVar doneN
  let msN = fromIntegral (tN1 - tN0) / 1e6 :: Double
  check "SN RTREAD NEG the blocking read waits >= 150 ms behind the hold" (msN >= 150)
        ("ms=" ++ show msN ++ " read=" ++ show (fb vN1))
  -- ===== [RTREAD] (end)

  -- ===== [DISKGUARD-UI] lane-DEVTOOLS 2026-12-04: the words the viewer shows (pure text, no files)
  let g        = 1024 * 1024 * 1024 :: Int64
      aim10    = 10 * g + 64 * 1024 * 1024                    -- the 10 GiB reserve + the 64 MiB write slack
      cap35    = 35 * g
      vP       = DiskGuardView 'D' (g + g `div` 2) aim10 0 cap35 False                        -- PAUSED, 1.5 GB free
      vC       = DiskGuardView 'D' (12 * g + g `div` 2) aim10 (3 * g + 300 * 1024 * 1024) cap35 True  -- clamped
      vN       = DiskGuardView 'D' (400 * g + 300 * 1024 * 1024) aim10 cap35 cap35 True        -- normal
      pausedT  = "Disk almost full: new downloads aren't being cached, so new places will load slower next time. "
                 ++ "Free up 9 GB on D: to resume."
      -- master 47925f517 DiskCacheCap.hs:505-506, the ONE sentence for every case, for vP (showGB 0 / showGB 1.5 GiB)
      masterT  = "Disk nearly full: cache limited to 0.0GB, 1.5GB free on D:"
      pausedOk t = "new downloads aren't being cached" `isInfixOf` t && "Free up 9 GB on D: to resume" `isInfixOf` t
                   && not ("limited to" `isInfixOf` t)
      nP       = diskNoticeText vP
  check "TX1 DISKGUARD-UI PAUSED notice = Envy's words, N rounded up" (nP == Just (NoticePaused, pausedT)) (show nP)
  check "TX2 DISKGUARD-UI NEG master's sentence fails the PAUSED predicate, the new one passes"
        (not (pausedOk masterT) && maybe False (pausedOk . snd) nP) ("master=" ++ show (pausedOk masterT))
  let nC = diskNoticeText vC
  check "TX3 DISKGUARD-UI clamped notice words"
        (nC == Just (NoticeClamped, "Disk nearly full: the cache is limited to 3.3 GB (12.5 GB free on D:)."))
        (show nC)
  let nNone = [diskNoticeText vN, diskNoticeText vC { dgvCap = 0, dgvCapEff = 5 * g }]
  check "TX4 DISKGUARD-UI no notice when saving normally, or under no fixed cap" (all isNothing nNone) (show nNone)
  let ns = map (\f -> diskFreeUpGB vP { dgvFree = f }) [aim10 - 1, aim10 - 2 * g, aim10 - 2 * g - 1, aim10 + 5]
  check "TX5 DISKGUARD-UI GB to free: rounded up, at least 1" (ns == [1, 2, 3, 1]) (show ns)
  let ls  = map diskGuardLine [DGNotRead, DGOff, DGRead vP, DGRead vC, DGRead vN]
      lsW = [ "Cache: free space not checked yet."
            , "Cache: free-space guard off (OPENGIRL_CACHE_RESERVE_GB=0)."
            , "Cache paused: disk almost full, new downloads aren't being cached. Free up 9 GB on D: to resume."
            , "Cache limited to 3.3 GB (12.5 GB free on D:)."
            , "Cache: saving normally (400.3 GB free on D:)." ]
  check "TX6 DISKGUARD-UI Preferences line, all five states" (ls == lsW)
        (show [i | (i, a, b) <- zip3 [0 :: Int ..] ls lsW, a /= b])
  let nQ = diskNoticeText vP { dgvDrive = '?' }
  check "TX7 DISKGUARD-UI no drive letter -> 'the cache drive'"
        (maybe False (("Free up 9 GB on the cache drive to resume." `isInfixOf`) . snd) nQ) (show nQ)
  -- WHEN = master's condition (DiskCacheCap.hs:504 at 47925f517): (capEff < capLimit && cap /= 0) || not admit
  let grid = [ (a, c, e) | a <- [True, False], c <- [0, cap35], e <- [5 * g, cap35] ]
      lim c = if c == 0 then maxBound else c
      bad  = [ x | x@(a, c, e) <- grid
                 , isJust (diskNoticeText (DiskGuardView 'D' g aim10 e c a)) /= ((e < lim c && c /= 0) || not a) ]
  check "TX8 DISKGUARD-UI the notice is raised exactly when master raised it (8-point grid)" (null bad) (show bad)
  -- TX9 HEAP (Envy [227edc] condition): every write to the reading goes through modifyFree; after each kind of write
  -- the STORED value is a constructor with no thunk in it (GHC.Exts.Heap walk, nothing forced). The reading must
  -- really have landed (free = 1 GiB, as the injected volume says), so the check is not vacuous.
  stH <- newDiskCapStateForTest cap35 (10 * g) (64 * 1024 * 1024) (256 * 1024 * 1024) (\_ -> pure (Just (g, 500 * g))) []
  h0 <- freeViewForTest stH >>= heapOf                         -- as mkState stored it
  _  <- cacheWriteAdmitSt stH                                  -- claimRecheck (due) + refreshFree -> installReading
  h1 <- freeViewForTest stH >>= heapOf
  stHf <- newDiskCapStateForTest cap35 (10 * g) (64 * 1024 * 1024) (256 * 1024 * 1024) (\_ -> pure Nothing) []
  _  <- cacheWriteAdmitSt stHf                                 -- claimRecheck + refreshFree's FAILED-read branch
  h2 <- freeViewForTest stHf >>= heapOf
  frH <- diskFreeStatsSt stH
  let hs = [h0, h1, h2]
      landed = fmap (\(f, _, _, a, _) -> (f, a)) frH == Just (g, False)
  check "TX9 DISKGUARD-UI HEAP the stored reading is a constructor with 0 thunks after each kind of write"
        (all (== ("constr", 0)) hs && landed) (show hs ++ " reading=" ++ show frH)
  -- TX10 HEAP NEG: the same record published the old way, atomicModifyIORef', leaves a selector thunk at the root.
  fvH    <- freeViewForTest stH
  negRef <- newIORef fvH
  atomicModifyIORef' negRef (\fv -> (fv, ()))
  hN <- readIORef negRef >>= heapOf
  check "TX10 DISKGUARD-UI HEAP NEG atomicModifyIORef' (the old publish) leaves a selector thunk at the root"
        (fst hN == "SELECTOR-THUNK" && snd hN >= 1) (show hN)
  -- TX11 the notice latch (Envy [227edc]): paused always once, even after clamped; clamped only first; at most two.
  let runL ks = snd (foldl (\(s, acc) k -> let (sh, s') = noticeLatch s k in (s', acc ++ [sh])) ((False, False), []) ks)
      seqs = [ ([NoticeClamped, NoticePaused], [True, True])
             , ([NoticePaused, NoticeClamped], [True, False])
             , ([NoticeClamped, NoticeClamped, NoticePaused, NoticePaused, NoticeClamped], [True, False, True, False, False])
             , ([NoticePaused, NoticePaused], [True, False]) ]
      badL = [ (ks, got) | (ks, wantL) <- seqs, let got = runL ks, got /= wantL ]
  check "TX11 DISKGUARD-UI notices: paused always once (even after clamped), clamped only first, max 2"
        (null badL) (show badL)
  -- ===== [DISKGUARD-UI] (end)

  offlockGroups off root (fmap fst mdir)                       -- [TRIM-OFFLOCK] lane-HPFEED

  -- ===== [DISKGUARD-UI r3] TX12 (Envy [ff782e] READ 2026-12-04): hs-render's readout, diskFreeStats (PerfTrace, every
  -- 60th frame), never waits on dcsFree. A thread holds dcsFree (takeMVar, as a writer preempted inside modifyFree);
  -- the readout must return in < 10 ms with the LAST reading (TX9's state: free 1 GiB, admit False), so a busy read
  -- cannot flip the print key. TX12N NEG: the blocking read (diskFreeStatsSt = readFree, what diskFreeStats called at
  -- d825ece5e) times out behind the same hold. After the TRIM-OFFLOCK groups: installCapForTest sets the process's
  -- capRef, and nothing after this point reads it.
  installCapForTest stH
  v12a   <- diskFreeStats                                      -- unheld: the peek caches the reading
  held12 <- newEmptyMVar
  rel12  <- newEmptyMVar
  done12 <- newEmptyMVar
  _ <- forkIO (holdFreeForTest stH held12 rel12 >> putMVar done12 ())
  takeMVar held12
  t12a <- getMonotonicTimeNSec
  r12  <- timeout 10000 diskFreeStats
  t12b <- getMonotonicTimeNSec
  rN12 <- timeout 10000 (diskFreeStatsSt stH)
  putMVar rel12 ()
  takeMVar done12
  v12c <- diskFreeStats                                        -- released: a fresh read again
  let ms12  = fromIntegral (t12b - t12a) / 1e6 :: Double
      key12 = fmap (\(f, _, _, a, _) -> (f, a))
  check "TX12 DISKGUARD-UI r3 dcsFree held: hs-render's readout returns in < 10 ms with the last reading (admit kept)"
        (r12 == Just v12a && key12 v12a == Just (g, False) && ms12 < 10 && v12c == v12a)
        ("ms=" ++ show ms12 ++ " busy=" ++ show r12 ++ " before=" ++ show v12a ++ " after=" ++ show v12c)
  check "TX12N DISKGUARD-UI r3 NEG the blocking read (readFree) times out (10 ms) behind the same hold" (isNothing rN12)
        ("read=" ++ show rN12)
  -- ===== [DISKGUARD-UI r3] (end)

  forM_ ["pre", "a", "b", "d", "e", "f", "g", "h", "i", "j", "l", "n", "p", "pn", "r", "rn", "q"] $ \d -> removePathForcibly (root </> d)
  removePathForcibly root
  forM_ mdir $ \(d, existed) -> unless existed $ do            -- [TRIM-OFFLOCK] the --dir we created (empty by now)
    r <- try (removeDirectory d) :: IO (Either SomeException ())
    either (\e -> putStrLn ("NOTE cleanup left " ++ d ++ ": " ++ show e)) pure r
  -- [TRIM-OFFLOCK] verdict precedence (Envy 06:08): VOID (FAIL list beside) before FAIL before PASS. Every check counts
  -- in ranR (the 31 + the precondition = 32 before this card); a short count = a FAIL.
  n  <- readIORef failed
  vs <- readIORef voidsR
  nr <- readIORef ranR
  let nOff  = if isJust mdir then 15 else 11 :: Int
      nText = 13 :: Int                                        -- [DISKGUARD-UI] TX1-TX11 + r3 TX12, TX12N
      want  = 32 + nOff + nText
      scale = maybe "SCALE NOT RUN (no --dir): O1 / O3 / O8 skipped" (\(d, _) -> "scale --dir " ++ d) mdir
  if not (null vs)
    then putStrLn ("DISKCAP-TRIM-SELFTEST VOID " ++ show (reverse vs)
                   ++ (if n > 0 then "  FAIL beside (" ++ show n ++ " failed)" else "")) >> exitWith (ExitFailure 2)
    else if n == 0 && nr == want
      then putStrLn ("DISKCAP-TRIM-SELFTEST PASS (31 checks + precondition + " ++ show nOff ++ " TRIM-OFFLOCK checks + "
                     ++ show nText ++ " DISKGUARD-UI text checks; "
                     ++ scale ++ ")") >> exitSuccess
      else putStrLn ("DISKCAP-TRIM-SELFTEST FAIL (" ++ show n ++ " failed"
                     ++ (if nr /= want then "; checks run " ++ show nr ++ " /= " ++ show want else "") ++ ")") >> exitFailure
