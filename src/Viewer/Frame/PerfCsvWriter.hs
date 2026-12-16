{-# LANGUAGE BangPatterns #-}
-- | Viewer.Frame.PerfCsvWriter -- [PERFCSV-OFFTHREAD] (lane-HP 2026-11-05, FRZ package item A; Envy [e2f140] ruling).
--
-- The per-frame perf CSV ('Viewer.Frame.PerfTrace', @OPENGIRL_PERF_LOG=1@) used to be written on hs-render through a
-- GHC Handle: every 8192-byte buffer fill was a synchronous NtWriteFile on the frame thread. On BoxName (D: 97.5 % full,
-- WriteLatencyMax 18.7 s) two harness legs froze hs-render for 30-155 s inside that one write (dumps 10112 / 9548,
-- @memory/lanes/lane-HP_PETB_BoxName_HANG_CLASSIFY_2026-11-05.md@). Now hs-render only BUILDS the text and enqueues it;
-- ONE writer thread owns the Handle and every syscall on it (open, write, flush, stat, close).
--
-- == PIN class: the writer is FREE (POD data)
--
-- Everything the writer receives is fully evaluated by the SENDER, on hs-render: a row or a text block is a lazy
-- 'TL.Text' of small strict chunks, deep-forced ('rnf') by 'rowFinish' / 'textLines' before the enqueue; the path is
-- deep-forced in 'csvOpen'; every other field is a strict Int or a nullary constructor, and 'send' forces each command
-- to WHNF (strict fields) before it enters the queue. The writer therefore never forces a thunk hs-render can also
-- reach (the two-forcer hazard), and claims no sole-forcer domain. The only state it shares back is 'tsReset', which
-- it writes with nullary constructors only.
--
-- == Memory: unpinned, small objects (Envy [e2f140] READ change)
--
-- The heap-creep line (megablock fragmentation) is measured with PERF_LOG legs, so the harness's own allocation must
-- stay like the old path's: small ordinary heap objects, no pinned or large-object churn. A strict ByteString row
-- (~3-4 KB, pinned, over GHC's ~3.2 KB LARGE_OBJECT_THRESHOLD) and a strict 3 KB Text (an unpinned array that size
-- is still a large object) both fail that. So a row is cut into 'chunkChars'-char strict Text chunks: each chunk's
-- array stays far below the threshold even at 4 UTF-8 bytes per char and through 'T.pack''s growth.
--
-- == Order, bound, flush, faults
--
-- * ORDER: open / text / row / heartbeat / cycle-close / shutdown travel in ONE FIFO, so the file sees them in exactly
--   the order hs-render issued them.
-- * BOUND: ROWS are droppable. At most 'rowCapChars' row chars wait in the queue (ASCII rows: chars = bytes); a row
--   that does not fit is DROPPED and COUNTED (LOGQ semantics: the drops are printed on every @[TRACE-HB]@ line and at
--   every close). Control commands (open, header / @[PROV]@ / GC-summary text, heartbeat, close, shutdown) are never
--   dropped: a few per 600 frames.
-- * BYTES ON DISK: unchanged. The writer's Handle is the same text-mode 'openFile' Handle as before (locale encoding,
--   native newline = CRLF on Windows); rows carry @\\n@ exactly as @hPutStrLn@ wrote them.
-- * FLUSH: every 'flushEveryRows' written rows (what a taskkill could lose before), at every 9000-frame cycle close,
--   at every heartbeat, and at shutdown ('csvShutdown' waits up to 'shutdownWaitSec' for the drain + close).
-- * FAULTS: an open failure, a write failure or a heartbeat stall closes the writer's Handle and posts a
--   'ResetRequest'; hs-render collects it with 'takeResetRequest' (once per frame, in 'runPerfTraceOpen') and re-opens
--   as the old in-thread code did -- retry the same path (a failed AppendMode cycle reopen) or mint a fresh one --
--   but no sooner than 60 frames later, so a persistent failure prints ~1 line pair per second, not one per frame.
--   Rows that reach the writer while it holds no file, and a row whose own write fails, are counted as @lost=@.
-- * ACCOUNTING (Envy [4780ce] READ of the lhpFRZ1 census): every row hs-render builds is exactly one of written / dropped /
--   lost / still queued, counted in ROWS. The shutdown wait is bounded; if it times out, the still-queued rows are printed
--   as LOST at that moment (the process may exit before the writer drains). If the writer drains later anyway, its close
--   line says LATE and supersedes that count. The close line checks @built = total + drops + lost@ and prints the verdict.
--   (Rows already in the Handle buffer when a write or flush fails stay counted as written: their fate rides on the close.)
--
-- ⚠ Perf legs taken before vs after this change are NOT comparable in frame time OR in the memory columns: the CSV's
-- syscalls and its encoding left the frame thread, and the row's allocation changed shape. Same-build A/B only.
module Viewer.Frame.PerfCsvWriter
  ( TraceSink
  , ResetRequest(..)
  , Prepared
  , csvOpen
  , csvText
  , csvRow
  , csvHeartbeat
  , csvCloseCycle
  , csvShutdown
  , takeResetRequest
  , RowBuf
  , newRowBuf
  , rowPut
  , rowFinish
  , textLines
  ) where

import Control.Concurrent (forkIO, forkOS, rtsSupportsBoundThreads)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM
  ( TQueue, TVar, atomically, newTQueueIO, newTVarIO, readTQueue, readTVar
  , writeTQueue, writeTVar, modifyTVar' )
import Control.DeepSeq (force, rnf)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (when, void)
import Data.IORef
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.IO as TLIO
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (labelThread)
import System.Directory (getFileSize)
import System.IO (Handle, IOMode(..), hClose, hFileSize, hFlush, openFile, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

-- | What hs-render must do at its next 'runPerfTraceOpen'. Written by the writer, taken by hs-render.
data ResetRequest
  = NoReset
  | RetryOpen   -- ^ the AppendMode reopen of THIS run's file failed: drop the handle, retry the same path
  | FreshFile   -- ^ fresh open failed / write failed / stalled: drop the handle AND the path, mint a fresh file
  deriving (Eq, Show)

-- | Fully forced text + its char count. Built on hs-render by 'rowFinish' / 'textLines' only.
data Prepared = Prepared !TL.Text !Int

data Cmd
  = COpen !FilePath !IOMode
  | CText !TL.Text              -- never dropped: header, [PROV] line, GC summary
  | CRow  !TL.Text !Int         -- one CSV row + its char count; droppable under the bound
  | CHeartbeat !Int !Int        -- hs-render's frame number, rows hs-render built this cycle
  | CCloseCycle                 -- the 9000-frame cycle closer: flush + close (the path is kept)
  | CShutdown !(MVar ())        -- drain everything before it, flush, close, signal, exit the loop

-- | The writer's mailbox. One per process, created on hs-render by the first 'csvOpen'.
data TraceSink = TraceSink
  { tsQueue  :: !(TQueue Cmd)
  , tsQChars :: !(TVar Int)              -- row chars in the queue, not yet taken by the writer
  , tsQRows  :: !(TVar Int)              -- rows in the queue, not yet taken by the writer
  , tsBuilt  :: !(TVar Int)              -- rows hs-render handed to 'csvRow' (queued or dropped), cumulative
  , tsDrops  :: !(TVar Int)              -- rows dropped on a full queue, cumulative
  , tsLost   :: !(TVar Int)              -- rows the writer took but could not write (no file / write failed), cumulative
  , tsLate   :: !(TVar Bool)             -- hs-render's shutdown wait timed out before the writer closed
  , tsClosed :: !(TVar Bool)             -- the writer finished its shutdown close
  , tsReset  :: !(IORef ResetRequest)    -- writer -> hs-render
  }

-- | Row chars allowed to wait for the writer: ~5-6k rows at ~3 K chars, i.e. minutes of a stalled disk at 30-60 fps.
rowCapChars :: Int
rowCapChars = 16 * 1024 * 1024

-- | Chars per strict Text chunk: <= 1 KB of UTF-8 even at 4 bytes per char, far below the large-object threshold.
chunkChars :: Int
chunkChars = 256

flushEveryRows :: Int
flushEveryRows = 60

shutdownWaitSec :: Int
shutdownWaitSec = 3

-- | The process's sink. PIN_RENDER: read and written on hs-render only (the writer gets its sink as an argument).
{-# NOINLINE sinkRef #-}
sinkRef :: IORef (Maybe TraceSink)
sinkRef = unsafePerformIO (newIORef Nothing)

getSink :: IO TraceSink
getSink = do
  m <- readIORef sinkRef
  case m of
    Just ts -> pure ts
    Nothing -> do
      q  <- newTQueueIO
      qc <- newTVarIO 0
      qr <- newTVarIO 0
      bu <- newTVarIO 0
      dr <- newTVarIO 0
      lo <- newTVarIO 0
      la <- newTVarIO False
      cl <- newTVarIO False
      rr <- newIORef NoReset
      let !ts = TraceSink q qc qr bu dr lo la cl rr
      writeIORef sinkRef (Just ts)
      let fork = if rtsSupportsBoundThreads then forkOS else forkIO
      tid <- fork (writerLoop ts idleSt)
      labelThread tid "perf-csv-writer"
      pure ts

-- | Enqueue a command, forced to WHNF here (its strict fields with it) so the writer never evaluates sender data.
send :: TraceSink -> Cmd -> IO ()
send ts !c = atomically (writeTQueue (tsQueue ts) c)

-- | Ask the writer to open @path@ (any previous file is closed first). Starts the writer on first use.
csvOpen :: FilePath -> IOMode -> IO TraceSink
csvOpen path mode = do
  ts <- getSink
  p <- evaluate (force path)
  send ts (COpen p mode)
  pure ts

-- | Never-dropped text (from 'textLines').
csvText :: TraceSink -> Prepared -> IO ()
csvText ts (Prepared t _) = send ts (CText t)

-- | One finished row (from 'rowFinish'). Dropped and counted when the queue is over 'rowCapChars'.
csvRow :: TraceSink -> Prepared -> IO ()
csvRow ts (Prepared t n) = do
  let !c = CRow t n
  atomically $ do
    modifyTVar' (tsBuilt ts) (+ 1)
    q <- readTVar (tsQChars ts)
    if q + n > rowCapChars
      then modifyTVar' (tsDrops ts) (+ 1)
      else do
        writeTVar (tsQChars ts) $! q + n
        modifyTVar' (tsQRows ts) (+ 1)
        writeTQueue (tsQueue ts) c

-- | The 600-frame heartbeat: the writer flushes, stats the file and prints @[TRACE-HB]@.
csvHeartbeat :: TraceSink -> Int -> Int -> IO ()
csvHeartbeat ts !frame !rows = send ts (CHeartbeat frame rows)

-- | The 9000-frame cycle close: flush + close; the next 'csvOpen' (AppendMode, same path) continues the file.
csvCloseCycle :: TraceSink -> IO ()
csvCloseCycle ts = send ts CCloseCycle

-- | Exit: drain the queue, flush, close; waits at most 'shutdownWaitSec'. A no-op when no trace was ever opened.
-- On a timeout the rows still queued are printed as LOST now (the process may exit before the writer drains); the
-- writer's own close line, if it still comes, says LATE and supersedes that count. 'tsLate' / 'tsClosed' settle in one
-- STM transaction each side, so exactly one of "timed out" or "closed in time" is ever printed for a shutdown.
csvShutdown :: IO ()
csvShutdown = do
  m <- readIORef sinkRef
  case m of
    Nothing -> pure ()
    Just ts -> do
      writeIORef sinkRef Nothing
      done <- newEmptyMVar
      send ts (CShutdown done)
      r <- timeout (shutdownWaitSec * 1000000) (takeMVar done)
      case r of
        Just () -> pure ()
        Nothing -> do
          late <- atomically $ do
            closed <- readTVar (tsClosed ts)
            if closed then pure Nothing else do
              writeTVar (tsLate ts) True
              qr    <- readTVar (tsQRows ts)
              qc    <- readTVar (tsQChars ts)
              lost  <- readTVar (tsLost ts)
              drops <- readTVar (tsDrops ts)
              built <- readTVar (tsBuilt ts)
              pure (Just (qr, qc, lost, drops, built))
          case late of
            Nothing -> pure ()   -- the writer closed in the same instant: its close line is the record
            Just (qr, qc, lost, drops, built) -> do
              putStrLn $ "[TRACE] shutdown drain TIMED OUT after " ++ show shutdownWaitSec
                ++ " s (disk stalled?): rows still queued=" ++ show qr ++ " (" ++ show qc ++ " chars), LOST if the process"
                ++ " exits before the writer drains: lost=" ++ show (lost + qr)
                ++ " (+ up to 1 in flight + <=" ++ show (flushEveryRows - 1) ++ " unflushed, not counted)"
                ++ " drops=" ++ show drops
                ++ " built=" ++ show built ++ " (a LATE close line, if one follows, supersedes this count)"
              hFlush stdout

-- | hs-render, once per frame: take (and clear) the writer's reset request.
takeResetRequest :: IO ResetRequest
takeResetRequest = do
  m <- readIORef sinkRef
  case m of
    Nothing -> pure NoReset
    Just ts -> do
      r <- readIORef (tsReset ts)
      if r == NoReset
        then pure NoReset
        else atomicModifyIORef' (tsReset ts) (\v -> (NoReset, v))

-- ---------------------------------------------------------------------------
-- Building the text on hs-render
-- ---------------------------------------------------------------------------

-- | Accumulates one CSV row's pieces (newest first). hs-render only; never shared with the writer.
newtype RowBuf = RowBuf (IORef [String])

newRowBuf :: IO RowBuf
newRowBuf = RowBuf <$> newIORef []

-- | Append a row piece (the old @hPutStr th@).
rowPut :: RowBuf -> String -> IO ()
rowPut (RowBuf r) s = modifyIORef' r (s :)

-- | End the row (the old @hPutStrLn th ""@) and fully force it HERE.
rowFinish :: RowBuf -> IO Prepared
rowFinish (RowBuf r) = do
  ps <- readIORef r
  writeIORef r []
  prepare (concat (reverse ("\n" : ps)))

-- | Lines (the old @hPutStrLn h@ per line), fully forced HERE.
textLines :: [String] -> IO Prepared
textLines ls = prepare (concatMap (++ "\n") ls)

-- | Cut into small strict chunks and deep-force every one on the CALLING thread (hs-render).
prepare :: String -> IO Prepared
prepare s = do
  let t = TL.fromChunks (map T.pack (chunksOf chunkChars s))
  evaluate (rnf t)
  let !n = length s
  pure (Prepared t n)

chunksOf :: Int -> String -> [String]
chunksOf _ [] = []
chunksOf k xs = let (a, b) = splitAt k xs in a : chunksOf k b

-- ---------------------------------------------------------------------------
-- The writer thread (FREE)
-- ---------------------------------------------------------------------------

data WSt = WSt
  { wH        :: !(Maybe Handle)
  , wPath     :: !FilePath
  , wPrevSz   :: !Integer     -- on-disk size at the previous heartbeat, -1 before the first
  , wRows     :: !Int         -- rows written to the current file since its open
  , wTotal    :: !Int         -- rows written to every file this run (reconciles with the CSV's row count)
  , wUnflush  :: !Int         -- rows written since the last flush
  , wFailNs   :: !Word64      -- monotonic time of the last printed open failure (rate limit)
  }

idleSt :: WSt
idleSt = WSt Nothing "" (-1) 0 0 0 0

writerLoop :: TraceSink -> WSt -> IO ()
writerLoop ts st = do
  c <- atomically $ do
    c <- readTQueue (tsQueue ts)
    case c of
      CRow _ n -> do
        modifyTVar' (tsQChars ts) (subtract n)
        modifyTVar' (tsQRows ts) (subtract 1)
      _        -> pure ()
    pure c
  r <- try (step ts st c) :: IO (Either SomeException (Maybe WSt))
  case r of
    Right (Just st') -> writerLoop ts st'
    Right Nothing    -> pure ()
    Left e -> do
      say $ "[TRACE] WRITER ERROR (file dropped, a fresh one follows): " ++ show e
      case c of
        CRow _ _ -> atomically (modifyTVar' (tsLost ts) (+ 1))
        _        -> pure ()
      st' <- dropFile ts st FreshFile
      case c of
        CShutdown done -> do
          atomically (writeTVar (tsClosed ts) True)
          putMVar done ()
        _              -> writerLoop ts st'

-- | The counters every summary line carries; @lost@ / @drops@ / @built@ are cumulative for the run.
tally :: TraceSink -> WSt -> IO String
tally ts st = do
  (drops, lost) <- atomically ((,) <$> readTVar (tsDrops ts) <*> readTVar (tsLost ts))
  pure $ " written=" ++ show (wRows st) ++ " total=" ++ show (wTotal st) ++ " drops=" ++ show drops ++ " lost=" ++ show lost

step :: TraceSink -> WSt -> Cmd -> IO (Maybe WSt)
step ts st cmd = case cmd of
  COpen p mode -> do
    st0 <- closeQuiet st
    eh <- try (openFile p mode) :: IO (Either SomeException Handle)
    case eh of
      Right h -> pure (Just st0 { wH = Just h, wPath = p, wPrevSz = -1, wRows = 0, wUnflush = 0 })
      Left err -> do
        -- Loud, NOT fatal: hs-render re-sends the open (after its 60-frame hold). Rate-limited to ~1/s.
        now <- getMonotonicTimeNSec
        st1 <- if now - wFailNs st0 >= 1000000000
                 then do say $ "[TRACE] OPEN FAILED: " ++ p ++ " :: " ++ show err
                         pure st0 { wFailNs = now }
                 else pure st0
        post ts (if mode == AppendMode then RetryOpen else FreshFile)
        pure (Just st1 { wPath = p })
  CText t   -> withFile' t False
  CRow t _  -> withFile' t True
  CHeartbeat frame rows -> case wH st of
    Nothing -> do
      tl <- tally ts st
      say $ "[TRACE-HB] frame=" ++ show frame ++ " rows=" ++ show rows ++ " NO FILE (reopen owed)" ++ tl
      pure (Just st)
    Just h -> do
      -- Two size witnesses, a stall only if BOTH are flat (see the [TRACE-HB] note in PerfTrace).
      eSz <- try (do hFlush h
                     hsz <- hFileSize h
                     dsz <- getFileSize (wPath st)
                     pure (hsz, dsz))
               :: IO (Either SomeException (Integer, Integer))
      tl <- tally ts st
      (qc, qr) <- atomically ((,) <$> readTVar (tsQChars ts) <*> readTVar (tsQRows ts))
      let tail' = tl ++ " qRows=" ++ show qr ++ " qKB=" ++ show (qc `div` 1024)
      case eSz of
        Left err -> do
          say $ "[TRACE-HB] frame=" ++ show frame ++ " rows=" ++ show rows ++ " STAT FAILED " ++ wPath st
            ++ " :: " ++ show err ++ tail'
          pure (Just st { wUnflush = 0 })
        Right (hsz, dsz) -> do
          let sz = max hsz dsz
              stalled = wPrevSz st >= 0 && sz <= wPrevSz st
          say $ "[TRACE-HB] frame=" ++ show frame ++ " rows=" ++ show rows ++ " bytes=" ++ show sz
            ++ " (h=" ++ show hsz ++ " disk=" ++ show dsz ++ ")"
            ++ (if stalled then " *** STALLED — REOPENING ***" else "")
            ++ " " ++ wPath st ++ tail'
          if stalled
            then Just <$> dropFile ts st FreshFile
            else pure (Just st { wPrevSz = sz, wUnflush = 0 })
  CCloseCycle -> case wH st of
    Nothing -> pure (Just st)
    Just h -> do
      hFlush h
      hClose h
      tl <- tally ts st
      say $ "[TRACE] cycle closed: " ++ wPath st ++ tl
      pure (Just st { wH = Nothing })
  CShutdown done -> do
    -- Everything hs-render queued before the shutdown is behind us (FIFO), so qRows is 0 here unless a row raced in.
    st' <- case wH st of
      Nothing -> pure st
      Just h -> do
        hFlush h
        hClose h
        pure st { wH = Nothing }
    (late, built, drops, lost, qr) <- atomically $ do
      writeTVar (tsClosed ts) True
      (,,,,) <$> readTVar (tsLate ts) <*> readTVar (tsBuilt ts) <*> readTVar (tsDrops ts)
             <*> readTVar (tsLost ts) <*> readTVar (tsQRows ts)
    let gap = built - (wTotal st' + drops + lost + qr)
    say $ "[TRACE] closed at shutdown"
      ++ (if late then " (LATE: after the drain timeout; supersedes its lost count)" else "")
      ++ ": " ++ (if null (wPath st') then "(no file)" else wPath st')
      ++ " written=" ++ show (wRows st') ++ " total=" ++ show (wTotal st') ++ " built=" ++ show built
      ++ " drops=" ++ show drops ++ " lost=" ++ show lost ++ " queued=" ++ show qr
      ++ (if gap == 0 then " reconciled=yes" else " reconciled=NO gap=" ++ show gap)
    putMVar done ()
    pure Nothing
  where
    lostRow = atomically (modifyTVar' (tsLost ts) (+ 1))
    withFile' t isRow = case wH st of
      Nothing -> do
        when isRow lostRow
        pure (Just st)
      Just h -> do
        e <- try (TLIO.hPutStr h t) :: IO (Either SomeException ())
        case e of
          Left err -> do
            say $ "[TRACE] WRITE FAILED: " ++ wPath st ++ " :: " ++ show err
            when isRow lostRow
            Just <$> dropFile ts st FreshFile
          Right () ->
            if not isRow then pure (Just st) else do
              let !n = wUnflush st + 1
              if n >= flushEveryRows
                then do
                  ef <- try (hFlush h) :: IO (Either SomeException ())
                  case ef of
                    Left err -> do
                      say $ "[TRACE] WRITE FAILED (flush): " ++ wPath st ++ " :: " ++ show err
                      lostRow
                      Just <$> dropFile ts st FreshFile
                    Right () -> pure (Just st { wRows = wRows st + 1, wTotal = wTotal st + 1, wUnflush = 0 })
                else pure (Just st { wRows = wRows st + 1, wTotal = wTotal st + 1, wUnflush = n })

-- | Close the file (errors ignored), keep the counters, post the reset hs-render must act on.
dropFile :: TraceSink -> WSt -> ResetRequest -> IO WSt
dropFile ts st rq = do
  st' <- closeQuiet st
  post ts rq
  pure st' { wPrevSz = -1 }

closeQuiet :: WSt -> IO WSt
closeQuiet st = case wH st of
  Nothing -> pure st
  Just h -> do
    void (try (hClose h) :: IO (Either SomeException ()))
    pure st { wH = Nothing }

post :: TraceSink -> ResetRequest -> IO ()
post ts rq = when (rq /= NoReset) $ atomicWriteIORef (tsReset ts) rq

say :: String -> IO ()
say s = do
  putStrLn s
  hFlush stdout
