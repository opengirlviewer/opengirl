{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.HudCacheRead -- [HUDCACHE-RD] (lane-HPSCENE 2026-12-13). Moves the HUD cache's disk READS off hs-render.
--
-- Paper: @LocalDir/hpscene_tools/hudini/PIN_DECL_2026-12-13.md@. Envy's READ (ACCEPT, class (b), amendments
-- A1-A3) is @PIN_DECL_2026-12-13.ENVY_READ.md@ beside it. Before this module, "Viewer.HudCache" read its .bin files
-- ('doesFileExist' + 'BS.readFile') and listed its directory ('listDirectory') on hs-render, inside the per-frame
-- tick, so a slow drive held the frame. Its writes and deletes already went through "Viewer.SmallFileWriter".
--
-- == PIN class: PIN_SOLE_FORCER(hudcache-read)   (CLAUDE.md PIN TAXONOMY, rule 2: the written claim)
--
-- DOMAIN: the request cells ('ReadReq', 'ReadTag'), the reply cells ('ReadRes'), the two queues that carry them,
-- and the witness cells ('renderTidRef', 'onRenderRef').
-- SOLE FORCER: the reader thread ('readerLoop'). AT MOST ONE LIVE READER: one process-wide thread, started by the
-- first 'hcrSubmit' (the start is guarded by an MVar; 'installReader' is the selftest seam only).
-- PROOF (POD). No thunk in the domain can be forced by two threads:
--   * 'hcrSubmit' evaluates each request on the SENDER before it enters the queue: every 'ReadTag' field is strict
--     and a plain Int / Word32 / Word64, and the path is deep-forced ('force').
--   * The reader builds each reply and fully evaluates it before it enters the queue: a strict 'BS.ByteString'
--     (WHNF = the whole array), a deep-forced failure text, or a deep-forced [FilePath], inside strict fields.
--   * The reader touches no SceneObject, AttachmentCache or HudCache IORef. Apart from the disk, it reads only the
--     SmallFileWriter's pending map, a TVar (inside 'SFW.swReadBytes' / 'SFW.swListDir'), whose payloads that
--     module's callers already forced (its header: the writer is FREE, POD data). This ruling does not reopen it.
-- Decode ('Viewer.HudCache.getHudCache') and injection stay on hs-render (PIN_RENDER), at drain.
--
-- == PIN_SEQ(hudcache path k): a read must never install a file older than a queued write or delete of k
--
-- ORDER at READ time: 'SFW.swReadBytes' returns a queued save over the disk and reads a queued delete as absent.
-- ORDER at DRAIN time: 'readVerdict' (hs-render). A reply is DROPPED, never installed, when ANY of these hold:
--   * A2, the generation tag: the session, the TP epoch or the self avatar changed since the request;
--   * the requester no longer wants the key: the root left or was re-keyed, or the tombstone / grace wait is gone;
--   * A1, the recheck: the memo got the key meanwhile (a write refreshes the memo when it is queued), or the
--     key's disk-op version moved (every write AND every delete of k bumps it).
-- A dropped reply costs one more read on a later tick, nothing else.
--
-- == The disk calls are SAFE foreign calls (H2, Envy's AMEND on H_PREREG_2026-12-13)
--
-- Off hs-render is not enough on its own: a GC sync waits for every capability, and a thread inside an UNSAFE call
-- keeps its own ("Viewer.SafeFile" header), so an unsafe read held by a slow volume would still stop hs-render at the
-- next GC. So the reader reads with 'SFW.swReadBytesE' = 'Viewer.SafeFile.readStrictE' (safe CreateFileW / ReadFile /
-- CloseHandle, no GHC Handle) and lists with 'SFW.swListDir' = 'Viewer.SafeFile.listDir' (safe FindFirstFileExW /
-- FindNextFileW / FindClose). A held volume during a HUD read now holds only the reader's OS thread
-- (safe-read-selftest G5 measures it). Every OTHER unsafe file call in the process is the unsafe-FFI audit's.
-- The reply says absent vs unreadable; "Viewer.HudCache" prints @[HUDCACHE] read failed@ for an unreadable file at
-- DRAIN, on hs-render. This thread prints nothing.
--
-- == Witness (permanent, default ON; threshold knob, not an on/off gate)
--
-- 'hcrOnRenderCount' counts disk calls that ran on the thread registered as hs-render ('hcrNoteRenderThread'). It
-- must stay 0. "Viewer.HudCache" prints it in every @[HUDCACHE-RD]@ line. @OPENGIRL_HUDCACHE_RD_WARN_MS@ (default
-- 0 = every reply) prints accepted replies only when the read took at least that many ms. Drops always print.
module Viewer.HudCacheRead
  ( ReadTag(..)
  , ReadReq(..)
  , ReadRes(..)
  , ReadNow(..)
  , Verdict(..)
  , readVerdict
  , hcrSubmit
  , hcrTake
  , hcrNewSession
  , hcrNoteRenderThread
  , hcrOnRenderCount
  , hcrWarnMs
    -- * selftest seam
  , Reader
  , newReaderWith
  , installReader
  ) where

import Control.Concurrent (ThreadId, forkIO, forkOS, myThreadId, rtsSupportsBoundThreads)
import Control.Concurrent.MVar (MVar, newMVar, readMVar, modifyMVar)
import Control.Concurrent.STM (TQueue, atomically, newTQueueIO, readTQueue, writeTQueue, flushTQueue)
import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forever, when)
import qualified Data.ByteString as BS
import Data.IORef (IORef, newIORef, readIORef, writeIORef, atomicModifyIORef')
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (labelThread)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)
import qualified Viewer.SafeFile as SF
import qualified Viewer.SmallFileWriter as SFW

-- | The generation tag every read carries (A2), plus the key's disk-op version at request time (A1) and a request
-- number that pairs a reply with its in-flight entry. A list read uses key 0 and version 0.
data ReadTag = ReadTag
  { rtSession :: !Int      -- ^ 'hcrNewSession' of the HudCache that asked (a relog = a new session)
  , rtEpoch   :: !Int      -- ^ TP epoch (bumped at TP-complete)
  , rtAvatar  :: !Word32   -- ^ self avatar LocalID when asked
  , rtKey     :: !Word64   -- ^ content key (the root key)
  , rtKeyVer  :: !Int      -- ^ the key's disk-op version when asked
  , rtSeq     :: !Int      -- ^ request number (per session)
  } deriving (Eq, Show)

-- | A read request: one file, or one directory listing.
data ReadReq
  = ReqFile !ReadTag !FilePath
  | ReqList !ReadTag !FilePath

-- | A reply. The Int is the time the reader spent on it, in ms.
data ReadRes
  = ResFile !ReadTag !(Either SF.ReadFail BS.ByteString) !Int
      -- ^ Left 'SF.ReadAbsent' = absent / a queued delete; Left 'SF.ReadFailed' = there but unreadable
  | ResList !ReadTag ![FilePath] !Int              -- ^ names; [] if the directory is missing

-- | The drain-time view (hs-render) a reply is judged against.
data ReadNow = ReadNow
  { rnSession :: !Int
  , rnEpoch   :: !Int
  , rnAvatar  :: !Word32
  , rnWanted  :: !Bool    -- ^ the requester still wants this key (root still maps to it / wait still open)
  , rnMemoHas :: !Bool    -- ^ the memo holds the key now (a write landed in the memo meanwhile)
  , rnKeyVer  :: !Int     -- ^ the key's disk-op version now
  } deriving (Eq, Show)

data Verdict = Accept | Drop !String
  deriving (Eq, Show)

-- | The PIN_SEQ drain check. Pure; 'Viewer.HudCacheReadProps' checks it against an interleaving model.
readVerdict :: ReadNow -> ReadTag -> Verdict
readVerdict now t
  | rnSession now /= rtSession t = Drop "session"
  | rnEpoch now   /= rtEpoch t   = Drop "epoch"
  | rnAvatar now  /= rtAvatar t  = Drop "avatar"
  | not (rnWanted now)           = Drop "unwanted"
  | rnMemoHas now                = Drop "memo"
  | rnKeyVer now  /= rtKeyVer t  = Drop "keyver"
  | otherwise                    = Accept
{-# INLINE readVerdict #-}

-- ---------------------------------------------------------------------------------------------------------------
-- The reader
-- ---------------------------------------------------------------------------------------------------------------

data Reader = Reader
  { rdReq :: !(TQueue ReadReq)
  , rdRes :: !(TQueue ReadRes)
  }

{-# NOINLINE readerVar #-}
readerVar :: MVar (Maybe Reader)
readerVar = unsafePerformIO (newMVar Nothing)

-- | A reader whose thread calls @hook path@ before each disk call (production: a no-op; the selftest holds it).
newReaderWith :: (FilePath -> IO ()) -> IO Reader
newReaderWith hook = do
  r <- Reader <$> newTQueueIO <*> newTQueueIO
  let fork = if rtsSupportsBoundThreads then forkOS else forkIO
  tid <- fork (readerLoop hook r)
  labelThread tid "hudcache-reader"
  pure r

-- | Make @r@ the process's reader (selftest only; production starts its own on the first request).
installReader :: Reader -> IO ()
installReader r = modifyMVar readerVar (\_ -> pure (Just r, ()))

getReader :: IO Reader
getReader = do
  m <- readMVar readerVar
  case m of
    Just r  -> pure r
    Nothing -> modifyMVar readerVar $ \m' -> case m' of
      Just r  -> pure (m', r)
      Nothing -> do
        r <- newReaderWith (\_ -> pure ())
        putStrLn "[HUDCACHE-RD] reader thread started (HUD cache reads off hs-render)"
        pure (Just r, r)

-- | Queue a read (hs-render). Evaluates the whole request here, on the sender, before it enters the queue.
hcrSubmit :: ReadReq -> IO ()
hcrSubmit req = do
  r <- getReader
  !req' <- case req of
    ReqFile t p -> do { p' <- evaluate (force p); evaluate (ReqFile t p') }
    ReqList t p -> do { p' <- evaluate (force p); evaluate (ReqList t p') }
  atomically (writeTQueue (rdReq r) req')

-- | Every reply waiting (hs-render, never blocks). [] before the first request.
hcrTake :: IO [ReadRes]
hcrTake = do
  m <- readMVar readerVar
  case m of
    Nothing -> pure []
    Just r  -> atomically (flushTQueue (rdRes r))

readerLoop :: (FilePath -> IO ()) -> Reader -> IO ()
readerLoop hook r = forever $ do
  req <- atomically (readTQueue (rdReq r))
  res <- runReq hook req
  atomically (writeTQueue (rdRes r) res)

-- | One request. Never throws: an exception is an unreadable file / an empty listing, so the in-flight entry always
-- clears.
runReq :: (FilePath -> IO ()) -> ReadReq -> IO ReadRes
runReq hook req = do
  t0 <- getMonotonicTimeNSec
  noteIfRender
  case req of
    ReqFile tag path -> do
      e <- try (hook path >> SFW.swReadBytesE path >>= forceRead)
      ms <- msSince t0
      res <- either (\(ex :: SomeException) -> forceRead (Left (SF.ReadFailed (show ex)))) pure e
      evaluate (ResFile tag res ms)
    ReqList tag dir -> do
      e <- try (hook dir >> SFW.swListDir dir >>= evaluate . force)
      ms <- msSince t0
      let names = either (\(_ :: SomeException) -> []) id e
      evaluate (ResList tag names ms)
  where
    msSince start = do
      end <- getMonotonicTimeNSec
      evaluate (fromIntegral ((end - start) `div` 1000000))
    -- the POD proof: the bytes (strict: WHNF = the whole array) or the failure text, fully evaluated HERE
    forceRead r = case r of
      Right bs                 -> evaluate bs >> pure r
      Left (SF.ReadFailed why) -> evaluate (force why) >> pure r
      Left SF.ReadAbsent       -> pure r

-- ---------------------------------------------------------------------------------------------------------------
-- Sessions and the witness
-- ---------------------------------------------------------------------------------------------------------------

{-# NOINLINE sessionRef #-}
sessionRef :: IORef Int
sessionRef = unsafePerformIO (newIORef 0)

-- | A fresh session number (one per HudCache).
hcrNewSession :: IO Int
hcrNewSession = atomicModifyIORef' sessionRef (\n -> (n + 1, n + 1))

{-# NOINLINE renderTidRef #-}
renderTidRef :: IORef (Maybe ThreadId)
renderTidRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE onRenderRef #-}
onRenderRef :: IORef Int
onRenderRef = unsafePerformIO (newIORef 0)

-- | Register the calling thread as hs-render (the first call wins; a cheap read after that).
hcrNoteRenderThread :: IO ()
hcrNoteRenderThread = do
  m <- readIORef renderTidRef
  case m of
    Just _  -> pure ()
    Nothing -> do
      !tid <- myThreadId
      writeIORef renderTidRef $! Just tid

noteIfRender :: IO ()
noteIfRender = do
  tid <- myThreadId
  m <- readIORef renderTidRef
  when (m == Just tid) $ atomicModifyIORef' onRenderRef (\n -> (n + 1, ()))

-- | HUD cache disk calls that ran on hs-render. Must stay 0.
hcrOnRenderCount :: IO Int
hcrOnRenderCount = readIORef onRenderRef

-- | @OPENGIRL_HUDCACHE_RD_WARN_MS@: print an accepted reply only when its read took at least this long (default 0).
{-# NOINLINE hcrWarnMs #-}
hcrWarnMs :: Int
hcrWarnMs = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_HUDCACHE_RD_WARN_MS"
  pure (maybe 0 (max 0) (v >>= readMaybe))
