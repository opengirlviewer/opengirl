{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.SmallFileWriter -- [SMALLFILE-WRITER] (lane-HP 2026-11-05, FRZ package item C + the UDP chat/IM fix;
-- design page @memory/lanes/lane-HP_SMALLFILE_WRITER_DESIGN_2026-11-05.md@, Envy [4780ce] READ OK + rulings).
--
-- Small event-driven file writes (chat / IM log lines, @tp_diag.log@, the HUD cache @.bin@, the user's saved settings)
-- used to run on the CALLING thread. On BoxName (D: 97.5 % full, WriteLatencyMax 18.7 s) one held append froze a thread
-- for ~100 s: on the UDP receive thread (a greeter's chat line, @ucOnChat@ -> 'guiAddChatFrom') that read as 30 s of
-- silence and killed the session (UdpCircuit.hs:549-558/:623); on hs-render (@tpLog@ during logout) it held the exit
-- 15-49 s (census lhpFRZ1, @memory/lanes/lane-HP_FRZ_CENSUS_RESULT_2026-11-05.md@). Now the caller only builds the
-- text and enqueues it; ONE writer thread does every open / write / close / mkdir / delete.
--
-- == PIN class: the writer is FREE (POD data)
--
-- The caller hands over a STRICT Text (WHNF = the whole array) or a lazy ByteString whose every chunk the caller
-- forces, and a path it deep-forces ('force'; a bang on a String only forces its first cons). Every 'Job' field is
-- strict, so the writer never evaluates a thunk the sender can also reach (the two-forcer hazard). It claims no
-- sole-forcer domain and shares nothing back but counters.
--
-- == Order, bound, coalescing
--
-- * ORDER: one FIFO for every path, so each path's jobs run in issue order. One thread on purpose (Envy ruling 2): a
--   held write delays the other paths' writes too (head-of-line), but never a caller.
-- * BOUND: APPENDS are droppable. At most 'capBytes' (8 MB, Envy ruling 3) of append text waits; a line that does not
--   fit is DROPPED and COUNTED (in lines). Whole-file REPLACES and DELETES are never dropped: a newer replace / delete
--   of the same path SUPERSEDES the pending one (the writer skips it, counted @superseded@), so their pending total is
--   bounded by the number of paths, and a slider that saves every frame costs one pending write.
-- * READERS: 'swPending' / 'swPendingIn' show a pending replace / delete, so a reader that reads back a path it just
--   saved sees the new content, not the disk's old one. Commit 2's readers use the helpers built on them:
--   'swReadString' (layout presets, /importprefs + 'loadPreferences', the ui_* loaders incl. PreSession's),
--   'swListDir' (the layout list) and 'swDeleteExisting' (layout delete, ordered behind a pending save).
--   'swReadOwnLines' reads the files with the user's own words (notes, favorites), old code page lines included.
-- * SAVES: 'swSaveLines' turns an old @withFile path WriteMode@ body (one @hPutStrLn h@ per line) into ONE replace;
--   'swAppendBytes' is the binary append (annotation JSONL). 'swReplaceBytesVia' is the crash-safe replace (write a
--   temp file beside it, then rename over it) for a file whose old site did exactly that (the Ellie provider file);
--   'swReadBytes' is its binary read-through (lane-HP 2026-11-06, ALPHA MUST R5).
-- * BYTES ON DISK: unchanged. Text is written exactly as the text-mode Handle the old call sites used wrote it (native
--   newline mode = CRLF on Windows) with the same encoding ('EncUtf8' = the old @withUtf8File@'s UTF-8//ROUNDTRIP;
--   'EncLocale' = the old @appendFile@ / @withFile@ default). Since 2026-11-06 every disk call goes through
--   "Viewer.SafeFile" (safe foreign calls, no GHC Handle: a held volume must not hold a GC sync); safe-file-selftest
--   checks the bytes against the old calls.
-- * FAULTS: every job runs under 'try'. A failure prints one line (at most one per path per second) and is counted
--   @lost@; the old sites swallowed these errors silently.
-- * ANSWERS: 'swSaveLinesTold' is a save that can be asked how it ended ('Saved'), for a caller that tells the user
--   "saved" ([EXPORT-TRUE], 2026-12-21). Every such save gets exactly one answer, also at and after the seal.
--   'swAppendTold' is the append with an answer; 'swDeleteAfter' deletes only if an earlier job's answer was 'SavedOk'.
--
-- == The final drain (Envy ruling 1)
--
-- 'swDrainFinal' runs right before the process exits or spawns its successor: it waits at most its bound for the
-- writer to finish everything queued before it, then SEALS the writer in both outcomes -- after it this process
-- writes nothing more, so a successor never races an old write, and a caller after the seal is refused and counted.
-- On a timeout it prints the still-queued work as LOST, path by path (lines per append path, and every whole-file
-- save by name), and names the one job in flight: a held write cannot be cancelled, so that one may still land.
-- Accounting is in LINES (appends) and FILES (replaces / deletes), never bytes:
-- appends @built = written + dropped + lost + queued@, files @built = written + superseded + lost + queued@.
--
-- == Opt-out
--
-- @OPENGIRL_SMALLFILE_ASYNC=0@ runs every job inline on the caller (the old behaviour, same counters). Default ON.
module Viewer.SmallFileWriter
  ( Enc(..)
  , MkDir(..)
  , swAppend
  , swAppendBytes
  , swAppendTold
  , swSaveLines
  , Saved(..)
  , swSaveLinesTold
  , swFileName
  , swDistinctNames
  , swReplace
  , swReplaceBytes
  , swReplaceBytesVia
  , swDelete
  , swDeleteAfter
  , PendingRead(..)
  , swPending
  , swPendingIn
  , swReadString
  , swReadBytes
  , swReadBytesE
  , swReadOwnLines
  , swOwnLine
  , swListDir
  , swDeleteExisting
  , swDrainFinal
    -- * test seam (small-file-writer-selftest)
  , DrainReport(..)
  , swDrainFinalR
  , Writer
  , WriteHook
  , newWriterWith
  , installWriter
  , defaultHook
  , swCountsOf
  , failLine
  ) where

import Control.Concurrent (forkIO, forkOS, rtsSupportsBoundThreads)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, readMVar, modifyMVar, takeMVar)
import Control.Concurrent.STM
  ( TMVar, TQueue, TVar, STM, atomically, newEmptyTMVarIO, newTQueueIO, newTVarIO, readTMVar, readTQueue, readTVar
  , tryPutTMVar, writeTQueue, writeTVar, modifyTVar' )
import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, fromException, try)
import Control.Monad (unless, void, when)
import Data.Char (ord, toLower)
import Data.IORef (newIORef, readIORef, modifyIORef')
import Data.List (find, intercalate)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (labelThread)
import qualified GHC.Foreign as GHCF
import GHC.IO.Encoding (getLocaleEncoding)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, takeFileName, equalFilePath)
import System.IO (IOMode(..), TextEncoding, hFlush, hGetContents', mkTextEncoding, stdout, withFile)
import System.IO.Error (ioeGetFileName, ioeSetFileName, isDoesNotExistError, isFullError, isPermissionError)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import qualified Viewer.SafeFile as SF

-- | The file's text encoding, exactly as its old call site had it.
data Enc
  = EncUtf8    -- ^ UTF-8//ROUNDTRIP (the old @withUtf8File@: chat / IM logs and histories)
  | EncLocale  -- ^ the Handle default (the old @appendFile@ / @writeFile@ / @withFile@)
  deriving (Eq, Show)

-- | Create the path's directory first (inside the job: a mkdir is disk I/O too).
data MkDir = MkDir | NoMkDir
  deriving (Eq, Show)

data Payload
  = PText  !Enc !T.Text
  | PBytes !LBS.ByteString   -- every chunk forced by the sender
  | PBytesVia !FilePath !LBS.ByteString   -- a replace written to this temp path, then renamed over the target

data Job
  = JAppend  !FilePath !MkDir !Payload !Int !Int !(Maybe (TMVar Saved))
                                                 -- path, mkdir, text or bytes, lines, bytes (cap units), who waits
  | JReplace !FilePath !MkDir !Payload !Int !(Maybe (TMVar Saved))
                                                 -- path, mkdir, content, sequence number, who waits for the answer
  | JDelete  !FilePath !Int !(Maybe (IO Saved))  -- path, sequence number, only if this earlier job ended 'SavedOk'
  | JDrain   !(MVar ())                          -- everything queued before it is done

-- | How one job ended.
data Saved
  = SavedOk           -- ^ it is on the disk
  | SavedNot !String  -- ^ it is not: why, in words for the user (forced by the writer)
  | SavedNewer        -- ^ a newer save / delete of the same path took its place: that one has the answer
  deriving (Eq, Show)

-- | What a reader of @path@ must see instead of the disk, if anything.
data PendingRead
  = NotPending                -- ^ nothing queued for the path: read the disk as before
  | PendingText !Enc !T.Text  -- ^ a whole-file save is queued: this is the file's content
  | PendingBytes !LBS.ByteString
  | PendingDelete             -- ^ a delete is queued: the file is gone

data Counts = Counts
  { cABuilt :: !Int, cAWritten :: !Int, cADropped :: !Int, cALost :: !Int, cARefused :: !Int
  , cFBuilt :: !Int, cFWritten :: !Int, cFSuperseded :: !Int, cFLost :: !Int, cFRefused :: !Int
  }

zeroCounts :: Counts
zeroCounts = Counts 0 0 0 0 0 0 0 0 0 0

-- | Wraps the real disk action of one job (path, action). Production: 'defaultHook'. The selftest sleeps inside it.
type WriteHook = FilePath -> IO () -> IO ()

defaultHook :: WriteHook
defaultHook _ act = act

data Writer = Writer
  { wAsync    :: !Bool
  , wHook     :: !WriteHook
  , wQueue    :: !(TQueue Job)
  , wQBytes   :: !(TVar Int)                                  -- append bytes queued
  , wQAppend  :: !(TVar (Map.Map FilePath Int))               -- append LINES queued, per path
  , wQFiles   :: !(TVar Int)                                  -- replace / delete jobs queued (superseded ones too)
  , wPendingM :: !(TVar (Map.Map FilePath (Int, Maybe Payload)))  -- newest queued replace (Just) / delete (Nothing)
  , wSeq      :: !(TVar Int)
  , wCounts   :: !(TVar Counts)
  , wInFlight :: !(TVar (Maybe (FilePath, Int, Int)))         -- the job being written: path, sequence (-1 = append), lines
  , wSealed   :: !(TVar Bool)
  , wFailAt   :: !(TVar (Map.Map FilePath Word64))            -- last printed failure per path (rate limit)
  , wDropSeen :: !(TVar Int)                                  -- drops already announced by the writer
  , wUnread   :: !(TVar [FilePath])                           -- 'swReadOwnLines' could not read these: never saved
  }

-- | Append text the writer may hold at once (Envy ruling 3).
capBytes :: Int
capBytes = 8 * 1024 * 1024

-- ---------------------------------------------------------------------------
-- The process's writer
-- ---------------------------------------------------------------------------

{-# NOINLINE globalVar #-}
globalVar :: MVar (Maybe Writer)
globalVar = unsafePerformIO (newMVar Nothing)

getWriter :: IO Writer
getWriter = do
  m <- readMVar globalVar
  case m of
    Just w  -> pure w
    Nothing -> modifyMVar globalVar $ \m' -> case m' of
      Just w  -> pure (m', w)
      Nothing -> do
        env <- lookupEnv "OPENGIRL_SMALLFILE_ASYNC"
        let async = env /= Just "0"
        w <- newWriterWith async defaultHook
        say $ "[SFW] small-file writer: " ++ (if async
          then "ASYNC (one writer thread, append cap " ++ show (capBytes `div` (1024 * 1024)) ++ " MB)"
          else "INLINE on the caller (OPENGIRL_SMALLFILE_ASYNC=0)")
        pure (Just w, w)

-- | A writer with this hook. @async = False@ runs every job inline on the caller (the opt-out).
newWriterWith :: Bool -> WriteHook -> IO Writer
newWriterWith async hook = do
  w <- Writer async hook
         <$> newTQueueIO <*> newTVarIO 0 <*> newTVarIO Map.empty <*> newTVarIO 0 <*> newTVarIO Map.empty
         <*> newTVarIO 0 <*> newTVarIO zeroCounts <*> newTVarIO Nothing <*> newTVarIO False
         <*> newTVarIO Map.empty <*> newTVarIO 0 <*> newTVarIO []
  when async $ do
    let fork = if rtsSupportsBoundThreads then forkOS else forkIO
    tid <- fork (writerLoop w)
    labelThread tid "small-file-writer"
  pure w

-- | Make @w@ the process's writer (the selftest; production creates its own on first use).
installWriter :: Writer -> IO ()
installWriter w = modifyMVar globalVar (\_ -> pure (Just w, ()))

-- ---------------------------------------------------------------------------
-- Callers (any thread; never block on the disk)
-- ---------------------------------------------------------------------------

-- | Append @txt@ (normally one line ending in @\\n@) to @path@. Dropped and counted if the queue is full.
swAppend :: FilePath -> Enc -> T.Text -> IO ()
swAppend path enc txt = do
  t <- evaluate txt
  let !nl = max 1 (T.count (T.singleton '\n') t)
      !nb = utf8Bytes t
  enqueueAppend path NoMkDir (PText enc t) nl nb Nothing

-- | 'swAppend' that can be asked how it ended, like 'swSaveLinesTold'. A line that did not fit the queue is a 'SavedNot'.
swAppendTold :: FilePath -> Enc -> T.Text -> IO (IO Saved)
swAppendTold path enc txt = do
  t <- evaluate txt
  box <- newEmptyTMVarIO
  enqueueAppend path NoMkDir (PText enc t) (max 1 (T.count (T.singleton '\n') t)) (utf8Bytes t) (Just box)
  pure (atomically (readTMVar box))

-- | 'swAppend' for binary content (written as is, no newline translation; every chunk is forced here).
swAppendBytes :: FilePath -> MkDir -> LBS.ByteString -> IO ()
swAppendBytes path mk bs = do
  n <- evaluate (LBS.length bs)
  let !nl = max 1 (fromIntegral (LBS.count 10 bs))
      !nb = fromIntegral n
  enqueueAppend path mk (PBytes bs) nl nb Nothing

-- | A whole-file save built the way an old @withFile path WriteMode@ body wrote it: each @putL@ is one line (the old
-- @hPutStrLn h@), collected on the caller and handed over as ONE 'swReplace' in the same encoding.
swSaveLines :: FilePath -> Enc -> MkDir -> ((String -> IO ()) -> IO a) -> IO ()
swSaveLines fp enc mk body = collectLines body >>= swReplace fp enc mk

collectLines :: ((String -> IO ()) -> IO a) -> IO T.Text
collectLines body = do
  acc <- newIORef []
  _ <- body (\l -> modifyIORef' acc (l :))
  ls <- readIORef acc
  pure (T.pack (concatMap (++ "\n") (reverse ls)))

-- | 'swSaveLines' that can be asked how it ended: the action it returns waits until the file is on the disk, the save
-- failed, or a newer one took its place. Never wait on hs-render: a held disk can hold the answer for minutes.
swSaveLinesTold :: FilePath -> Enc -> MkDir -> ((String -> IO ()) -> IO a) -> IO (IO Saved)
swSaveLinesTold fp enc mk body = do
  t <- evaluate =<< collectLines body
  box <- newEmptyTMVarIO
  enqueueFile fp (\p s -> JReplace p mk (PText enc t) s (Just box)) (Just (PText enc t))
  pure (atomically (readTMVar box))

-- | A person's or group's name as part of a file name: what Windows forbids there becomes @_@, at most 80 characters.
-- (The caller puts text before and after it, so CON, NUL and a dot at the end need no care.)
swFileName :: String -> String
swFileName = take 80 . map (\c -> if c < ' ' || c `elem` ("/\\:*?\"<>|" :: String) then '_' else c)

-- | Names for one batch of files, none twice (Windows ignores letter case): a repeat gets _2, _3, ...
swDistinctNames :: [String] -> [String]
swDistinctNames = go []
  where
    go _ [] = []
    go seen (n : ns) =
      let n' = fromMaybe n (find ((`notElem` seen) . low) (n : [ n ++ "_" ++ show k | k <- [2 :: Int ..] ]))
      in n' : go (low n' : seen) ns
    low = map toLower

enqueueAppend :: FilePath -> MkDir -> Payload -> Int -> Int -> Maybe (TMVar Saved) -> IO ()
enqueueAppend path mk pl nl nb box = do
  w <- getWriter
  p <- evaluate (force path)
  let job = JAppend p mk pl nl nb box
  if not (wAsync w)
    then inline w job
    else atomically $ do
      sealed <- readTVar (wSealed w)
      if sealed then bumpC w (\c -> c { cARefused = cARefused c + nl }) >> tell job closing else do
        bumpC w (\c -> c { cABuilt = cABuilt c + nl })
        q <- readTVar (wQBytes w)
        if q + nb > capBytes
          then bumpC w (\c -> c { cADropped = cADropped c + nl }) >> tell job (SavedNot "too much was waiting to be written")
          else do
            writeTVar (wQBytes w) $! q + nb
            modifyTVar' (wQAppend w) (Map.insertWith (+) p nl)
            writeTQueue (wQueue w) job

-- | Replace @path@'s whole content with @txt@. A newer replace / delete of the same path supersedes it.
swReplace :: FilePath -> Enc -> MkDir -> T.Text -> IO ()
swReplace path enc mk txt = do
  t <- evaluate txt
  enqueueFile path (\p s -> JReplace p mk (PText enc t) s Nothing) (Just (PText enc t))

-- | 'swReplace' for binary content (every chunk is forced here, on the caller).
swReplaceBytes :: FilePath -> MkDir -> LBS.ByteString -> IO ()
swReplaceBytes path mk bs = do
  _ <- evaluate (LBS.length bs)
  enqueueFile path (\p s -> JReplace p mk (PBytes bs) s Nothing) (Just (PBytes bs))

-- | 'swReplaceBytes', crash-safe: the writer writes @tmp@ (beside @path@), then renames it over @path@, so a crash
-- mid-write leaves the old file whole. A failed write or rename is printed and counted @lost@ like any other job.
swReplaceBytesVia :: FilePath -> FilePath -> LBS.ByteString -> IO ()
swReplaceBytesVia path tmp bs = do
  _ <- evaluate (LBS.length bs)
  t <- evaluate (force tmp)
  let pl = PBytesVia t bs
  enqueueFile path (\p s -> JReplace p NoMkDir pl s Nothing) (Just pl)

-- | Delete @path@ after its queued jobs (a missing file is not an error).
swDelete :: FilePath -> IO ()
swDelete path = enqueueFile path (\p s -> JDelete p s Nothing) Nothing

-- | Delete @path@ only if the job @ans@ belongs to ended 'SavedOk'. @ans@ must come from a save or append queued BEFORE
-- this call: one queue in issue order, so the writer has its answer by now and does not wait. Not deleted counts as
-- superseded.
swDeleteAfter :: IO Saved -> FilePath -> IO ()
swDeleteAfter ans path = enqueueFile path (\p s -> JDelete p s (Just ans)) Nothing

enqueueFile :: FilePath -> (FilePath -> Int -> Job) -> Maybe Payload -> IO ()
enqueueFile path mkJob pend = do
  w <- getWriter
  p <- evaluate (force path)
  unread <- any (equalFilePath p) <$> atomically (readTVar (wUnread w))
  if unread then atomically (tell (mkJob p 0) notRead) else if not (wAsync w)
    then inline w (mkJob p 0)
    else atomically $ do
      sealed <- readTVar (wSealed w)
      if sealed then bumpC w (\c -> c { cFRefused = cFRefused c + 1 }) >> tell (mkJob p 0) closing else do
        s <- readTVar (wSeq w)
        writeTVar (wSeq w) $! s + 1
        modifyTVar' (wPendingM w) (Map.insert p (s, pend))
        modifyTVar' (wQFiles w) (+ 1)
        bumpC w (\c -> c { cFBuilt = cFBuilt c + 1 })
        writeTQueue (wQueue w) (mkJob p s)

-- | What a reader of @path@ must see in place of the disk.
swPending :: FilePath -> IO PendingRead
swPending path = do
  m <- readMVar globalVar
  case m of
    Nothing -> pure NotPending
    Just w -> do
      pm <- atomically (readTVar (wPendingM w))
      pure $ case [ v | (k, v) <- Map.toList pm, equalFilePath k path ] of
        ((_, Just (PText e t)) : _) -> PendingText e t
        ((_, Just (PBytes b))  : _) -> PendingBytes b
        ((_, Just (PBytesVia _ b)) : _) -> PendingBytes b
        ((_, Nothing)          : _) -> PendingDelete
        []                          -> NotPending

-- | Paths directly under @dir@ with a queued replace (True) or delete (False), for directory listings.
swPendingIn :: FilePath -> IO [(FilePath, Bool)]
swPendingIn dir = do
  m <- readMVar globalVar
  case m of
    Nothing -> pure []
    Just w -> do
      pm <- atomically (readTVar (wPendingM w))
      pure [ (k, maybe False (const True) v) | (k, (_, v)) <- Map.toList pm, equalFilePath (takeDirectory k) dir ]

-- ---------------------------------------------------------------------------
-- Readers of paths the writer owns (commit 2: layout presets, /importprefs, ui_* loaders incl. PreSession)
-- ---------------------------------------------------------------------------

-- | Read a text file the way the old loaders did (text mode, locale encoding, whole file), except that a QUEUED save
-- of the path wins over the disk and a queued delete reads as absent. Missing / unreadable = Nothing. When nothing is
-- queued for the path the disk is final: an in-flight write keeps its pending entry until it has completed.
swReadString :: FilePath -> IO (Maybe String)
swReadString path = do
  p <- swPending path
  case p of
    PendingText _ t -> pure (Just (T.unpack t))
    PendingBytes _  -> pure Nothing   -- no text path is ever saved as bytes
    PendingDelete   -> pure Nothing
    NotPending -> do
      r <- try (do ex <- doesFileExist path
                   if ex then Just <$> withFile path ReadMode hGetContents' else pure Nothing)
             :: IO (Either SomeException (Maybe String))
      pure (either (const Nothing) id r)

-- | 'swReadString' for a binary file (the whole file, strict): a queued save wins over the disk, a queued delete reads
-- as absent. Missing / unreadable = Nothing.
swReadBytes :: FilePath -> IO (Maybe BS.ByteString)
swReadBytes path = either (const Nothing) Just <$> swReadBytesE path

-- | 'swReadBytes' that says why there are no bytes ([HUDCACHE-RD] H2, lane-HPSCENE 2026-12-13): a queued delete is
-- 'SF.ReadAbsent'; the disk read is 'SF.readStrictE' (safe Win32 calls, no GHC Handle; opt-out
-- @OPENGIRL_SAFEFILE=0@ = the old 'BS.readFile'), absent vs unreadable as it reports them.
swReadBytesE :: FilePath -> IO (Either SF.ReadFail BS.ByteString)
swReadBytesE path = do
  p <- swPending path
  case p of
    PendingBytes b  -> pure (Right (LBS.toStrict b))
    PendingText _ _ -> pure (Left SF.ReadAbsent)   -- no binary path is ever saved as text
    PendingDelete   -> pure (Left SF.ReadAbsent)
    NotPending -> do
      r <- try (SF.readStrictE path) :: IO (Either SomeException (Either SF.ReadFail BS.ByteString))
      pure (either (Left . SF.ReadFailed . show) id r)

-- | [NOTES-FAVS] The lines of a file with the user's own words, kept in memory and saved whole (UTF-8 since
-- 2026-12-21). A queued save wins over the disk; missing = []. A file that is THERE but can't be read is [] too, and
-- this process then refuses every save of it ('SavedNot'): one new line must not take the place of all the old ones.
swReadOwnLines :: FilePath -> IO [T.Text]
swReadOwnLines path = do
  p <- swPending path
  case p of
    PendingText _ t -> pure (T.lines t)
    NotPending -> do
      r <- try (SF.readStrictE path) :: IO (Either SomeException (Either SF.ReadFail BS.ByteString))
      case either (Left . SF.ReadFailed . show) id r of
        Right bytes        -> mapM (swOwnLine . noCr) (BS8.lines bytes)
        Left SF.ReadAbsent -> pure []
        Left (SF.ReadFailed why) -> do
          say ("[SFW] cannot read " ++ SF.logPath path ++ " :: " ++ why ++ "; its saves are refused until the next start")
          w <- getWriter
          atomically (modifyTVar' (wUnread w) (path :))
          pure []
    _ -> pure []   -- a queued delete; no such file is ever saved as bytes
  where noCr l = fromMaybe l (BS.stripSuffix (BS8.pack "\r") l)

-- | One line of such a file: UTF-8; if it isn't, the PC's code page (0.7.3 and older wrote that); if that fails too
-- (the code page is another one now), Latin-1, which takes every byte. A letter may look wrong, a line is never lost.
swOwnLine :: BS.ByteString -> IO T.Text
swOwnLine l = case TE.decodeUtf8' l of
  Right t -> pure t
  Left _  -> do
    enc <- getLocaleEncoding
    r <- try (BS.useAsCStringLen l (GHCF.peekCStringLen enc)) :: IO (Either SomeException String)
    pure (either (const (TE.decodeLatin1 l)) T.pack r)

-- | 'listDirectory' of @dir@ (names; [] if it is missing or not a directory), plus the names whose save is queued,
-- minus the names whose delete is queued. The listing is 'SF.listDir' ([HUDCACHE-RD] H2: safe FindFirstFileExW /
-- FindNextFileW / FindClose; opt-out @OPENGIRL_SAFEFILE=0@ = the old 'listDirectory').
swListDir :: FilePath -> IO [FilePath]
swListDir dir = do
  r <- try (SF.listDir dir) :: IO (Either SomeException (Maybe [FilePath]))
  let onDisk = either (const []) (maybe [] id) r
  pend <- swPendingIn dir
  let created = [ takeFileName k | (k, True)  <- pend ]
      deleted = [ takeFileName k | (k, False) <- pend ]
  pure (filter (`notElem` deleted) onDisk ++ filter (`notElem` onDisk) created)

-- | Queue a delete of @path@ behind its pending jobs, if it exists. True when the file was on disk or a save of it was
-- queued (and no delete already was) -- the old @doesFileExist@ + @removeFile@ answer.
swDeleteExisting :: FilePath -> IO Bool
swDeleteExisting path = do
  p <- swPending path
  existed <- case p of
    PendingText _ _ -> pure True
    PendingBytes _  -> pure True
    PendingDelete   -> pure False
    NotPending      -> either (const False) id <$> (try (doesFileExist path) :: IO (Either SomeException Bool))
  when existed (swDelete path)
  pure existed

-- | What one final drain found (the selftest checks it; production only prints the line).
data DrainReport = DrainReport
  { drTimedOut   :: !Bool
  , drLostLines  :: !Int          -- queued append lines at the seal (LOST if the process exits)
  , drLostFiles  :: ![FilePath]   -- queued whole-file saves / deletes at the seal, excluding the one in flight
  , drInFlight   :: !(Maybe FilePath)
  , drReconciled :: !Bool
  }

-- | Before the process exits or spawns its successor: wait at most @ms@ for everything queued, then SEAL (both
-- outcomes). Prints exactly one line. A no-op when the writer was never used.
swDrainFinal :: Int -> String -> IO ()
swDrainFinal ms tag = swDrainFinalR ms tag >> pure ()

swDrainFinalR :: Int -> String -> IO DrainReport
swDrainFinalR ms tag = do
  m <- readMVar globalVar
  case m of
    Nothing -> pure (DrainReport False 0 [] Nothing True)
    Just w -> do
      t0 <- getMonotonicTimeNSec
      r <- if not (wAsync w) then pure (Just ()) else do
        done <- newEmptyMVar
        atomically (writeTQueue (wQueue w) (JDrain done))
        timeout (ms * 1000) (takeMVar done)
      t1 <- getMonotonicTimeNSec
      (c, qa, qf, pm, inflight) <- atomically $ do
        writeTVar (wSealed w) True
        (,,,,) <$> readTVar (wCounts w) <*> readTVar (wQAppend w) <*> readTVar (wQFiles w)
               <*> readTVar (wPendingM w) <*> readTVar (wInFlight w)
      let qLines = sum (Map.elems qa)
          -- the job in flight is in no tally yet: count it as in flight (lines for an append, 1 file otherwise)
          (ifLines, ifFiles) = case inflight of
            Just (_, s, n) | s < 0 -> (n, 0)
            Just _                 -> (0, 1)
            Nothing                -> (0, 0)
          aGap = cABuilt c - (cAWritten c + cADropped c + cALost c + qLines + ifLines)
          fGap = cFBuilt c - (cFWritten c + cFSuperseded c + cFLost c + qf + ifFiles)
          tally = " | appends built=" ++ show (cABuilt c) ++ " written=" ++ show (cAWritten c)
            ++ " dropped=" ++ show (cADropped c) ++ " lost=" ++ show (cALost c) ++ " queued=" ++ show qLines
            ++ " inflight=" ++ show ifLines
            ++ " | files built=" ++ show (cFBuilt c) ++ " written=" ++ show (cFWritten c)
            ++ " superseded=" ++ show (cFSuperseded c) ++ " lost=" ++ show (cFLost c) ++ " queued=" ++ show qf
            ++ " inflight=" ++ show ifFiles
            ++ " | refused-after-seal lines=" ++ show (cARefused c) ++ " files=" ++ show (cFRefused c)
            ++ (if aGap == 0 && fGap == 0 then " reconciled=yes"
                else " reconciled=NO gapLines=" ++ show aGap ++ " gapFiles=" ++ show fGap)
          sealNote = "; SEALED: this process writes nothing more"
          elapsedMs = (t1 - t0) `div` 1000000
          -- A path's newest queued save is LOST unless it is the very job in flight (that one may still land).
          lostFiles = [ k | (k, (s, _)) <- Map.toList pm, fmap (\(p, s', _) -> (p, s')) inflight /= Just (k, s) ]
          showFile k = SF.logPath k ++ (case Map.lookup k pm of { Just (_, Nothing) -> " (delete)"; _ -> "" })
          rep = DrainReport (r == Nothing) qLines lostFiles (fmap (\(p, _, _) -> p) inflight) (aGap == 0 && fGap == 0)
      case r of
        Just () -> say $ "[SFW] final drain (" ++ tag ++ ") OK in " ++ show elapsedMs ++ " ms"
          ++ (if wAsync w then "" else " (inline mode)")
          ++ (if qLines + qf > 0 then " (" ++ show qLines ++ " lines / " ++ show qf
                ++ " files arrived after the drain marker: NOT written)" else "")
          ++ tally ++ sealNote
        Nothing -> say $ "[SFW] final drain (" ++ tag ++ ") TIMED OUT after " ++ show ms ++ " ms (disk stalled?):"
            ++ " LOST lines=" ++ show qLines
            ++ " [" ++ intercalate ", " [ SF.logPath k ++ "=" ++ show n | (k, n) <- Map.toList qa ] ++ "]"
            ++ " files=" ++ show (length lostFiles) ++ " [" ++ intercalate ", " (map showFile lostFiles) ++ "]"
            ++ " in-flight=" ++ maybe "none" (\(k, _, _) -> SF.logPath k ++ " (cannot be cancelled: may still land)") inflight
            ++ tally ++ sealNote
      pure rep

-- ---------------------------------------------------------------------------
-- The writer thread (FREE)
-- ---------------------------------------------------------------------------

writerLoop :: Writer -> IO ()
writerLoop w = do
  (job, sealed) <- atomically $ do
    j <- readTQueue (wQueue w)
    sealed <- readTVar (wSealed w)
    unqueue w j
    case j of
      JDrain _ -> pure ()
      _ | sealed -> discard w j
        | otherwise -> writeTVar (wInFlight w) (Just (jobPath j, jobSeq j, jobLines j))
    pure (j, sealed)
  case job of
    JDrain done -> putMVar done ()
    _ | sealed -> pure ()
      | otherwise -> do
          ok <- runJob w job
          atomically $ do
            writeTVar (wInFlight w) Nothing
            account w job ok
          announceDrops w
  writerLoop w

-- | Take a dequeued job off the queued tallies.
unqueue :: Writer -> Job -> STM ()
unqueue w j = case j of
  JAppend p _ _ nl nb _ -> do
    modifyTVar' (wQBytes w) (subtract nb)
    modifyTVar' (wQAppend w) (Map.update (\n -> if n - nl <= 0 then Nothing else Just (n - nl)) p)
  JReplace {} -> modifyTVar' (wQFiles w) (subtract 1)
  JDelete {}  -> modifyTVar' (wQFiles w) (subtract 1)
  JDrain _    -> pure ()

-- | After the seal: the job was printed as LOST by the drain; count it so and drop its pending entry.
discard :: Writer -> Job -> STM ()
discard w j = case j of
  JAppend _ _ _ nl _ _ -> bumpC w (\c -> c { cALost = cALost c + nl }) >> tell j closing
  _ -> do
    clearPending w j
    bumpC w (\c -> c { cFLost = cFLost c + 1 })
    tell j closing

-- | Answer whoever waits for this save ('swSaveLinesTold', 'swAppendTold'), if anyone does.
tell :: Job -> Saved -> STM ()
tell j end = case j of
  JReplace _ _ _ _ (Just box)  -> void (tryPutTMVar box end)
  JAppend _ _ _ _ _ (Just box) -> void (tryPutTMVar box end)
  _                            -> pure ()

-- | The answer for a save that came after the seal, or was still queued at it.
closing :: Saved
closing = SavedNot "the viewer was closing"

-- | The answer for a save of a file 'swReadOwnLines' could not read.
notRead :: Saved
notRead = SavedNot ("the viewer could not read it when it started, so it was left as it is; "
                    ++ "restart the viewer and try again")

jobPath :: Job -> FilePath
jobPath j = case j of
  JAppend p _ _ _ _ _ -> p
  JReplace p _ _ _ _ -> p
  JDelete p _ _     -> p
  JDrain _          -> ""

jobLines :: Job -> Int
jobLines j = case j of
  JAppend _ _ _ nl _ _ -> nl
  _                    -> 0

jobSeq :: Job -> Int
jobSeq j = case j of
  JReplace _ _ _ s _ -> s
  JDelete _ s _    -> s
  _                -> -1

-- | Is this replace / delete still the newest for its path? (False = superseded: skip it.) Inline mode keeps no
-- pending map: every inline job is current.
isCurrent :: Writer -> Job -> IO Bool
isCurrent w j = if not (wAsync w) then pure True else case j of
  JReplace p _ _ s _ -> cur p s
  JDelete p s _    -> cur p s
  _                -> pure True
  where cur p s = do
          pm <- atomically (readTVar (wPendingM w))
          pure (fmap fst (Map.lookup p pm) == Just s)

clearPending :: Writer -> Job -> STM ()
clearPending w j = case j of
  JReplace p _ _ s _ -> clr p s
  JDelete p s _    -> clr p s
  _                -> pure ()
  where clr p s = modifyTVar' (wPendingM w) (Map.update (\v@(s', _) -> if s' == s then Nothing else Just v) p)

-- | Run one job's disk action ('SavedNewer' = superseded, or a 'swDeleteAfter' whose save failed: skipped).
runJob :: Writer -> Job -> IO Saved
runJob w j = do
  current <- isCurrent w j
  wanted <- case j of
    JDelete _ _ (Just ans) | current -> (== SavedOk) <$> ans
    _                                -> pure current
  if not wanted then pure SavedNewer else do
    r <- try (wHook w (jobPath j) (diskAction j)) :: IO (Either SomeException ())
    case r of
      Right () -> pure SavedOk
      Left err -> do
        now <- getMonotonicTimeNSec
        doSay <- atomically $ do
          fm <- readTVar (wFailAt w)
          let p = jobPath j
              due = maybe True (\t -> now - t >= 1000000000) (Map.lookup p fm)
          when due $ writeTVar (wFailAt w) (Map.insert p now fm)
          pure due
        when doSay $ say (failLine (jobPath j) err)
        SavedNot <$> evaluate (force (failWords err))

-- | The printed line of a failed job. It goes to the log file people send us, so it carries no resident's name:
-- 'SF.logPath' for the path, and again inside the error, which has the path too.
failLine :: FilePath -> SomeException -> String
failLine p err = "[SFW] WRITE FAILED " ++ SF.logPath p ++ " :: " ++ case fromException err of
  Just io | Just f <- ioeGetFileName io -> show (ioeSetFileName io (SF.logPath f))
  _                                     -> show err

-- | Why a disk call failed, for the person at the screen (the printed line has the raw error).
failWords :: SomeException -> String
failWords e = case fromException e of
  Just io | isFullError io         -> "the disk is full"
          | isPermissionError io   -> "Windows does not allow writing there, or another program has the file open"
          | isDoesNotExistError io -> "the folder is not there"
  _                                -> show e

account :: Writer -> Job -> Saved -> STM ()
account w j res = case j of
  JAppend _ _ _ nl _ _ -> do
    case res of
      SavedNot _ -> bumpC w (\c -> c { cALost = cALost c + nl })
      _          -> bumpC w (\c -> c { cAWritten = cAWritten c + nl })
    tell j res
  JDrain _ -> pure ()
  _ -> do
    clearPending w j
    case res of
      SavedNewer -> bumpC w (\c -> c { cFSuperseded = cFSuperseded c + 1 })
      SavedOk    -> bumpC w (\c -> c { cFWritten = cFWritten c + 1 })
      SavedNot _ -> bumpC w (\c -> c { cFLost = cFLost c + 1 })
    tell j res

-- | [SAFEFILE] (lane-HP 2026-11-06, ALPHA MUST F1): every disk call here goes through "Viewer.SafeFile" -- safe
-- foreign calls, so a held volume holds this writer's OS thread only, never a capability (and with it every GC
-- sync, hs-render included). Same bytes as the old Handle / directory calls; @OPENGIRL_SAFEFILE=0@ restores those.
diskAction :: Job -> IO ()
diskAction j = case j of
  JAppend p mk pl _ _ _ -> do
    when (mk == MkDir) $ SF.createDirectoryIfMissing (takeDirectory p)
    case pl of
      PText enc t -> encOf enc >>= \me -> SF.appendText "SmallFileWriter.append" me p t
      PBytes b    -> SF.appendLazy "SmallFileWriter.append" p b
      PBytesVia _ b -> SF.appendLazy "SmallFileWriter.append" p b   -- never built for an append
  JReplace p mk pl _ _ -> do
    when (mk == MkDir) $ SF.createDirectoryIfMissing (takeDirectory p)
    case pl of
      PText enc t -> encOf enc >>= \me -> SF.writeText "SmallFileWriter.replace" me p t
      PBytes b    -> SF.writeLazy "SmallFileWriter.replace" p b
      PBytesVia tmp b -> SF.writeLazy "SmallFileWriter.replaceVia" tmp b >> SF.renameReplace tmp p
  JDelete p _ _ -> SF.removeIfExists p
  JDrain _ -> pure ()

-- | The encoding the old Handle had: 'Nothing' = the Handle default (the locale encoding).
encOf :: Enc -> IO (Maybe TextEncoding)
encOf enc = case enc of
  EncUtf8   -> Just <$> mkTextEncoding "UTF-8//ROUNDTRIP"
  EncLocale -> pure Nothing

-- | One line when appends were dropped since the last announcement (from the writer, never the caller).
announceDrops :: Writer -> IO ()
announceDrops w = do
  (d, seen) <- atomically ((,) <$> (cADropped <$> readTVar (wCounts w)) <*> readTVar (wDropSeen w))
  unless (d == seen) $ do
    atomically (writeTVar (wDropSeen w) d)
    say $ "[SFW] append queue was full (" ++ show (capBytes `div` (1024 * 1024)) ++ " MB): dropped lines="
      ++ show (d - seen) ++ " (cumulative " ++ show d ++ ")"

-- | The opt-out: the job on the caller, the old behaviour, same counters and the same seal.
inline :: Writer -> Job -> IO ()
inline w j = do
  sealed <- atomically (readTVar (wSealed w))
  let (isA, n) = case j of
        JAppend _ _ _ nl _ _ -> (True, nl)
        _                    -> (False, 1)
  if sealed
    then atomically $ do
      bumpC w (\c -> if isA then c { cARefused = cARefused c + n } else c { cFRefused = cFRefused c + 1 })
      tell j closing
    else do
      atomically $ bumpC w (\c -> if isA then c { cABuilt = cABuilt c + n } else c { cFBuilt = cFBuilt c + 1 })
      ok <- runJob w j
      atomically (account w j ok)

bumpC :: Writer -> (Counts -> Counts) -> STM ()
bumpC w f = modifyTVar' (wCounts w) f

-- | The writer's counters, by name (the selftest).
swCountsOf :: Writer -> IO [(String, Int)]
swCountsOf w = do
  c <- atomically (readTVar (wCounts w))
  pure [ ("aBuilt", cABuilt c), ("aWritten", cAWritten c), ("aDropped", cADropped c), ("aLost", cALost c)
       , ("aRefused", cARefused c), ("fBuilt", cFBuilt c), ("fWritten", cFWritten c)
       , ("fSuperseded", cFSuperseded c), ("fLost", cFLost c), ("fRefused", cFRefused c) ]

-- | UTF-8 length without allocating.
utf8Bytes :: T.Text -> Int
utf8Bytes = T.foldl' (\n c -> n + len (ord c)) 0
  where len o | o < 0x80 = 1
              | o < 0x800 = 2
              | o < 0x10000 = 3
              | otherwise = 4 :: Int

say :: String -> IO ()
say s = do
  putStrLn s
  hFlush stdout
