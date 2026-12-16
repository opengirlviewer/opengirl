{-# LANGUAGE ScopedTypeVariables #-}
-- | safe-file-selftest -- [SAFEFILE] gate G1 (lane-HP 2026-11-06, ALPHA MUST F1; design page
-- memory/lanes/lane-HP_F1F2_SAFEFILE_DESIGN_2026-11-06.md sec 3; Envy [769606] READ OK + condition 2; sharing
-- ruling + conditions 1-2 Envy [e743de]).
--
-- The real Viewer.SafeFile, both modes explicitly (the @...M@ seam):
--   EQ       every case runs through the OLD call into old/<case>/ and through the safe call into new/<case>/.
--            PASS = the same outcome (both returned, or both threw with the same IOError class), the case's premise
--            (throws or not) holds for the old call, and the two trees are byte-equal: the same names, the same
--            directories, every byte. The share-* cases do it with a second handle holding the file open (a reader
--            such as an AV / backup tool, a log tailer, another writer, a reader that denies writers).
--   NEG      a 1-byte change, a file present in one tree only, and a text payload written raw (LF, no Handle) must
--            each compare UNEQUAL: the comparator sees bytes, names, and the newline translation.
--   TEXT     textBytes of a known string = its known CRLF + UTF-8 bytes.
--   ROUTE    each function's New form fails with an error naming SafeFile, its Old form without one (the mode reaches
--            the safe code).
--   SHARE    a reader probing mid-write: refused (32) on a FRESH file, admitted on an EXISTING one rewritten in place
--            and on an append; NEG: the old call admits it on a fresh file too (the probe discriminates).
--   SHARE-LOG  a sharing violation is logged once per site (a second one adds no line) and never drops the write;
--            NEG: none of the reader- / tailer-held cases hit one.
--   E1       GetLastError read (unsafe) right after a FAILED safe CreateFileW of <tmp>\no_such_dir\x.bin = 3
--            (PATH_NOT_FOUND); a good path = 0. E1s: the same read from 4 threads x 500 failed opens while another
--            thread allocates (-N4), so the reads share the capabilities with a busy thread.
--   EXISTS   (2026-11-11) the existence check, both modes: a file = True, a missing file, a missing parent and a
--            directory = False; Old and New agree on every one.
--   DEFAULT  OPENGIRL_SAFEFILE unset = New; "0" = Old.
-- Exit 0 = PASS.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, SomeException, bracket, evaluate, fromException, try)
import Control.Monad (forM, forM_, unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Bits (shiftL, shiftR, xor, (.|.))
import Data.Either (isLeft)
import Data.IORef
import Data.List (isInfixOf, sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8, Word32, Word64)
import Foreign.C.String (CWString, withCWString)
import Foreign.C.Types (CInt(..))
import Foreign.Ptr (Ptr, nullPtr, ptrToIntPtr)
import System.Directory
  ( createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getCurrentDirectory, getFileSize
  , listDirectory, removeDirectoryRecursive )
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (makeRelative, (</>))
import System.IO (BufferMode(..), IOMode(..), TextEncoding, hSetBuffering, mkTextEncoding, stdout, withBinaryFile)
import System.IO.Error (IOErrorType, ioeGetErrorType)
import System.IO.Unsafe (unsafeInterleaveIO)
import qualified System.Directory as Dir
import qualified System.IO as IO
import Viewer.SafeFile
  ( Mode(..), safeFileMode, announce, writeStrictM, writeLazyM, appendLazyM, writeTextM, appendTextM, renameReplaceM
  , removeM, removeIfExistsM, createDirectoryIfMissingM, textBytes, lastErrorOfOpen, sharingViolationSites
  , missOnIOError, readMissCount, doesFileExistM )

-- The test's own handles (a second opener of the same file). Not part of the module under test.
foreign import ccall safe "CreateFileW"
  t_CreateFileW :: CWString -> Word32 -> Word32 -> Ptr () -> Word32 -> Word32 -> Ptr () -> IO (Ptr ())
foreign import ccall safe "CloseHandle"
  t_CloseHandle :: Ptr () -> IO CInt
foreign import ccall unsafe "GetLastError"
  t_GetLastError :: IO Word32

genericRead, genericWrite, shareR, shareRWD :: Word32
genericRead  = 0x80000000
genericWrite = 0x40000000
shareR       = 0x1
shareRWD     = 0x7

-- | (name, the old call is expected to throw, the action in a given mode, with a site name, in a directory)
data Case = Case String Bool (Mode -> String -> FilePath -> IO ())

type Tree = [(FilePath, Maybe BS.ByteString)]   -- Nothing = a directory

type Outcome = Either (String, Maybe IOErrorType) ()

-- | Deterministic pseudo-random bytes (xorshift64*), so a failure reproduces.
rand :: Word64 -> Int -> BS.ByteString
rand seed n = fst (BS.unfoldrN n step (seed * 0x9E3779B97F4A7C15 + 0x2545F4914F6CDD1D))
  where
    step :: Word64 -> Maybe (Word8, Word64)
    step s0 =
      let s1 = s0 `xor` (s0 `shiftR` 12)
          s2 = s1 `xor` (s1 `shiftL` 25)
          s3 = s2 `xor` (s2 `shiftR` 27)
      in Just (fromIntegral ((s3 * 0x2545F4914F6CDD1D) `shiftR` 56), s3)

-- | Six chunks, one of them empty, two larger than any Handle buffer.
multi :: LBS.ByteString
multi = LBS.fromChunks [rand 20 10, BS.empty, rand 21 70000, rand 22 1, rand 23 300000, rand 24 4096]

-- | Non-ASCII in the BMP and above it, LF, an existing CRLF (the Handle writes CR CR LF for it), a tab.
uText, lText :: T.Text
uText = T.pack "h\233llo \10003 caf\233 \128512\nline two\r\nline three\n\ttab end"
lText = T.pack "plain ascii\nline 2\r\nlast line\n"

-- | Run @act@ while a second handle holds @p@ open (OPEN_EXISTING) with the given access and share mode.
withHolder :: Word32 -> Word32 -> FilePath -> IO a -> IO a
withHolder access share p act = bracket open (void . t_CloseHandle) (const act)
  where
    open = do
      h <- withCWString p $ \w -> t_CreateFileW w access share nullPtr 3 0x80 nullPtr
      if ptrToIntPtr h == -1 then ioError (userError ("selftest holder could not open " ++ p)) else pure h

-- | Open @p@ for reading (sharing everything) and close it: 0 = it opened, else the Win32 error.
probeOpen :: FilePath -> IO Word32
probeOpen p = do
  h <- withCWString p $ \w -> t_CreateFileW w genericRead shareRWD nullPtr 3 0x80 nullPtr
  if ptrToIntPtr h == -1 then t_GetLastError else t_CloseHandle h >> pure 0

-- | A lazy payload whose second chunk, forced by the writer MID-WRITE (its handle open), probes the file.
probingPayload :: FilePath -> IORef (Maybe Word32) -> IO LBS.ByteString
probingPayload p ref = do
  rest <- unsafeInterleaveIO $ do
    r <- probeOpen p
    writeIORef ref (Just r)
    pure (BS.pack [1, 2, 3])
  pure (LBS.fromChunks [rand 60 1000, rest])

cases :: TextEncoding -> FilePath -> [Case]
cases u8 cwd =
  [ Case "strict-empty"             False $ \m s d -> writeStrictM m s (d </> "e.bin") BS.empty
  , Case "strict-1B"                False $ \m s d -> writeStrictM m s (d </> "one.bin") (BS.singleton 0x41)
  , Case "strict-64KiB"             False $ \m s d -> writeStrictM m s (d </> "k64.bin") (rand 1 65536)
  , Case "strict-1MiB-random"       False $ \m s d -> writeStrictM m s (d </> "m1.bin") (rand 2 1048576)
  , Case "lazy-empty"               False $ \m s d -> writeLazyM m s (d </> "le.bin") LBS.empty
  , Case "lazy-multichunk"          False $ \m s d -> writeLazyM m s (d </> "lc.bin") multi
  , Case "strict-replace-longer"    False $ \m s d -> do
      writeStrictM m s (d </> "r.bin") (rand 3 100000)
      writeStrictM m s (d </> "r.bin") (BS.pack [1, 2, 3])
  , Case "lazy-replace-longer"      False $ \m s d -> do
      writeLazyM m s (d </> "rl.bin") multi
      writeLazyM m s (d </> "rl.bin") (LBS.fromStrict (rand 4 10))
  , Case "lazy-append-x2"           False $ \m s d -> do
      appendLazyM m s (d </> "a.bin") multi
      appendLazyM m s (d </> "a.bin") (LBS.fromStrict (rand 5 777))
  , Case "text-utf8-write"          False $ \m s d -> writeTextM m s utf (d </> "u.txt") uText
  , Case "text-utf8-empty"          False $ \m s d -> writeTextM m s utf (d </> "ue.txt") T.empty
  , Case "text-utf8-replace-longer" False $ \m s d -> do
      writeTextM m s utf (d </> "ur.txt") (T.replicate 50 uText)
      writeTextM m s utf (d </> "ur.txt") (T.pack "short\n")
  , Case "text-utf8-append-x2"      False $ \m s d -> do
      appendTextM m s utf (d </> "ua.txt") uText
      appendTextM m s utf (d </> "ua.txt") (T.pack "second \10003 line\n")
  , Case "text-locale-write"        False $ \m s d -> writeTextM m s Nothing (d </> "l.txt") lText
  , Case "text-locale-append-x2"    False $ \m s d -> do
      appendTextM m s Nothing (d </> "la.txt") lText
      appendTextM m s Nothing (d </> "la.txt") lText
  , Case "temp-rename-over-existing" False $ \m s d -> do
      writeStrictM m s (d </> "cfg.json") (rand 6 5000)
      writeLazyM m s (d </> "cfg.json.tmp") (LBS.fromStrict (rand 7 1234))
      renameReplaceM m (d </> "cfg.json.tmp") (d </> "cfg.json")
  , Case "rename-to-new-name"       False $ \m s d -> do
      writeStrictM m s (d </> "t.tmp") (rand 8 64)
      renameReplaceM m (d </> "t.tmp") (d </> "t.bin")
  , Case "rename-missing-throws"    True  $ \m _ d -> renameReplaceM m (d </> "nope.tmp") (d </> "x.bin")
  , Case "remove-existing"          False $ \m s d -> do
      writeStrictM m s (d </> "x.bin") (rand 9 10)
      writeStrictM m s (d </> "keep.bin") (rand 10 10)
      removeM m (d </> "x.bin")
  , Case "remove-missing-throws"    True  $ \m _ d -> removeM m (d </> "nope.bin")
  , Case "removeIfExists-existing"  False $ \m s d -> do
      writeStrictM m s (d </> "x.bin") (rand 11 10)
      removeIfExistsM m (d </> "x.bin")
  , Case "removeIfExists-missing"   False $ \m _ d -> removeIfExistsM m (d </> "nope.bin")
  , Case "removeIfExists-missing-dir" False $ \m _ d -> removeIfExistsM m (d </> "nodir" </> "nope.bin")
  , Case "removeIfExists-directory" False $ \m _ d -> do
      createDirectory (d </> "sub")
      removeIfExistsM m (d </> "sub")
  , Case "mkdir-nested"             False $ \m s d -> do
      createDirectoryIfMissingM m (d </> "a" </> "b" </> "c")
      writeStrictM m s (d </> "a" </> "b" </> "c" </> "f.bin") (rand 12 33)
  , Case "mkdir-existing"           False $ \m _ d -> do
      createDirectoryIfMissingM m (d </> "a")
      createDirectoryIfMissingM m (d </> "a")
  , Case "mkdir-trailing-sep"       False $ \m _ d -> createDirectoryIfMissingM m ((d </> "t" </> "u") ++ "\\")
  , Case "mkdir-empty-path"         False $ \m _ _ -> createDirectoryIfMissingM m ""
  , Case "mkdir-forward-slashes"    False $ \m s d -> do
      createDirectoryIfMissingM m (d ++ "/fs1/fs2/fs3")
      writeStrictM m s (d </> "fs1" </> "fs2" </> "fs3" </> "f.bin") (rand 13 7)
  , Case "mkdir-over-file-throws"   True  $ \m s d -> do
      writeStrictM m s (d </> "f") (rand 14 3)
      createDirectoryIfMissingM m (d </> "f")
  , Case "mkdir-under-file-throws"  True  $ \m s d -> do
      writeStrictM m s (d </> "g") (rand 15 3)
      createDirectoryIfMissingM m (d </> "g" </> "h")
  , Case "write-missing-dir-throws" True  $ \m s d -> writeStrictM m s (d </> "nodir" </> "x.bin") (rand 16 5)
  , Case "relative-paths"           False $ \m s d -> do
      let r = makeRelative cwd d
      createDirectoryIfMissingM m (r </> "r1" </> "r2")
      writeStrictM m s (r </> "r1" </> "r2" </> "rel.bin") (rand 17 99)
  , Case "sfw-shape-append-mkdir"   False $ \m s d -> do
      createDirectoryIfMissingM m (d </> "logs" </> "chat")
      appendTextM m s utf (d </> "logs" </> "chat" </> "c.log") uText
      appendTextM m s utf (d </> "logs" </> "chat" </> "c.log") uText
    -- Envy [e743de] condition 1: an EXISTING file held open by a reader (AV / backup / viewer) still saves.
  , Case "share-reader-held-writeStrict" False $ \m s d -> do
      let p = d </> "settings.bin"
      writeStrictM m s p (rand 50 4000)
      withHolder genericRead shareRWD p (writeStrictM m s p (rand 51 300))
  , Case "share-reader-held-writeText" False $ \m s d -> do
      let p = d </> "settings.json"
      writeTextM m s utf p (T.replicate 20 uText)
      withHolder genericRead shareRWD p (writeTextM m s utf p (T.pack "{\"k\": 1}\n"))
    -- the ruling's append share mode: a tailer holding the log does not stop an append
  , Case "share-tailer-held-appendText" False $ \m s d -> do
      let p = d </> "chat.log"
      appendTextM m s utf p uText
      withHolder genericRead shareRWD p (appendTextM m s utf p uText)
  , Case "share-tailer-held-appendLazy" False $ \m s d -> do
      let p = d </> "notes.jsonl"
      appendLazyM m s p (LBS.fromStrict (rand 52 100))
      withHolder genericRead shareRWD p (appendLazyM m s p (LBS.fromStrict (rand 53 100)))
    -- condition 2: another WRITER handle -> sharing violation -> logged, retried, written (never dropped)
  , Case "share-writer-held-writeLazy-retry" False $ \m s d -> do
      let p = d </> "held.bin"
      writeStrictM m s p (rand 54 2000)
      withHolder (genericRead .|. genericWrite) shareRWD p (writeLazyM m s p multi)
    -- a holder that denies writers: the old call fails too; so does the retry, loudly (it throws)
  , Case "share-deny-write-throws"  True  $ \m s d -> do
      let p = d </> "locked.bin"
      writeStrictM m s p (rand 55 500)
      withHolder genericRead shareR p (writeStrictM m s p (rand 56 10))
  ]
  where
    utf = Just u8

outcome :: IO () -> IO Outcome
outcome act = do
  r <- try act
  pure $ case r of
    Right () -> Right ()
    Left (e :: SomeException) -> Left (show e, ioeGetErrorType <$> (fromException e :: Maybe IOException))

showOutcome :: Outcome -> String
showOutcome (Right ()) = "ok"
showOutcome (Left (msg, c)) = "threw " ++ maybe "non-IOError" show c ++ " (" ++ take 140 msg ++ ")"

-- | Every entry under d: relative path, Nothing for a directory, the bytes for a file; sorted.
tree :: FilePath -> IO Tree
tree d = do
  ex <- doesDirectoryExist d
  if ex then go "" else pure []
  where
    go rel = do
      names <- sort <$> listDirectory (d </> rel)
      concat <$> forM names (\n -> do
        let r = if null rel then n else rel </> n
        isDir <- doesDirectoryExist (d </> r)
        if isDir
          then ((r, Nothing) :) <$> go r
          else (\b -> [(r, Just b)]) <$> BS.readFile (d </> r))

-- | Nothing = equal; else the first difference.
diffTrees :: Tree -> Tree -> Maybe String
diffTrees a b
  | map fst a /= map fst b = Just ("entries differ: old " ++ show (map fst a) ++ " / new " ++ show (map fst b))
  | otherwise = case [ (p, x, y) | ((p, x), (_, y)) <- zip a b, x /= y ] of
      []              -> Nothing
      ((p, x, y) : _) -> Just (p ++ ": " ++ describe x y)
  where
    describe (Just x) (Just y)
      | BS.length x /= BS.length y = "length " ++ show (BS.length x) ++ " vs " ++ show (BS.length y)
      | otherwise = "first differing byte at " ++ show (length (takeWhile id (BS.zipWith (==) x y)))
    describe x y = kind x ++ " vs " ++ kind y
    kind = maybe "directory" (const "file")

flipByte :: Int -> BS.ByteString -> BS.ByteString
flipByte i bs = BS.concat [BS.take i bs, BS.singleton (BS.index bs i `xor` 0x01), BS.drop (i + 1) bs]

-- | Allocates until told to stop (E1s's busy neighbour).
churn :: IORef Bool -> Int -> IO ()
churn stop n = do
  s <- readIORef stop
  unless s $ do
    _ <- evaluate (length (show [n .. n + 200]))
    churn stop (if n > 100000 then 1 else n + 1)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  -- Scratch lives under the OS temp dir, NEVER in the caller's working tree: a gate runs this from a
  -- checkout, and a left-behind safefile_selftest/ made the next gate on that checkout refuse "dirty"
  -- (11-26). A fresh unique base (reserved by an openTempFile marker, so two runs on one box cannot
  -- collide) becomes the cwd, so the relative-paths case still writes cwd-relative; we cd back before
  -- removing it, because Windows will not delete a process's current directory.
  -- The cd is PROCESS-GLOBAL. It is safe only because no file-touching thread runs across it: the first cd
  -- comes before any forkIO, and the cd back comes after the E1 workers (absolute paths) are joined by takeMVar.
  -- churn may still be running then, but it touches no file.
  -- Any new forkIO case must keep that, or it must use absolute paths only.
  startDir <- getCurrentDirectory
  tmpRoot <- Dir.getTemporaryDirectory
  (marker, mh) <- IO.openTempFile tmpRoot "opengirl-safefile-selftest"
  IO.hClose mh
  let base = marker ++ ".d"
  createDirectory base
  Dir.setCurrentDirectory base
  cwd <- getCurrentDirectory
  let root = cwd </> "safefile_selftest"
  createDirectoryIfMissing True root
  putStrLn ("[SAFEFILE-SELFTEST] scratch " ++ base)
  results <- newIORef ([] :: [(String, Bool)])
  let check name ok detail = do
        putStrLn ("[SAFEFILE-SELFTEST] " ++ (if ok then "PASS " else "FAIL ") ++ name ++ " :: " ++ detail)
        modifyIORef' results ((name, ok) :)
      siteOf n = "selftest:" ++ n
  u8 <- mkTextEncoding "UTF-8//ROUNDTRIP"
  sites0 <- sharingViolationSites
  check "SHARE-LOG no site logged before any held file" (null sites0) (show sites0)

  -- EQ: old call vs safe call, byte for byte
  forM_ (cases u8 cwd) $ \(Case name throws act) -> do
    let dOld = root </> "old" </> name
        dNew = root </> "new" </> name
    createDirectoryIfMissing True dOld
    createDirectoryIfMissing True dNew
    rOld <- outcome (act Old (siteOf name) dOld)
    rNew <- outcome (act New (siteOf name) dNew)
    tOld <- tree dOld
    tNew <- tree dNew
    let premise = isLeft rOld == throws
        same = case (rOld, rNew) of
          (Right (), Right ())         -> True
          (Left (_, c1), Left (_, c2)) -> c1 == c2
          _                            -> False
        d = diffTrees tOld tNew
        nFiles = length [ () | (_, Just _) <- tNew ]
        nBytes = sum [ BS.length b | (_, Just b) <- tNew ]
    check ("EQ " ++ name) (premise && same && d == Nothing) $
      "old " ++ showOutcome rOld ++ "; new " ++ showOutcome rNew ++ "; " ++ show nFiles ++ " files, "
        ++ show nBytes ++ " B" ++ maybe "" ("; DIFF " ++) d
        ++ (if premise then "" else "; PREMISE BROKEN: the old call " ++ (if throws then "did not throw" else "threw"))

  -- SHARE-LOG: Envy [e743de] condition 2
  sites1 <- sharingViolationSites
  let countIn ss n = length (filter (== siteOf n) ss)
      heldByReaders = [ "share-reader-held-writeStrict", "share-reader-held-writeText"
                      , "share-tailer-held-appendText", "share-tailer-held-appendLazy" ]
  check "SHARE-LOG the writer-held save logged its site once (and EQ above shows it was written)"
    (countIn sites1 "share-writer-held-writeLazy-retry" == 1) (show sites1)
  check "SHARE-LOG the deny-write save logged its site once (and EQ above shows it threw, as the old call)"
    (countIn sites1 "share-deny-write-throws" == 1) (show sites1)
  check "SHARE-LOG NEG no reader- or tailer-held case hit a violation (their first open was enough)"
    (all (\n -> countIn sites1 n == 0) heldByReaders) (show sites1)
  let againDir = root </> "share_again"
      againP   = againDir </> "held.bin"
  createDirectoryIfMissing True againDir
  writeStrictM New (siteOf "share-writer-held-writeLazy-retry") againP (rand 57 100)
  rAgain <- outcome (withHolder (genericRead .|. genericWrite) shareRWD againP
                       (writeStrictM New (siteOf "share-writer-held-writeLazy-retry") againP (rand 58 64)))
  againBytes <- BS.readFile againP
  sites2 <- sharingViolationSites
  check "SHARE-LOG a second violation at a logged site adds no line, and is written"
    (sites2 == sites1 && rAgain == Right () && againBytes == rand 58 64)
    ("sites " ++ show sites2 ++ "; " ++ showOutcome rAgain ++ "; " ++ show (BS.length againBytes) ++ " B")

  -- SHARE: a reader probing mid-write (Envy [e743de] condition 1: share 0 only on a FRESH file)
  let probeDir = root </> "probe"
  createDirectoryIfMissing True probeDir
  let probe label m wr p = do
        ref <- newIORef Nothing
        pl <- probingPayload p ref
        r <- outcome (wr m (siteOf label) p pl)
        seen <- readIORef ref
        pure (r, seen)
  (rF, seenF) <- probe "probe-fresh" New writeLazyM (probeDir </> "fresh.bin")
  check "SHARE a reader opening a FRESH file mid-write is refused (32): no partial read"
    (rF == Right () && seenF == Just 32) (showOutcome rF ++ "; probe " ++ show seenF)
  writeStrictM New (siteOf "probe-existing") (probeDir </> "existing.bin") (rand 61 5000)
  (rE, seenE) <- probe "probe-existing" New writeLazyM (probeDir </> "existing.bin")
  check "SHARE a reader opening an EXISTING file mid-rewrite (in place, sharing READ) opens (0)"
    (rE == Right () && seenE == Just 0) (showOutcome rE ++ "; probe " ++ show seenE)
  writeStrictM New (siteOf "probe-append") (probeDir </> "log.txt") (rand 62 50)
  (rA, seenA) <- probe "probe-append" New appendLazyM (probeDir </> "log.txt")
  check "SHARE a tailer opening a log mid-append opens (0)"
    (rA == Right () && seenA == Just 0) (showOutcome rA ++ "; probe " ++ show seenA)
  (rO, seenO) <- probe "probe-fresh-old" Old writeLazyM (probeDir </> "fresh_old.bin")
  check "SHARE NEG the old call lets the same probe open a FRESH file mid-write (0): the probe discriminates"
    (rO == Right () && seenO == Just 0) (showOutcome rO ++ "; probe " ++ show seenO)

  -- READMISS (Envy [130957] 2026-11-06): the live cache reads (TextureCache fetchJ2CDataLive / fetchFromUrlLive,
  -- MeshCache fetchMeshDataObserved) of a FRESH file another writer still holds must be a MISS, never a throw. The
  -- read here is the open 'readFileOffHeap' makes (withBinaryFile ReadMode), run mid-write by the lazy payload.
  let rmDir = root </> "readmiss"
      openRead p = withBinaryFile p ReadMode BS.hGetContents
      midWrite label p inner = do
        ref <- newIORef Nothing
        rest <- unsafeInterleaveIO (inner >>= writeIORef ref . Just >> pure (BS.pack [1, 2, 3]))
        let pl = LBS.fromChunks [rand 63 1000, rest]
        r <- outcome (writeLazyM New (siteOf label) p pl)
        seen <- readIORef ref
        after <- BS.readFile p
        pure (r, seen, after == LBS.toStrict pl)
  createDirectoryIfMissing True rmDir
  m0 <- readMissCount
  let pA = rmDir </> "a.j2c"
  (r1, s1, whole1) <- midWrite "readmiss-first" pA (missOnIOError (siteOf "readmiss-wrapped") pA BS.empty (openRead pA))
  m1 <- readMissCount
  check "READMISS a wrapped read of a FRESH file mid-write (held, share 0) returns the miss value, counted once; the write lands whole"
    (r1 == Right () && s1 == Just BS.empty && m1 == m0 + 1 && whole1)
    (showOutcome r1 ++ "; read " ++ maybe "never ran" (show . BS.length) s1 ++ " B; misses " ++ show m0 ++ "->" ++ show m1
     ++ "; whole " ++ show whole1)
  let pB = rmDir </> "b.j2c"
  (r2, s2, whole2) <- midWrite "readmiss-bare" pB (try (openRead pB) :: IO (Either IOException BS.ByteString))
  check "READMISS NEG the same mid-write read WITHOUT the wrap throws an IOException (the markFailed path the wrap removes)"
    (r2 == Right () && maybe False isLeft s2 && whole2)
    (showOutcome r2 ++ "; bare read " ++ maybe "never ran" (either (\e -> "threw " ++ take 120 (show e)) (\b -> "OPENED " ++ show (BS.length b) ++ " B")) s2)
  bytesA <- BS.readFile pA
  r3 <- missOnIOError (siteOf "readmiss-closed") pA BS.empty (openRead pA)
  m3 <- readMissCount
  check "READMISS NEG the same wrapped read after the writer closed returns the file's bytes, no miss counted"
    (r3 == bytesA && not (BS.null r3) && m3 == m1) (show (BS.length r3) ++ " B; misses " ++ show m1 ++ "->" ++ show m3)
  r4 <- missOnIOError (siteOf "readmiss-evicted") (rmDir </> "evicted.j2c") BS.empty (openRead (rmDir </> "evicted.j2c"))
  m4 <- readMissCount
  check "READMISS a file gone between the exists check and the open (an eviction race) is a miss, counted"
    (BS.null r4 && m4 == m3 + 1) ("misses " ++ show m3 ++ "->" ++ show m4)

  -- REWRITE-HELD (Envy [130957] follow-up): after that miss the fetch re-downloads and saves again while the first
  -- writer may still hold the file. The second save must fail inside the site's own try (saveJ2CToDisk /
  -- downloadMeshAndCache: Left _ -> pure () = not cached this time), and the holder's bytes must land whole.
  let pC = rmDir </> "c.j2c"
  (r5, s5, whole5) <- midWrite "rewrite-held-first" pC
                        (try (writeStrictM New (siteOf "rewrite-held-second") pC (rand 64 700)) :: IO (Either SomeException ()))
  sitesRH <- sharingViolationSites
  check "REWRITE-HELD a second save onto a FRESH file another writer still holds throws inside its try; the holder's bytes land whole"
    (r5 == Right () && maybe False isLeft s5 && whole5)
    (showOutcome r5 ++ "; second save " ++ maybe "never ran" (either (\e -> "threw " ++ take 160 (show e)) (const "WROTE")) s5
     ++ "; whole " ++ show whole5 ++ "; sharing line logged " ++ show (siteOf "rewrite-held-second" `elem` sitesRH))

  -- NEG: the comparator must see a 1-byte change, an extra file, and the newline translation
  let negDir k = root </> ("neg" ++ show (k :: Int))
      negPair k = (negDir k </> "old", negDir k </> "new")
      st = siteOf "neg"
  let (n1o, n1n) = negPair 1
      p0 = rand 2 1048576
  mapM_ (createDirectoryIfMissing True) [n1o, n1n]
  writeStrictM Old st (n1o </> "m1.bin") p0
  writeStrictM New st (n1n </> "m1.bin") (flipByte 524288 p0)
  d1 <- diffTrees <$> tree n1o <*> tree n1n
  check "NEG 1 byte flipped at 512 KiB compares UNEQUAL" (d1 /= Nothing) (maybe "EQUAL: the comparator is blind" id d1)
  let (n2o, n2n) = negPair 2
  mapM_ (createDirectoryIfMissing True) [n2o, n2n]
  writeStrictM Old st (n2o </> "a.bin") (rand 30 100)
  writeStrictM New st (n2n </> "a.bin") (rand 30 100)
  writeStrictM New st (n2n </> "b.bin") BS.empty
  d2 <- diffTrees <$> tree n2o <*> tree n2n
  check "NEG an extra empty file in one tree compares UNEQUAL" (d2 /= Nothing) (maybe "EQUAL: the comparator is blind" id d2)
  let (n3o, n3n) = negPair 3
  mapM_ (createDirectoryIfMissing True) [n3o, n3n]
  writeStrictM Old st (n3o </> "u.txt") (TE.encodeUtf8 uText)
  writeTextM New st (Just u8) (n3n </> "u.txt") uText
  d3 <- diffTrees <$> tree n3o <*> tree n3n
  check "NEG the text written raw (LF, no Handle) compares UNEQUAL to writeText's bytes" (d3 /= Nothing)
    (maybe "EQUAL: no newline translation seen" id d3)

  -- TEXT: one known string
  tb <- textBytes u8 (T.pack "a\nb\233\r\n")
  let tbWant = BS.pack [0x61, 0x0D, 0x0A, 0x62, 0xC3, 0xA9, 0x0D, 0x0D, 0x0A]
  check "TEXT textBytes UTF-8 of \"a\\nb\\233\\r\\n\" = 61 0D 0A 62 C3 A9 0D 0D 0A" (tb == tbWant) ("got " ++ show (BS.unpack tb))

  -- ROUTE: each New form fails inside SafeFile, each Old form outside it
  let missing   = root </> "route_no_dir" </> "x.bin"
      routeFile = root </> "route_file"
      sr        = siteOf "route"
  writeStrictM Old sr routeFile (rand 41 3)
  let routes =
        [ ("writeStrict",   \m -> writeStrictM m sr missing (rand 40 5))
        , ("writeLazy",     \m -> writeLazyM m sr missing multi)
        , ("appendLazy",    \m -> appendLazyM m sr missing multi)
        , ("writeText",     \m -> writeTextM m sr (Just u8) missing uText)
        , ("appendText",    \m -> appendTextM m sr Nothing missing lText)
        , ("renameReplace", \m -> renameReplaceM m missing (root </> "route_dest.bin"))
        , ("remove",        \m -> removeM m missing)
        , ("createDirectoryIfMissing", \m -> createDirectoryIfMissingM m (routeFile </> "sub"))
        ]
      namesSafeFile = either (\(msg, _) -> "SafeFile." `isInfixOf` msg) (const False)
  forM_ routes $ \(fn, act) -> do
    rOld <- outcome (act Old)
    rNew <- outcome (act New)
    check ("ROUTE " ++ fn) (isLeft rOld && namesSafeFile rNew && not (namesSafeFile rOld))
      ("old " ++ showOutcome rOld ++ "; new " ++ showOutcome rNew)

  -- E1: GetLastError across a safe call (Envy [769606] condition 2)
  e1 <- lastErrorOfOpen (root </> "no_such_dir" </> "x.bin")
  check "E1 GetLastError after a FAILED safe CreateFileW of <tmp>\\no_such_dir\\x.bin = 3 (PATH_NOT_FOUND)" (e1 == 3)
    ("got " ++ show e1)
  let okP = root </> "e1_ok.bin"
  e1ok <- lastErrorOfOpen okP
  okEx <- doesFileExist okP
  okSz <- if okEx then getFileSize okP else pure (-1)
  check "E1 a good path opens (0) and is left an empty file" (e1ok == 0 && okEx && okSz == 0)
    ("got " ++ show e1ok ++ ", exists " ++ show okEx ++ ", size " ++ show okSz)
  stop <- newIORef False
  _ <- forkIO (churn stop 1)
  mvs <- forM [1 .. 4 :: Int] $ \k -> do
    mv <- newEmptyMVar
    _ <- forkIO $ do
      r <- try (forM [1 .. 500 :: Int] $ \i ->
                  lastErrorOfOpen (root </> "no_such_dir" </> ("x" ++ show k ++ "_" ++ show i ++ ".bin")))
             :: IO (Either SomeException [Word32])
      putMVar mv r
    pure mv
  e1s <- mapM takeMVar mvs
  writeIORef stop True
  let codes = concat [ c | Right c <- e1s ]
      errs  = [ show e | Left e <- e1s ]
      bad   = filter (/= 3) codes
  check "E1s 4 threads x 500 failed safe opens beside an allocating thread: every GetLastError = 3"
    (null errs && length codes == 2000 && null bad)
    (show (length codes) ++ " reads, " ++ show (length bad) ++ " not 3 " ++ show (take 10 bad) ++ ", " ++ show errs)

  -- EXISTS (2026-11-11): the existence check, both modes explicitly
  let exFile = root </> "exists_file.bin"
      exDir  = root </> "exists_dir"
  BS.writeFile exFile (BS.pack [1, 2, 3])
  createDirectoryIfMissing True exDir
  forM_ [ ("file", exFile, True), ("missing", root </> "exists_missing.bin", False)
        , ("missing-parent", root </> "no_such_dir" </> "x.bin", False), ("directory", exDir, False) ] $
    \(nm, p, want) -> do
      o <- doesFileExistM Old p
      n <- doesFileExistM New p
      check ("EXISTS " ++ nm ++ ": Old = " ++ show want ++ ", New = Old") (o == want && n == o)
        ("Old " ++ show o ++ ", New " ++ show n)

  -- DEFAULT: the opt-out reads OPENGIRL_SAFEFILE once; unset = New
  envV <- lookupEnv "OPENGIRL_SAFEFILE"
  let want = if envV == Just "0" then Old else New
  check ("DEFAULT safeFileMode with OPENGIRL_SAFEFILE=" ++ maybe "<unset>" id envV ++ " = " ++ show want)
    (safeFileMode == want) ("got " ++ show safeFileMode)
  announce

  rs <- reverse <$> readIORef results
  let fails = [ n | (n, False) <- rs ]
  Dir.setCurrentDirectory startDir
  if null fails
    then do
      cleaned <- try (removeDirectoryRecursive base >> Dir.removeFile marker) :: IO (Either IOException ())
      putStrLn ("[SAFEFILE-SELFTEST] scratch " ++ either (\e -> "KEPT " ++ base ++ " (" ++ show e ++ ")") (const "removed") cleaned)
      putStrLn ("[SAFEFILE-SELFTEST] ALL PASS (" ++ show (length rs) ++ " checks)") >> exitSuccess
    else do
      putStrLn ("[SAFEFILE-SELFTEST] scratch KEPT for evidence: " ++ base)
      putStrLn ("[SAFEFILE-SELFTEST] FAILED " ++ show (length fails) ++ "/" ++ show (length rs) ++ ": " ++ show fails)
      exitFailure
