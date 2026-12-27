{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Viewer.CrashBundle - BETA row 6, the CLIENT half of the crash pipeline (lane-DEVTOOLS 2026-12-03,
-- Envy GLANCE OK with conditions (a)-(d)).
--
-- On the launch AFTER a crash (never inside the crash path: the VEH / dump / crashPhasePtr code is only read
-- through the files it leaves), and only when the user said yes to crash reports, this builds one LOCAL bundle per
-- new dump: a redacted copy of the dump + a scrubbed log tail + crash_state.txt + the build id + a manifest. The
-- upload is a stub until the server half exists.
--
-- FRAME CLASS: FREE (PIN taxonomy, CLAUDE.md). 'runCrashBundler' is POD file I/O on its own forkIO thread: it reads
-- files and strict ByteStrings, touches no IORef / TVar / scene value of the viewer and forces no shared thunk.
-- Startup and login never wait on it; it prints its own ms.
--
-- WHAT LEAVES THE MACHINE IS FAIL-CLOSED, both halves:
--  * DUMP: a full-memory dump (header flag MiniDumpWithFullMemory, or a Memory64List stream) is never bundled.
--    Otherwise the copy starts as ALL ZERO bytes at the original length and only bytes that a known structure
--    claims are written back, so every RVA stays valid and anything unclaimed (unknown streams, orphan strings,
--    padding) is zero. Streams are an allow-list: a type this module does not handle is dropped and named in the
--    manifest. Raw memory (thread stacks + MemoryList ranges) is a VALUE allow-list (Envy RULING 2026-12-03 20:3x):
--    only 8-byte qwords at a virtual address = 0 mod 8 whose value points into a loaded module or into a thread's
--    captured stack survive; everything else is zero. Return addresses and frame / stack pointers survive, so the
--    stack walk survives; text in any encoding (ASCII, UTF-8, UTF-16 of any script) is gone by construction. Thread
--    contexts: flags / segments / debug registers verbatim, home slots + GP registers + Rip through the same value
--    rule, FP / vector state zero. MiscInfo keeps its first 24 bytes. Paths keep the basename.
--  * LOG: an allow-list of diagnostic tags; any other line is dropped, whatever it carries. Kept lines lose paths,
--    UUIDs and any line naming a password.
module Viewer.CrashBundle
  ( DumpVerdict(..)
  , redactMinidump
  , stackModulePointers
  , scrubLogLines
  , scrubLine
  , allowedLogTags
  , BundlerEnv(..)
  , defaultBundlerEnv
  , dumpDirMirror
  , parseConsentEnv
  , consentIdAllow
  , consentIdDecline
  , consentIdPref
  , consentDecisionB
  , handleFinalPath
  , stdoutHandle
  , readStateSnapshot
  , runCrashBundler
  , UploadResult(..)
  , uploadBundle
  , UploadTarget(..)
  , crashUploadTarget
  ) where

import Control.Exception (SomeException, try, evaluate)
import Control.Monad (forM, forM_, when, unless)
import Data.Bits ((.&.), (.|.), shiftL, testBit)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Unsafe as BSU
import Data.Char (isAlphaNum, isHexDigit, isSpace, toLower)
import Data.List (isPrefixOf, isSuffixOf, isInfixOf, sortBy, dropWhileEnd, foldl')
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Ord (comparing, Down(..))
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Word (Word8, Word16, Word32, Word64)
import Foreign.C.String (CWString, peekCWStringLen)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr, intPtrToPtr, nullPtr)
import Foreign.Storable (peekByteOff)
import GHC.Clock (getMonotonicTime)
import System.Directory
import System.Environment (lookupEnv)
import System.FilePath ((</>), takeFileName, dropExtension)
import System.IO (IOMode(..), withBinaryFile, hFileSize, hSeek, SeekMode(..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Text.Printf (printf)
import qualified Viewer.Release.Endpoints as Endpoints
import Viewer.UITypes (UIEvent(..))

-- ---------------------------------------------------------------------------------------------------------------
-- Minidump redaction (format = the public MINIDUMP_* layouts in Microsoft's minidumpapiset.h documentation)
-- ---------------------------------------------------------------------------------------------------------------

data DumpVerdict
  = DumpWithheld !String                    -- ^ not bundled at all; the reason goes in the manifest
  | DumpRedacted !BS.ByteString ![String]   -- ^ same-length copy + manifest notes (dropped streams, clipped parts)
  deriving (Show)

le16 :: BS.ByteString -> Int -> Maybe Word16
le16 bs o | o < 0 || o + 2 > BS.length bs = Nothing
          | otherwise = Just (b 0 .|. (b 1 `shiftL` 8))
  where b i = fromIntegral (BS.index bs (o + i))

le32 :: BS.ByteString -> Int -> Maybe Word32
le32 bs o | o < 0 || o + 4 > BS.length bs = Nothing
          | otherwise = Just (b 0 .|. (b 1 `shiftL` 8) .|. (b 2 `shiftL` 16) .|. (b 3 `shiftL` 24))
  where b i = fromIntegral (BS.index bs (o + i))

le64 :: BS.ByteString -> Int -> Maybe Word64
le64 bs o = do lo <- le32 bs o; hi <- le32 bs (o + 4); pure (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

-- | A byte range of the source, in bounds, or Nothing.
slice :: BS.ByteString -> Int -> Int -> Maybe BS.ByteString
slice bs off n | off < 0 || n < 0 || off + n > BS.length bs = Nothing
               | otherwise = Just (BS.take n (BS.drop off bs))

type Patch = (Int, BS.ByteString)

-- | Zero-filled buffer of the source length; each patch copied in (patches stay in bounds by construction).
applyPatches :: Int -> [Patch] -> BS.ByteString
applyPatches len ps = BSI.unsafeCreate len $ \dst -> do
  fillBytes dst 0 len
  forM_ ps $ \(off, bs) -> do
    let n = min (BS.length bs) (len - off)
    when (off >= 0 && n > 0) $
      BSU.unsafeUseAsCString bs $ \src -> copyBytes (dst `plusPtr` off) (castPtr src) n

-- ---------------------------------------------------------------------------------------------------------------
-- VALUE allow-list (Envy RULING 2026-12-03 20:3x): a kept qword must point into a loaded module or a thread stack
-- ---------------------------------------------------------------------------------------------------------------

-- | Address ranges a kept qword may point into, merged and keyed by start: start -> end (exclusive).
type PtrRanges = M.Map Word64 Word64

mkRanges :: [(Word64, Word64)] -> PtrRanges
mkRanges = M.fromDistinctAscList . merge . sortBy (comparing fst) . filter (\(a, b) -> b > a)
  where merge ((a, b) : (c, d) : rest) | c <= b    = merge ((a, max b d) : rest)
                                       | otherwise = (a, b) : merge ((c, d) : rest)
        merge xs = xs

inRanges :: PtrRanges -> Word64 -> Bool
inRanges rs v = case M.lookupLE v rs of
  Just (_, e) -> v < e
  Nothing     -> False

-- | The stream directory: (entry offset, type, size, rva).
dirEntries :: BS.ByteString -> Word32 -> Word32 -> Maybe [(Int, Word32, Word32, Word32)]
dirEntries bs nStr dirRv = forM [0 .. fromIntegral nStr - 1] $ \i -> do
  let o = fromIntegral dirRv + 12 * i
  t <- le32 bs o; s <- le32 bs (o + 4); r <- le32 bs (o + 8)
  pure (o, t, s, r)

-- | ModuleList (MINIDUMP_MODULE, 108 bytes): [BaseOfImage @+0, + SizeOfImage @+8). Any bad entry = no ranges.
moduleRanges :: BS.ByteString -> [(Int, Word32, Word32, Word32)] -> [(Word64, Word64)]
moduleRanges bs ents = concat [ fromMaybe [] (mods r) | (_, 4, _, r) <- ents ]
  where mods r = do
          n <- le32 bs (fromIntegral r)
          when (n > 100000) Nothing
          forM [0 .. fromIntegral n - 1] $ \i -> do
            let e = fromIntegral r + 4 + 108 * i
            b <- le64 bs e; sz <- le32 bs (e + 8)
            pure (b, b + fromIntegral sz)

-- | One MINIDUMP_THREAD (48 bytes): id @+0, Stack = StartOfMemoryRange @+24 + location (DataSize @+32, Rva @+36),
-- ThreadContext location (DataSize @+40, Rva @+44).
data ThreadEnt = ThreadEnt
  { teId :: !Word32, teStackVa :: !Word64, teStackSize :: !Word32, teStackRva :: !Word32
  , teCtxSize :: !Word32, teCtxRva :: !Word32 }

threadEnts :: BS.ByteString -> Word32 -> Maybe [ThreadEnt]
threadEnts bs r = do
  n <- le32 bs (fromIntegral r)
  when (n > 100000) Nothing
  forM [0 .. fromIntegral n - 1] $ \i -> do
    let e = fromIntegral r + 4 + 48 * i
    ThreadEnt <$> le32 bs e <*> le64 bs (e + 24) <*> le32 bs (e + 32) <*> le32 bs (e + 36)
              <*> le32 bs (e + 40) <*> le32 bs (e + 44)

-- | Loaded modules + every thread's captured stack, parsed BEFORE any range is redacted.
pointerRanges :: BS.ByteString -> [(Int, Word32, Word32, Word32)] -> PtrRanges
pointerRanges bs ents = mkRanges (moduleRanges bs ents ++ stacks)
  where stacks = [ (teStackVa t, teStackVa t + fromIntegral (teStackSize t))
                 | (_, 3, _, r) <- ents, t <- fromMaybe [] (threadEnts bs r) ]

-- | Same-length copy of a memory range that starts at virtual address va: zero, except each 8-byte qword at a
-- virtual address = 0 mod 8 whose value lies in a 'PtrRanges' range. Bytes outside whole aligned qwords stay zero.
keepPointers :: PtrRanges -> Word64 -> BS.ByteString -> BS.ByteString
keepPointers rs va src = BSI.unsafeCreate n $ \dst -> do
    fillBytes dst 0 n
    BSU.unsafeUseAsCString src $ \s -> go (castPtr s) dst firstOff
  where
    n = BS.length src
    firstOff = fromIntegral ((8 - (va .&. 7)) .&. 7) :: Int
    go :: Ptr Word8 -> Ptr Word8 -> Int -> IO ()
    go s dst !o
      | o + 8 > n = pure ()
      | otherwise = do
          v <- qwordAt s o 7 0
          when (inRanges rs v) $ copyBytes (dst `plusPtr` o) (s `plusPtr` o) 8
          go s dst (o + 8)
    qwordAt :: Ptr Word8 -> Int -> Int -> Word64 -> IO Word64
    qwordAt s o !k !acc
      | k < 0 = pure acc
      | otherwise = do b <- peekByteOff s (o + k) :: IO Word8
                       qwordAt s o (k - 1) ((acc `shiftL` 8) .|. fromIntegral b)

-- | x64 CONTEXT (Envy 20:3x extension OK): [0x30,0x78) = ContextFlags, MxCsr, segment selectors, EFlags and debug
-- registers, kept verbatim so a debugger still reads the record; home slots [0x00,0x30) and GP registers + Rip
-- [0x78,0x100) through the same value allow-list per qword (Rip / Rsp / Rbp survive, data registers zero);
-- [0x100,end) FP / vector state is zero (memcpy puts text in XMM). A record shorter than 0x100 is zero whole.
redactContext :: PtrRanges -> BS.ByteString -> BS.ByteString
redactContext rs c
  | BS.length c < 0x100 = BS.replicate (BS.length c) 0
  | otherwise = BS.concat [ keepPointers rs 0 (BS.take 0x30 c)
                          , BS.take 0x48 (BS.drop 0x30 c)
                          , keepPointers rs 0 (BS.take 0x88 (BS.drop 0x78 c))
                          , BS.replicate (BS.length c - 0x100) 0 ]

-- | WALK PROOF (Envy 20:3x): per thread, in stack order, the qwords at aligned virtual addresses of its captured
-- stack whose value points into a loaded module (this dump's own ModuleList). Equal on a dump and on its redacted
-- copy = the stack walk survives redaction. Nothing = no minidump / no thread list / a stack out of bounds.
stackModulePointers :: BS.ByteString -> Maybe [(Word32, [Word64])]
stackModulePointers bs = do
  sig <- le32 bs 0; nStr <- le32 bs 8; dirRv <- le32 bs 12
  when (sig /= 0x504d444d || nStr > 4096) Nothing
  ents <- dirEntries bs nStr dirRv
  let mods = mkRanges (moduleRanges bs ents)
  r <- listToMaybe [ r' | (_, 3, _, r') <- ents ]
  ts <- threadEnts bs r
  forM ts $ \t -> do
    stk <- slice bs (fromIntegral (teStackRva t)) (fromIntegral (teStackSize t))
    let firstOff = fromIntegral ((8 - (teStackVa t .&. 7)) .&. 7) :: Int
    pure (teId t, [ v | o <- [firstOff, firstOff + 8 .. BS.length stk - 8], Just v <- [le64 stk o], inRanges mods v ])

-- | A path string as a list of chars: everything before the last separator becomes 'x'.
keepBasename :: [Char] -> [Char]
keepBasename s = case lastSep of
    Nothing -> s
    Just k  -> replicate (k + 1) 'x' ++ drop (k + 1) s
  where lastSep = case [i | (i, ch) <- zip [0 :: Int ..] s, ch == '\\' || ch == '/'] of
                    [] -> Nothing
                    is -> Just (last is)

-- | MINIDUMP_STRING at rva: Length (bytes) + UTF-16 buffer + 2-byte terminator, dirs blanked.
stringPatch :: BS.ByteString -> Word32 -> Maybe Patch
stringPatch bs rva = do
  len <- le32 bs (fromIntegral rva)
  let nb = fromIntegral len
  when (odd nb || nb > 65536) Nothing
  body <- slice bs (fromIntegral rva + 4) nb
  let units = [fromMaybe 0 (le16 body (2 * i)) | i <- [0 .. nb `div` 2 - 1]]
      chars = map (toEnum . fromIntegral) units :: [Char]
      kept  = keepBasename chars
      out   = BS.pack (concat [[fromIntegral (fromEnum ch .&. 0xff), fromIntegral (fromEnum ch `div` 256)] | ch <- kept])
      term  = fromMaybe BS.empty (slice bs (fromIntegral rva + 4 + nb) 2)
  pure (fromIntegral rva, BS.concat [BS.take 4 (BS.drop (fromIntegral rva) bs), out, term])

-- | CodeView record: keep the RSDS / NB10 header (GUID / signature + age: symbol matching), basename the PDB path.
cvPatch :: BS.ByteString -> Word32 -> Word32 -> Maybe Patch
cvPatch bs size rva = do
  rec <- slice bs (fromIntegral rva) (fromIntegral size)
  let hdr | BS.take 4 rec == BS8.pack "RSDS" = Just 24
          | BS.take 4 rec == BS8.pack "NB10" = Just 16
          | otherwise = Nothing
  h <- hdr
  let path = BS8.unpack (BS.takeWhile (/= 0) (BS.drop h rec))
      kept = BS8.pack (keepBasename path)
  pure (fromIntegral rva, BS.concat [BS.take h rec, kept, BS.drop (h + BS.length kept) rec])

locPatch :: (BS.ByteString -> BS.ByteString) -> BS.ByteString -> Word32 -> Word32 -> Maybe Patch
locPatch f bs size rva = do r <- slice bs (fromIntegral rva) (fromIntegral size); pure (fromIntegral rva, f r)

-- | Redact one minidump. Pure.
redactMinidump :: BS.ByteString -> DumpVerdict
redactMinidump bs = fromMaybe (DumpWithheld "malformed minidump header or directory") $ do
  sig   <- le32 bs 0
  nStr  <- le32 bs 8
  dirRv <- le32 bs 12
  flags <- le64 bs 24
  when (nStr > 4096) Nothing
  if sig /= 0x504d444d then pure (DumpWithheld "not a minidump (signature)") else body nStr dirRv flags
  where
    body nStr dirRv flags = do
     dirEnts <- dirEntries bs nStr dirRv
     if testBit flags 1 || any (\(_, t, _, _) -> t == 9) dirEnts
     then pure (DumpWithheld "full-memory dump (MiniDumpWithFullMemory / Memory64List): never bundled")
     else do
       let rs        = pointerRanges bs dirEnts   -- from the SOURCE, before any range is redacted
           perStream = [ (o, t, s, r, streamPatches rs t s r) | (o, t, s, r) <- dirEnts ]
           kept      = [ (o, t, s, r, ps) | (o, t, s, r, Just ps) <- perStream ]
           dropped   = [ (o, t, s) | (o, t, s, _, Nothing) <- perStream, t /= 0 ]
           dirPatches = [ (o, BS.take 12 (BS.drop o bs)) | (o, _, _, _, _) <- kept ]
           -- a dropped entry stays zero (UnusedStream, size 0, rva 0)
           notes = [ printf "dropped stream type=%d size=%d (not on the redactor's allow-list)" t s | (_, t, s) <- dropped ]
           hdr   = (0, BS.take 32 bs)
       pure (DumpRedacted (applyPatches (BS.length bs) (hdr : dirPatches ++ concat [ps | (_, _, _, _, ps) <- kept])) notes)
    streamPatches :: PtrRanges -> Word32 -> Word32 -> Word32 -> Maybe [Patch]
    streamPatches rs t s r = case t of
      0  -> Just []                                 -- UnusedStream
      3  -> threadList rs r                         -- ThreadListStream
      4  -> moduleList r                            -- ModuleListStream
      5  -> memoryList rs r                         -- MemoryListStream
      6  -> exceptionStream rs r s                  -- ExceptionStream
      7  -> verbatim r s                            -- SystemInfoStream (CSDVersion string left zero = empty)
      14 -> unloadedList r s                        -- UnloadedModuleListStream
      15 -> miscInfo r s                            -- MiscInfoStream
      16 -> verbatim r s                            -- MemoryInfoListStream (numeric)
      17 -> verbatim r s                            -- ThreadInfoListStream (numeric)
      _  -> Nothing
    verbatim r s = do b <- slice bs (fromIntegral r) (fromIntegral s); pure [(fromIntegral r, b)]
    threadList rs r = do
      ts <- threadEnts bs r
      tbl <- slice bs (fromIntegral r) (4 + 48 * length ts)
      let subs = [ catMaybes [ locPatch (keepPointers rs (teStackVa t)) bs (teStackSize t) (teStackRva t)
                             , locPatch (redactContext rs) bs (teCtxSize t) (teCtxRva t) ]
                 | t <- ts ]
      pure ((fromIntegral r, tbl) : concat subs)
    moduleList r = do
      n <- le32 bs (fromIntegral r)
      when (n > 100000) Nothing
      tbl <- slice bs (fromIntegral r) (4 + 108 * fromIntegral n)
      subs <- forM [0 .. fromIntegral n - 1] $ \i -> do
        let e = fromIntegral r + 4 + 108 * i
        nameRva <- le32 bs (e + 20); cvSize <- le32 bs (e + 76); cvRva <- le32 bs (e + 80)
        pure (catMaybes [stringPatch bs nameRva, if cvSize == 0 then Nothing else cvPatch bs cvSize cvRva])
      pure ((fromIntegral r, tbl) : concat subs)     -- MiscRecord is never copied (zero)
    memoryList rs r = do
      n <- le32 bs (fromIntegral r)
      when (n > 1000000) Nothing
      tbl <- slice bs (fromIntegral r) (4 + 16 * fromIntegral n)
      subs <- forM [0 .. fromIntegral n - 1] $ \i -> do
        let e = fromIntegral r + 4 + 16 * i
        va <- le64 bs e; ds <- le32 bs (e + 8); dr <- le32 bs (e + 12)
        pure (locPatch (keepPointers rs va) bs ds dr)
      pure ((fromIntegral r, tbl) : catMaybes subs)
    exceptionStream rs r s = do
      when (s < 168) Nothing
      fixed <- slice bs (fromIntegral r) 168
      cs <- le32 bs (fromIntegral r + 160); cr <- le32 bs (fromIntegral r + 164)
      pure ((fromIntegral r, fixed) : catMaybes [locPatch (redactContext rs) bs cs cr])
    unloadedList r s = do
      hs <- le32 bs (fromIntegral r); es <- le32 bs (fromIntegral r + 4); n <- le32 bs (fromIntegral r + 8)
      when (es < 24 || n > 100000 || hs < 12) Nothing
      tbl <- slice bs (fromIntegral r) (min (fromIntegral s) (fromIntegral hs + fromIntegral es * fromIntegral n))
      let names = [ le32 bs (fromIntegral r + fromIntegral hs + fromIntegral es * i + 20) >>= stringPatch bs
                  | i <- [0 .. fromIntegral n - 1] ]
      pure ((fromIntegral r, tbl) : catMaybes names)
    miscInfo r s = do                               -- first 24 bytes only: sizes, flags, pid, process times
      b <- slice bs (fromIntegral r) (min 24 (fromIntegral s))
      pure [(fromIntegral r, b)]

-- ---------------------------------------------------------------------------------------------------------------
-- Log scrub: allow-list of diagnostic tags, then paths / UUIDs out
-- ---------------------------------------------------------------------------------------------------------------

-- | Tags whose lines may enter a bundle (crash, hang, log and memory-budget diagnostics; printers read on master
-- f33ea5c76). Every other line is dropped: chat, IM, login, hover text and anything unknown.
allowedLogTags :: [String]
allowedLogTags =
  [ "BUILD-ID", "HANGWD", "TERMDUMP", "VEH-OWNER", "VEH-CRUMB", "FFI-GUARD", "LOGQ", "ABORT", "CRASHMAP"
  , "SHUTDOWN", "VRAM-GOV", "VRAMSCALE", "ATLAS-GROW", "DEADBAND", "TP-TEX", "CRASHBUNDLE", "CRASHUP" ]
{-# INLINE allowedLogTags #-}

-- | Nothing = dropped.
scrubLine :: String -> Maybe String
scrubLine raw = do
  let l = dropWhile isSpace raw
  tag <- case l of
    ('[' : rest) -> let (t, after) = break (== ']') rest in if null after then Nothing else Just t
    _ -> Nothing
  unless (tag `elem` allowedLogTags) Nothing
  let lower = map toLower l
  when (any (`isInfixOf` lower) ["password", "passwd", "pwd="]) Nothing
  pure (take 300 (unwordsKeep (map scrubToken (wordsKeep l))))
  where
    -- split keeping the whitespace runs, so the line keeps its shape
    wordsKeep [] = []
    wordsKeep s@(c : _)
      | isSpace c = let (a, b) = span isSpace s in a : wordsKeep b
      | otherwise = let (a, b) = break isSpace s in a : wordsKeep b
    unwordsKeep = concat
    scrubToken tok
      | all isSpace tok = tok
      | any (`elem` "\\/") tok = let base = reverse (takeWhile (`notElem` "\\/") (reverse tok))
                                 in if '.' `elem` base then "<path>" ++ scrubUuids base else "<path>"
      | otherwise = scrubUuids tok
    scrubUuids s = go s
      where go [] = []
            go str@(c : cs)
              | isUuid (take 36 str) = "<uuid>" ++ go (drop 36 str)
              | otherwise = c : go cs
    isUuid u = length u == 36 && and [ if i `elem` [8, 13, 18, 23] then ch == '-' else isHexDigit ch
                                     | (i, ch) <- zip [0 :: Int ..] u ]

-- | The last @keep@ surviving lines.
scrubLogLines :: Int -> [String] -> [String]
scrubLogLines keep ls = let out = catMaybes (map scrubLine ls) in drop (length out - keep) out
{-# INLINE scrubLogLines #-}

-- ---------------------------------------------------------------------------------------------------------------
-- Files
-- ---------------------------------------------------------------------------------------------------------------

-- kernel32 only (no CRT fd: the engine DLL and the RTS need not share a CRT instance)
foreign import ccall unsafe "GetStdHandle" c_GetStdHandle :: Word32 -> IO (Ptr ())
foreign import ccall unsafe "GetFileType" c_GetFileType :: Ptr () -> IO Word32
foreign import ccall unsafe "GetFinalPathNameByHandleW"
  c_GetFinalPathNameByHandleW :: Ptr () -> CWString -> Word32 -> Word32 -> IO Word32

-- | GetStdHandle(STD_OUTPUT_HANDLE): the launcher's stdout target when Logq is off (with Logq on it is Logq's pipe,
-- and the caller passes Logq_OriginalStdHandle instead).
stdoutHandle :: IO (Ptr ())
stdoutHandle = c_GetStdHandle 0xFFFFFFF5
{-# INLINE stdoutHandle #-}

-- | The disk file behind an OS handle (the launcher's stdout target), or Nothing (null, console, pipe).
handleFinalPath :: Ptr () -> IO (Maybe FilePath)
handleFinalPath hp
  | hp == nullPtr || hp == intPtrToPtr (-1) = pure Nothing
  | otherwise = do
    ty <- c_GetFileType hp
    if ty /= 1 then pure Nothing else
      allocaArray 1024 $ \buf -> do
        n <- c_GetFinalPathNameByHandleW hp buf 1024 0
        if n == 0 || n >= 1024 then pure Nothing else do
          s <- peekCWStringLen (buf, fromIntegral n)
          pure (Just (if "\\\\?\\" `isPrefixOf` s then drop 4 s else s))
{-# INLINE handleFinalPath #-}

-- | Mirror of hang_watchdog.cpp dumpDir (read-only): OPENGIRL_HANGWD_DIR, else C:\crash_dump_archive\auto when
-- C:\crash_dump_archive exists, else "logs" (relative: the viewer's cwd is the exe dir).
dumpDirMirror :: IO FilePath
dumpDirMirror = do
  env <- lookupEnv "OPENGIRL_HANGWD_DIR"
  case env of
    Just d | not (null d) -> pure d
    _ -> do arch <- doesDirectoryExist "C:\\crash_dump_archive"
            pure (if arch then "C:\\crash_dump_archive\\auto" else "logs")
{-# INLINE dumpDirMirror #-}

-- | OPENGIRL_CRASH_CONSENT (Envy ruling 2026-12-03): a per-process consent override for legs and smoke tests,
-- never persisted. "allowed" -> Just True, "declined" -> Just False (surrounding whitespace ignored); unset or any
-- other value -> Nothing = the product path (the saved answer, default unasked).
parseConsentEnv :: Maybe String -> Maybe Bool
parseConsentEnv mv = case fmap (dropWhileEnd isSpace . dropWhile isSpace) mv of
  Just "allowed"  -> Just True
  Just "declined" -> Just False
  _               -> Nothing
{-# INLINE parseConsentEnv #-}

-- | Consent widget ids: the window's Allow / Decline buttons and the Preferences > Privacy checkbox
-- (19760-19762 had no other user at 886c1b77d).
consentIdAllow, consentIdDecline, consentIdPref :: Word32
consentIdAllow   = 19760
consentIdDecline = 19761
consentIdPref    = 19762

-- | The last consent decision in one frame's events: Just True = allow, Just False = decline, Nothing = no decision.
-- Pure so crashbundle-selftest checks it; Viewer.GUI.CrashConsent maps it to CrashConsent and persists it through the
-- config owner (configUpdate).
consentDecisionB :: [UIEvent] -> Maybe Bool
consentDecisionB = foldl' step Nothing
  where
    step _ (ButtonClicked i) | i == consentIdAllow   = Just True
                             | i == consentIdDecline = Just False
    step _ (CheckboxToggled i b) | i == consentIdPref = Just b
    step acc _ = acc
{-# INLINE consentDecisionB #-}

data BundlerEnv = BundlerEnv
  { beDumpDir      :: !FilePath
  , beBundleRoot   :: !FilePath         -- ^ "crash_bundles" beside the exe
  , beBuildId      :: !String
  , beRunStart     :: !UTCTime          -- ^ only dumps older than this run are bundled
  , beStateSnapshot :: !(Maybe String)  -- ^ crash_state.txt as read at startup, before this run reopens it
  , beCurLog       :: !(Maybe FilePath) -- ^ this run's stdout file (recorded for the next run)
  , beKeep         :: !Int              -- ^ newest bundles kept
  , beMaxDumpBytes :: !Integer
  , beLogLines     :: !Int
  }

defaultBundlerEnv :: FilePath -> String -> UTCTime -> Maybe FilePath -> Maybe String -> BundlerEnv
defaultBundlerEnv dd bid t0 cur st0 = BundlerEnv dd "crash_bundles" bid t0 st0 cur 2 (256 * 1024 * 1024) 400
{-# INLINE defaultBundlerEnv #-}

data UploadResult = UploadNotConfigured | UploadSourceBuild deriving (Show, Eq)

-- | [OUTBOUND] Where a bundle may go (owner ruling 2026-12-13: a build from source never contacts our servers).
-- 'KeepLocal' = it stays in crash_bundles\; 'UploadTo' only when the release build names a crash server
-- (Viewer.Release.Endpoints.crashUploadUrl, 'Nothing' in every source build). Pure: outbound-gate-selftest.
data UploadTarget = KeepLocal | UploadTo Text deriving (Show, Eq)

crashUploadTarget :: Maybe Text -> UploadTarget
crashUploadTarget = maybe KeepLocal UploadTo
{-# INLINE crashUploadTarget #-}

-- | STUB (Envy (c) of the card): the server half needs the owner's account. Marks the bundle pending. A build from
-- source names no crash server ('KeepLocal'): it says so in .pending, and nothing is ever sent from it.
uploadBundle :: FilePath -> IO UploadResult
uploadBundle dir = case crashUploadTarget Endpoints.crashUploadUrl of
  KeepLocal -> do
    writeFile (dir </> ".pending") "source build: crash reports stay on this PC\n"
    putStrLn ("[CRASHUP] source build: bundle kept on this PC, never sent: " ++ takeFileName dir)
    pure UploadSourceBuild
  UploadTo _ -> do
    writeFile (dir </> ".pending") "upload: not configured (server half not built)\n"
    putStrLn ("[CRASHUP] stub: bundle kept locally, upload not configured: " ++ takeFileName dir)
    pure UploadNotConfigured
{-# INLINE uploadBundle #-}

safeName :: String -> String
safeName = map (\c -> if isAlphaNum c || c `elem` "._-" then c else '_')

readHeaderFlags :: FilePath -> IO (Integer, Maybe Word64)
readHeaderFlags p = withBinaryFile p ReadMode $ \h -> do
  sz <- hFileSize h
  hSeek h AbsoluteSeek 0
  hdr <- BS.hGet h 32
  pure (sz, le64 hdr 24)

-- | The bundler. Run it on its own thread (FREE node); it never throws.
runCrashBundler :: BundlerEnv -> IO ()
runCrashBundler env = do
  t0 <- getMonotonicTime
  r <- try (bundleAll env)
  t1 <- getMonotonicTime
  case r of
    Left (e :: SomeException) ->
      printf "[CRASHBUNDLE] error (no bundle written past this point): %s ms=%.1f\n" (take 200 (show e)) ((t1 - t0) * 1000)
    Right (made, withheld, logNote) ->
      printf "[CRASHBUNDLE] done bundles=%d withheld=%d log=%s ms=%.1f\n" made withheld logNote ((t1 - t0) * 1000)
{-# INLINE runCrashBundler #-}

bundleAll :: BundlerEnv -> IO (Int, Int, String)
bundleAll env = do
  let root = beBundleRoot env
      stampF = root </> "last_bundled.txt"
      runLogF = root </> "run_log.txt"
  createDirectoryIfMissing True root
  -- previous run's log path, then record this run's. UTF-8 both ways: the path can hold any letter (the user's
  -- folder name), and writeFile would use the console code page. Lenient: a file an older build wrote in that page
  -- reads as a path that does not exist (one bundle without a log), never as a throw.
  prevLog <- fmap (T.unpack . TE.decodeUtf8With lenientDecode . BS8.pack) <$> readMaybeFile runLogF
  BS.writeFile runLogF (TE.encodeUtf8 (T.pack (fromMaybe "" (beCurLog env))))
  stamp <- maybe 0 (fromMaybe 0 . readDouble) <$> readMaybeFile stampF
  haveDir <- doesDirectoryExist (beDumpDir env)
  names <- if haveDir then listDirectory (beDumpDir env) else pure []
  let dumps0 = [ beDumpDir env </> n | n <- names, "opengirl_" `isPrefixOf` n, ".dmp" `isSuffixOf` n ]
  stamped <- forM dumps0 $ \p -> do m <- getModificationTime p; pure (p, m)
  let runT = realToFrac (utcTimeToPOSIXSeconds (beRunStart env)) :: Double
      fresh = take (beKeep env) $ sortBy (comparing (Down . snd))
                [ (p, s) | (p, m) <- stamped, let s = realToFrac (utcTimeToPOSIXSeconds m) :: Double
                         , s > stamp, s < runT ]
  logTail <- prevLogTail env (fmap trim prevLog)
  results <- forM fresh $ \(p, _) -> bundleOne env p logTail
  unless (null fresh) $ writeFile stampF (show (maximum (map snd fresh)))
  pruneBundles root (beKeep env)
  pure (length (filter id results), length (filter not results), either id (const "tail") logTail)
  where
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
    readDouble s = case reads s of [(d, _)] -> Just (d :: Double); _ -> Nothing

-- | crash_state.txt as the previous run left it, read at startup before this run reopens it. Nothing if absent or
-- unreadable; never throws.
readStateSnapshot :: FilePath -> IO (Maybe String)
readStateSnapshot p = do
  r <- try (readMaybeFile p)
  pure (case r of
          Left (_ :: SomeException) -> Nothing
          Right v -> v)

readMaybeFile :: FilePath -> IO (Maybe String)
readMaybeFile p = do
  ok <- doesFileExist p
  if not ok then pure Nothing else do
    b <- BS.readFile p
    pure (Just (BS8.unpack b))

-- | Left = why there is no log tail; Right = scrubbed lines.
prevLogTail :: BundlerEnv -> Maybe FilePath -> IO (Either String [String])
prevLogTail env mprev = case mprev of
  Nothing -> pure (Left "none:no-previous-run-record")
  Just "" -> pure (Left "none:previous-run-stdout-not-a-file")
  Just p
    | Just p == beCurLog env -> pure (Left "none:overwritten-by-this-launch(same-file)")
    | otherwise -> do
        ok <- doesFileExist p
        if not ok then pure (Left "none:previous-log-gone") else do
          sz <- withBinaryFile p ReadMode hFileSize
          let take' = min sz (512 * 1024)
          b <- withBinaryFile p ReadMode $ \h -> do hSeek h AbsoluteSeek (sz - take'); BS.hGet h (fromIntegral take')
          let ls = map (filter (/= '\r') . BS8.unpack) (BS8.lines b)
          pure (Right (scrubLogLines (beLogLines env) (if sz > take' then drop 1 ls else ls)))  -- a cut first line goes

-- | True = a dump went in, False = withheld.
bundleOne :: BundlerEnv -> FilePath -> Either String [String] -> IO Bool
bundleOne env dumpPath logTail = do
  let base = dropExtension (takeFileName dumpPath)
      dir  = beBundleRoot env </> safeName (beBuildId env ++ "_" ++ base)
  createDirectoryIfMissing True dir
  (sz, mflags) <- readHeaderFlags dumpPath
  verdict <-
    if sz > beMaxDumpBytes env then pure (DumpWithheld ("too large for a stacks dump: " ++ show sz ++ " bytes"))
    else if maybe False (`testBit` 1) mflags then pure (DumpWithheld "full-memory dump (header flag): never bundled")
    else do b <- BS.readFile dumpPath; evaluate (redactMinidump b)
  dumpNote <- case verdict of
    DumpWithheld why -> pure ["dump=withheld reason=" ++ why]
    DumpRedacted out notes -> do BS.writeFile (dir </> "dump.dmp") out
                                 pure (("dump=redacted bytes=" ++ show (BS.length out)) : notes)
  logNote <- case logTail of
    Left why -> pure ["log=" ++ why]
    Right ls -> do
      -- BS8.pack gives the log's own bytes back (prevLogTail made one Char per byte). writeFile encoded those Chars in
      -- the console code page and threw: the watchdog's own lines hold an em dash (E2 80 94), one with EVERY dump.
      BS.writeFile (dir </> "log_tail.txt") (BS8.pack (unlines ls))
      pure ["log=tail lines=" ++ show (length ls)]
  let st = beStateSnapshot env
  stNote <- case st >>= scrubState of
    Nothing -> pure ["state=none"]
    Just s  -> do writeFile (dir </> "crash_state.txt") (s ++ "\n"); pure ["state=included"]
  writeFile (dir </> "build_id.txt") (beBuildId env ++ "\n")
  writeFile (dir </> "manifest.txt") $ unlines $
    [ "bundle=" ++ takeFileName dir, "build=" ++ beBuildId env, "source=" ++ takeFileName dumpPath ]
    ++ dumpNote ++ logNote ++ stNote
    ++ [ case crashUploadTarget Endpoints.crashUploadUrl of
           KeepLocal -> "upload=none (source build: stays on this PC)"
           UploadTo _ -> "upload=stub (server half not built)" ]
  _ <- uploadBundle dir
  pure (case verdict of DumpRedacted{} -> True; _ -> False)
  where
    -- crash_state.txt is one padded line; it gets the same token scrub as a kept log line
    scrubState s = case filter (not . all isSpace) (lines s) of
      (l : _) -> scrubLine ("[CRASHMAP] " ++ l)
      []      -> Nothing

-- | Keep the newest @keep@ bundle dirs (only dirs holding a manifest.txt are ever considered).
pruneBundles :: FilePath -> Int -> IO ()
pruneBundles root keep = do
  names <- listDirectory root
  dirs <- fmap catMaybes $ forM names $ \n -> do
    let d = root </> n
    isD <- doesDirectoryExist d
    hasM <- if isD then doesFileExist (d </> "manifest.txt") else pure False
    if hasM then do m <- getModificationTime (d </> "manifest.txt"); pure (Just (d, m)) else pure Nothing
  forM_ (drop keep (sortBy (comparing (Down . snd)) dirs)) $ \(d, _) -> removeDirectoryRecursive d

