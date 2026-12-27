{-# LANGUAGE ScopedTypeVariables #-}
-- | crashbundle-selftest - BETA row 6 scrub proof (lane-DEVTOOLS 2026-12-03, Envy GLANCE conditions (a)-(d)).
-- Builds fixtures with planted canaries, runs the real bundler (Viewer.CrashBundle.runCrashBundler) on them, then
-- searches EVERY bundle file for every canary in UTF-8 and UTF-16LE. PASS = zero hits + positive controls.
-- NEG = an identity bundle (the raw inputs copied as they are) must show EVERY canary, and the run rule with an
-- unreachable threshold must leave the stack canaries in place. Run it from an empty scratch dir (it writes ./cbst).
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM, forM_, unless, when)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef
import Data.List (intercalate, isInfixOf, isPrefixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime, addUTCTime)
import Data.Word (Word16, Word32, Word64)
import GHC.IO.Encoding (setLocaleEncoding)
import System.Directory
import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode(..))
import System.FilePath ((</>), takeFileName)
import System.IO (hSetEncoding, mkTextEncoding, stdout, utf8)
import Viewer.CrashBundle
import Viewer.UITypes (UIEvent(..))

w16 :: Word16 -> BS.ByteString
w16 v = BS.pack [fromIntegral v, fromIntegral (v `shiftR` 8)]
w32 :: Word32 -> BS.ByteString
w32 v = BS.pack [fromIntegral (v `shiftR` (8 * i)) .&. 0xff | i <- [0 .. 3]]
w64 :: Word64 -> BS.ByteString
w64 v = BS.pack [fromIntegral ((v `shiftR` (8 * i)) .&. 0xff) | i <- [0 .. 7]]
u8, u16 :: String -> BS.ByteString
u8  = TE.encodeUtf8 . T.pack
u16 = TE.encodeUtf16LE . T.pack
mdString :: String -> BS.ByteString
mdString s = let b = u16 s in BS.concat [w32 (fromIntegral (BS.length b)), b, w16 0]

place :: Int -> [(Int, BS.ByteString)] -> BS.ByteString
place n = foldl (\acc (o, b) -> BS.concat [BS.take o acc, b, BS.drop (o + BS.length b) acc]) (BS.replicate n 0)

-- the planted canaries (every one must be absent from every bundle file, in both encodings)
canaries :: [String]
canaries =
  [ "ZQMODDIRX", "ZQPDBDIRX", "ZQCHATSTACKX", "ZQIMU16X", "Qz7#k", "Wv9$m", "ZQREGPWX", "ZQXMMDATAX", "ZQPASSMEMX"
  , "ZQHANDLEX", "ZQUSERSTRX", "ZQTZX", "ZQORPHANX", "ZQFULLX", "\1055\1088\1080\1074\1077\1090"
  , "ZQFLEETX", "ZQCHATLOGX", "ZQIMLOGX", "ZQPWLOGX", "ZQUSERX", "ZQPW2X", "1b2c3d4e-0000-4abc-8def-0123456789ab"
  , "1b2c3d4e-1111-4abc-8def-0123456789ab", "ZQSTATEDIRX", cyrU16, cjkU16 ]

-- Envy 20:3x: non-Latin UTF-16LE canaries on the stack (Cyrillic + CJK), must be gone
cyrU16, cjkU16 :: String
cyrU16 = "\1055\1072\1088\1086\1083\1100"
cjkU16 = "\23494\30721\32842\22825\35760\24405"

-- module [0x7FF6C0000000, +0x100000); thread stack [0xE00000F000, +0x100)
retAddr, rcxVal, ripVal, memPtr, stkPtr, rspVal :: Word64
retAddr = 0x00007FF6C0001234
rcxVal  = 0x00007FF6C0009999
ripVal  = 0x00007FF6C0005678
memPtr  = 0x00007FF6C000AAAA
stkPtr  = 0x000000E00000F0C0
rspVal  = 0x000000E00000F010

-- x64 CONTEXT; the XMM canary sits at 0x1A0 = Xmm0 (FltSave 0x100 + 0xA0)
ctxBytes :: BS.ByteString
ctxBytes = place 0x4D0
  [ (0x30, w32 0x0010001F), (0x34, w32 0x1F80), (0x38, BS.concat (map w16 [0x33, 0x2B, 0x2B, 0x53, 0x2B, 0x2B]))
  , (0x44, w32 0x246), (0x78, BS8.pack "ZQREGPWX"), (0x80, w64 rcxVal), (0x98, w64 rspVal), (0xF8, w64 ripVal)
  , (0x1A0, BS8.pack "ZQXMMDATAX123456") ]

stackBytes :: BS.ByteString
stackBytes = place 256
  [ (0, w64 retAddr), (8, w64 (retAddr + 12)), (16, BS8.pack "chat ZQCHATSTACKX hello"), (48, u16 "ZQIMU16X")
  , (80, BS8.pack "Qz7#k"), (96, u16 "Wv9$m"), (112, u8 "\1055\1088\1080\1074\1077\1090")
  , (136, u16 cyrU16), (160, BS8.pack "Zq3"), (176, w64 0x41), (192, u16 cjkU16), (208, w64 stkPtr) ]

-- a minidump with the public MINIDUMP_* layouts; flags bit 1 = MiniDumpWithFullMemory
mkDump :: Word64 -> BS.ByteString
mkDump flags = place 3072 $
  [ (0, BS.concat [w32 0x504d444d, w32 0xA793, w32 8, w32 32, w32 0, w32 0, w64 flags]) ]
  ++ zipWith (\i (t, s, r) -> (32 + 12 * i, BS.concat [w32 t, w32 s, w32 r])) [0 ..]
       [ (4, 112, 128), (3, 52, 512), (5, 20, 2304), (12, 64, 2560), (0x10000, 32, 2688), (15, 78, 2752)
       , (7, 56, 2880), (0, 0, 0) ]
  ++ [ (128, BS.concat [w32 1, w64 0x00007FF6C0000000, w32 0x100000, w32 0, w32 0x5F000000, w32 256
                       , BS.replicate 52 0, w32 56, w32 384, w32 0, w32 0, w64 0, w64 0])
     , (256, mdString "C:\\Users\\ZQMODDIRX\\opengirl.exe")
     , (384, BS.concat [BS8.pack "RSDS", BS.replicate 16 0x11, w32 1, BS8.pack "C:\\ZQPDBDIRX\\build\\opengirl.pdb", w16 0])
     , (512, BS.concat [w32 1, w32 7, w32 0, w32 0x20, w32 0, w64 0x000000E000001000, w64 0x000000E00000F000
                       , w32 256, w32 640, w32 0x4D0, w32 1024])
     , (640, stackBytes), (1024, ctxBytes)
     , (2304, BS.concat [w32 1, w64 0x000000E000020000, w32 128, w32 2368])
     , (2368, place 128 [(0, BS8.pack "password=ZQPASSMEMX"), (64, w64 memPtr)])
     , (2560, place 64 [(16, u16 "ZQHANDLEX")])
     , (2688, BS8.pack "ZQUSERSTRX user stream")
     , (2752, BS.concat [w32 78, w32 3, w32 4242, w32 0x6750A1B3, w32 10, w32 2, u16 "Eastern Standard Time ZQTZX"])
     , (2880, place 56 [(0, w16 9), (8, w32 10), (12, w32 0), (16, w32 19041)])
     , (3000, BS8.pack (if flags .&. 2 /= 0 then "ZQORPHANX ZQFULLX" else "ZQORPHANX")) ]

logText :: String
logText = unlines
  [ "[HANGWD] watchdog armed tick=5 dir=C:\\LocalDir\\pins\\ZQFLEETX\\logs\\x.txt"
  , "[CHAT] Bob: ZQCHATLOGX hi"
  , "[IM] from Alice: ZQIMLOGX"
  , "[LOGIN] password=ZQPWLOGX"
  , "[TERMDUMP] wrote C:\\Users\\ZQUSERX\\AppData\\opengirl_1_crash.dmp"
  , "[HANGWD] note pwd=ZQPW2X"
  , "[LOGQ] cap https://sim.example:12043/cap/1b2c3d4e-0000-4abc-8def-0123456789ab"
  , "[VRAM-GOV] agent 1b2c3d4e-1111-4abc-8def-0123456789ab budget=512"
    -- the engine's REAL lines (hang_watchdog.cpp:768 at every start, :477 with every dump): UTF-8 with an em dash
  , "[HANGWD] armed \8212 threshold=30s, arming after 300 frames, dump=on"
  , "[TERMDUMP] writing small dump -> C:\\Users\\ZQUSERX\\logs\\opengirl_1_terminate.dmp (flags=0x21804, ws=3.1GB) \8212 seconds, not minutes" ]

stateText :: String
stateText = "phase=7 frame=1234 last=C:\\ZQSTATEDIRX\\x.bin"

showWalk :: Maybe [(Word32, [Word64])] -> String
showWalk Nothing = "none"
showWalk (Just ts) = "threads=" ++ show (length ts) ++ " modPtrs=" ++ show (sum (map (length . snd) ts))
                     ++ " per-thread=" ++ intercalate "," [ show tid ++ ":" ++ show (length vs) | (tid, vs) <- ts ]

hits :: BS.ByteString -> String -> Int
hits hay c = length (filter (`BS.isInfixOf` hay) [u8 c, u16 c])

listFilesRec :: FilePath -> IO [FilePath]
listFilesRec d = do
  ns <- listDirectory d
  fmap concat $ forM ns $ \n -> do
    let p = d </> n
    isD <- doesDirectoryExist p
    if isD then listFilesRec p else pure [p]

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  -- A user's console is an OEM page (437 / 850 / 852 / 866); a build box's may be UTF-8 or none. Pin one.
  mkTextEncoding "CP437" >>= setLocaleEncoding
  hSetEncoding stdout utf8   -- as the viewer does (OpenGirl.hs:3466): the bundler's error line prints a path
  failsRef <- newIORef (0 :: Int)
  let check name ok detail = do
        putStrLn ((if ok then "PASS " else "FAIL ") ++ name ++ (if ok then "" else "  " ++ detail))
        unless ok (modifyIORef' failsRef (+ 1))
      root = "cbst"
      dumps = root </> "dumps"
      out = root </> "crash_bundles"
      neg = root </> "neg_identity"
  ex <- doesDirectoryExist root
  when ex (removeDirectoryRecursive root)
  mapM_ (createDirectoryIfMissing True) [dumps, out, neg]
  let stacksDump = mkDump 0x1804
      fullDump = mkDump 0x1806
  BS.writeFile (dumps </> "opengirl_100_crash.dmp") stacksDump
  BS.writeFile (dumps </> "opengirl_101_hang.dmp") fullDump
  BS.writeFile (root </> "prev_run.log") (u8 logText)
  writeFile (out </> "run_log.txt") (root </> "prev_run.log")
  now <- getCurrentTime
  let env = (defaultBundlerEnv dumps "selftest-build" (addUTCTime 3600 now) (Just (root </> "this_run.log")) (Just stateText))
              { beBundleRoot = out }
  runCrashBundler env

  -- NON-ASCII USER FOLDER: launch 1 records its log's path (run_log.txt), launch 2 must find that log again. One
  -- name the console page can hold (e acute), one it cannot (Cyrillic).
  forM_ [("e-acute", "Jos\233"), ("cyrillic", "\1048\1074\1072\1085")] $ \(tag, folder) -> do
    let uRoot = root </> "uni" </> folder
        uLogs = uRoot </> "logs"
        uEnv n = env { beDumpDir = uLogs, beBundleRoot = uRoot </> "crash_bundles"
                     , beCurLog = Just (uLogs </> ("opengirl_run" ++ show (n :: Int) ++ ".log")) }
        uMan = uRoot </> "crash_bundles" </> "selftest-build_opengirl_300_hang" </> "manifest.txt"
    createDirectoryIfMissing True uLogs
    BS.writeFile (uLogs </> "opengirl_run1.log") (BS8.pack "[HANGWD] an ascii line\n")
    runCrashBundler (uEnv 1)
    BS.writeFile (uLogs </> "opengirl_300_hang.dmp") stacksDump
    runCrashBundler (uEnv 2)
    uEx <- doesFileExist uMan
    um <- if uEx then BS.readFile uMan else pure (BS8.pack "(no manifest.txt)")
    check ("user folder " ++ tag ++ ": the next launch finds this launch's log") (BS8.pack "log=tail lines=1" `BS.isInfixOf` um) (show um)

  -- PASS: zero canary bytes anywhere in the bundles
  files <- listFilesRec out
  allBytes <- mapM BS.readFile files
  forM_ canaries $ \c -> do
    let n = sum (map (`hits` c) allBytes)
    check ("absent " ++ show c) (n == 0) (show n ++ " hit(s)")

  -- positive controls
  let sDir = out </> "selftest-build_opengirl_100_crash"
      fDir = out </> "selftest-build_opengirl_101_hang"
  forM_ [sDir, fDir] $ \d -> do
    whole <- and <$> mapM (doesFileExist . (d </>)) ["manifest.txt", "build_id.txt", "log_tail.txt", ".pending"]
    check ("bundle complete " ++ takeFileName d) whole "manifest.txt / build_id.txt / log_tail.txt / .pending: not all there"
  sd <- BS.readFile (sDir </> "dump.dmp")
  check "stacks dump same length" (BS.length sd == BS.length stacksDump) (show (BS.length sd))
  check "signature kept" (BS.take 4 sd == BS8.pack "MDMP") ""
  check "return address survives" (w64 retAddr `BS.isInfixOf` sd) ""
  check "rip + rcx survive" (w64 ripVal `BS.isInfixOf` sd && w64 rcxVal `BS.isInfixOf` sd) ""
  check "context [0x30,0x78) kept verbatim" (BS.take 0x48 (BS.drop (1024 + 0x30) sd) == BS.take 0x48 (BS.drop 0x30 ctxBytes)) ""
  check "memory pointer survives" (w64 memPtr `BS.isInfixOf` sd) ""
  check "stack pointer value on the stack survives" (BS.take 8 (BS.drop (640 + 208) sd) == w64 stkPtr) ""
  check "rsp survives in the context" (BS.take 8 (BS.drop (1024 + 0x98) sd) == w64 rspVal) ""
  check "non-pointer qword zeroed (stack 0x41, short text 'Zq3')"
        (BS.take 8 (BS.drop (640 + 176) sd) == BS.replicate 8 0 && BS.take 8 (BS.drop (640 + 160) sd) == BS.replicate 8 0) ""
  check "context FP/vector state [0x100,end) all zero" (BS.all (== 0) (BS.take (0x4D0 - 0x100) (BS.drop (1024 + 0x100) sd))) ""
  check "module basename survives" (u16 "opengirl.exe" `BS.isInfixOf` sd) ""
  check "pdb basename + guid survive" (BS8.pack "opengirl.pdb" `BS.isInfixOf` sd && BS.replicate 16 0x11 `BS.isInfixOf` sd) ""
  -- WALK PROOF (Envy 20:3x): per thread, the ordered module-pointing stack qwords are identical before and after
  let walkS = stackModulePointers stacksDump
      walkR = stackModulePointers sd
  check "WALK synthetic: module-pointing stack qwords identical before/after (2 planted)"
        (walkS == walkR && fmap (sum . map (length . snd)) walkS == Just 2) (show (walkS, walkR))
  putStrLn ("WALK synthetic " ++ showWalk walkS)
  sm <- readFile (sDir </> "manifest.txt")
  check "manifest names dropped handle stream" ("dropped stream type=12" `isInfixOf` sm) sm
  check "manifest names dropped user stream" ("dropped stream type=65536" `isInfixOf` sm) sm
  check "manifest log line" ("log=tail lines=" `isInfixOf` sm) sm
  fEx <- doesFileExist (fDir </> "dump.dmp")
  fm <- readFile (fDir </> "manifest.txt")
  check "full-memory dump withheld" (not fEx && "dump=withheld" `isInfixOf` fm) fm
  lt <- readFile (sDir </> "log_tail.txt")
  let ltl = lines lt
  check "allow-listed line kept" (any ("[HANGWD] watchdog armed tick=5" `isPrefixOf`) ltl) lt
  check "path cut to basename" (any ("<path>opengirl_1_crash.dmp" `isInfixOf`) ltl) lt
  check "uuid replaced" (any ("<uuid>" `isInfixOf`) ltl) lt
  check "only 6 lines survive" (length ltl == 6) (show (length ltl))
  ltB <- BS.readFile (sDir </> "log_tail.txt")
  check "em dash lines keep the log's own UTF-8 bytes"
        (u8 "[HANGWD] armed \8212 threshold=30s" `BS.isInfixOf` ltB && u8 "ws=3.1GB) \8212 seconds, not minutes" `BS.isInfixOf` ltB) (show ltB)
  st <- readFile (sDir </> "crash_state.txt")
  check "state kept, path cut" ("phase=7 frame=1234" `isInfixOf` st && "<path>x.bin" `isInfixOf` st) st
  pend <- doesFileExist (sDir </> ".pending")
  bid <- readFile (sDir </> "build_id.txt")
  check "upload stub marks pending + build id" (pend && bid == "selftest-build\n") bid
  -- a second run bundles nothing new (stamp)
  nBefore <- length <$> listDirectory out
  runCrashBundler env
  nAfter <- length <$> listDirectory out
  check "second run adds no bundle" (nBefore == nAfter) (show (nBefore, nAfter))

  -- NEG-A: an identity bundle of the same inputs must show EVERY canary
  BS.writeFile (neg </> "dump_stacks.dmp") stacksDump
  BS.writeFile (neg </> "dump_full.dmp") fullDump
  BS.writeFile (neg </> "log.txt") (u8 logText)
  BS.writeFile (neg </> "state.txt") (u8 stateText)
  negFiles <- listFilesRec neg
  negBytes <- mapM BS.readFile negFiles
  forM_ canaries $ \c -> do
    let n = sum (map (`hits` c) negBytes)
    check ("NEG-A identity shows " ++ show c) (n >= 1) "0 hits: the canary is not planted where a bundle would carry it"
  -- NEG-B: the walk proof discriminates: one return address zeroed in the redacted stack -> the lists differ
  let sdMut = BS.concat [BS.take 640 sd, BS.replicate 8 0, BS.drop 648 sd]
  check "NEG-B walk proof sees one zeroed return address" (stackModulePointers sdMut /= walkS) ""
  -- NEG-C: a non-allow-listed line is dropped, the same text under an allowed tag is kept
  check "NEG-C tag allow-list decides" (scrubLine "[CHAT] x" == Nothing && scrubLine "[HANGWD] x" == Just "[HANGWD] x") ""
  -- ENV override OPENGIRL_CRASH_CONSENT (Envy 12-03): allowed / declined parse; unset = the product path
  check "ENV allowed -> allowed" (parseConsentEnv (Just "allowed") == Just True) ""
  check "ENV declined (whitespace + CR trimmed) -> declined" (parseConsentEnv (Just " declined\r") == Just False) ""
  check "ENV unset -> product path" (parseConsentEnv Nothing == Nothing) ""
  -- NEG-D: a junk value is the same as unset (the saved answer decides, the window can still show)
  forM_ ["", "unasked", "yes", "1", "ALLOWED", "allow", "declined please"] $ \j ->
    check ("NEG-D junk " ++ show j ++ " -> unset") (parseConsentEnv (Just j) == Nothing) ""
  -- CONSENT CLICKS (Envy 12-03): the rule the window's buttons and the Preferences checkbox go through
  check "CLICK ids are 19760 / 19761 / 19762" ((consentIdAllow, consentIdDecline, consentIdPref) == (19760, 19761, 19762)) ""
  check "CLICK Allow 19760 -> allow" (consentDecisionB [ButtonClicked consentIdAllow] == Just True) ""
  check "CLICK Decline 19761 -> decline" (consentDecisionB [ButtonClicked consentIdDecline] == Just False) ""
  check "CLICK Pref 19762 on -> allow" (consentDecisionB [CheckboxToggled consentIdPref True] == Just True) ""
  check "CLICK Pref 19762 off -> decline" (consentDecisionB [CheckboxToggled consentIdPref False] == Just False) ""
  check "CLICK last decision wins" (consentDecisionB [ButtonClicked consentIdAllow, ButtonClicked consentIdDecline] == Just False
                                    && consentDecisionB [CheckboxToggled consentIdPref False, ButtonClicked consentIdAllow] == Just True) ""
  -- NEG-E: other ids and the wrong event kind for an id decide nothing, and cannot undo an earlier decision
  check "NEG-E other ids / wrong kind -> no decision"
        (consentDecisionB [ButtonClicked 19759, ButtonClicked 19763, ButtonClicked consentIdPref,
                           CheckboxToggled consentIdAllow True, CheckboxToggled consentIdDecline False, CheckboxToggled 19763 True] == Nothing
         && consentDecisionB [] == Nothing) ""
  check "NEG-E an unrelated later event keeps the decision" (consentDecisionB [ButtonClicked consentIdDecline, ButtonClicked 19763] == Just False) ""

  -- WALK PROOF on ONE REAL stacks dump from the crash archive (--real <path>)
  args <- getArgs
  case args of
    ["--real", p] -> do
      raw <- BS.readFile p
      case redactMinidump raw of
        DumpWithheld why -> check ("WALK real " ++ takeFileName p) False ("withheld: " ++ why)
        DumpRedacted red _ -> do
          let a = stackModulePointers raw
              b = stackModulePointers red
          check ("WALK real " ++ takeFileName p ++ ": module-pointing stack qwords identical before/after")
                (a == b && maybe False (any (not . null . snd)) a) (showWalk a ++ " vs " ++ showWalk b)
          putStrLn ("WALK real " ++ showWalk a)
          putStrLn ("WALK real bytes=" ++ show (BS.length raw) ++ " nonzero raw=" ++ show (BS.length raw - BS.count 0 raw)
                    ++ " redacted=" ++ show (BS.length red - BS.count 0 red) ++ " same-length=" ++ show (BS.length red == BS.length raw))
    [] -> putStrLn "WALK real: not run (no --real <dump>)"
    _  -> check "usage: crashbundle-selftest [--real <dump>]" False (show args)

  fails <- readIORef failsRef
  putStrLn ("RESULT " ++ (if fails == 0 then "PASS" else "FAIL fails=" ++ show fails))
  exitWith (if fails == 0 then ExitSuccess else ExitFailure 1)
