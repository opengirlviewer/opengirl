-- | replay-seal-selftest -- [SEAL] item 3 (lane-GUI 2026-12-19): the REPLAY side of SEAL_SPEC r2 section 8,
-- through the real code, not a model of it.
--
--   * Viewer.NetworkReplay: hand-built NRPCAP files (32 B header with the seal byte, HTTP_REQ + HTTP_RESP
--     records) loaded by initReplayFromArgs and served by lookupReplayHttpResponse (the one choke point),
--     with this Windows user's key in a TEMP LOCALAPPDATA (DPAPI, as the viewer does it): no key, own key,
--     foreign key (fp); under the own key a flipped byte / other reqId / other status / short body / another
--     key's body (tag); a marker in an unsealed capture (malformed, counted as tag); a bundle-only capture.
--   * Viewer.ReplayAssets.lookupBundleAssetIn on a temp bundle: a .bgs opens, a clear bundle ignores it, a
--     .bgs renamed to another uuid / ext is absent, no key / foreign key absent, the clear-name fallback and
--     the bake.j2c ext chain still serve.
--   * W: lane-SUITE's storeBundleAsset (writer key set) -> bundleHas + lookupBundleAssetIn: the writer's ext
--     and the reader's AAD agree.
--   * [REPLAY-SEAL] counters move by EXACT deltas; the end-of-run line names the other-PC case.
--   * r3 (2026-12-19, the disk leak + DEVTOOLS L1-L3): V the engine disk caches switched off through
--     the C runtime (control 1 -> 0 after a sealed load, read with the engine's getenv), and (V3-V5, G5
--     hudcache, Envy 12-19 01:3x) OPENGIRL_HUDCACHE through the process env the same way; L1 header bits
--     2-7 refuse the key; L2 a .bgs opening to empty = tag; L3 a no-key bundle store writes the clear
--     file before the first sealed load and nothing after; G the new-file sweep (files only, new OR
--     written, never through a junction, a root junction not swept; a box that cannot make a
--     directory link prints "SKIP G0" and skips G5 (G3's junction half is then vacuous), so a pin's BoxName run must show
--     "ok   G0" AND the G5 line: "SKIP G0" on BoxName = FAIL; the NEG targets no link check, so a SKIP box's NEG reads
--     the same); M the crash marker swept by
--     the next launch; O / A / D (DEVTOOLS r3 M1) the marker's owner test: a marker of a RUNNING
--     sealed replay is never swept, a dead owner's (exited, or its PID now another process) is.
--     R / H (DEVTOOLS LOW-1 on 638193d0e, Envy 12-19): the two refuse arms a run never reaches (a
--     read-back mismatch; a HUD-cache flag read before the env was set), through the same pure functions.
--
-- INVARIANT I1: no served body is ever its stored (sealed) bytes.
-- NEG: --neg-wrong-result serves every absent sealed body as stored (what the replay did before the unseal):
-- I1 must FAIL (rc 1); so must G2 / M2 (under NEG the sweep counts but deletes nothing, i.e. no guard),
-- and A1 / D1 (under NEG the owner test is inverted: a live owner is swept, the r3 behaviour, and a
-- dead one is not), and R1 / H1 (under NEG no read-back refusal and no HUD-cache witness).
-- The real user key is never touched: the run refuses unless the key path is under the temp dir. No
-- network, no engine (its one import is stubbed, never called). ~2 s. Exit 0 = PASS.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, try)
import Control.Monad (forM, forM_, void, when)
import Data.Bits (xor)
import Data.Char (toUpper)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Maybe (isNothing)
import Data.Word (Word8, Word16, Word32)
import System.Directory (createDirectory, createDirectoryIfMissing, createDirectoryLink, doesDirectoryExist, doesFileExist, getTemporaryDirectory,
                         removeDirectoryRecursive, removeFile)
import System.Environment (getArgs, lookupEnv, setEnv)
import System.Exit (ExitCode(..), exitWith)
import System.IO.Error (isAlreadyExistsError)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)
import System.Process (createProcess, getPid, proc, readCreateProcessWithExitCode, shell, waitForProcess)

import qualified Viewer.CaptureSeal as CS
import qualified Viewer.NetworkReplay as NR
import qualified Viewer.ReplaySealGuard as RSG
import Viewer.ReplayAssets (AssetClass(..))
import qualified Viewer.ReplayAssets as RA

-- ============================================================
-- Fixtures
-- ============================================================

-- | One HTTP exchange of a hand-built capture: url, reqId, status, ctype and body AS STORED.
data Ex = Ex { exUrl :: String, exRid :: Word32, exSt :: Word16, exCt :: BS.ByteString, exBody :: BS.ByteString }

-- | NRPCAP v1: magic, version 1, startNs, circuit flags, privacy (24), seal flags (25), fp (26-29), 0 0;
-- then per exchange an HTTP_REQ (0x02) and its HTTP_RESP (0x03), framed as Viewer.NetworkReplay parses them.
captureBytes :: Word8 -> BS.ByteString -> [Ex] -> BS.ByteString
captureBytes flags fp exs = BL.toStrict . B.toLazyByteString $
     B.byteString (BSC.pack "NRPCAP\0\0") <> B.word32LE 1 <> B.word64LE 0 <> B.word32LE 0
  <> B.word8 0 <> B.word8 flags <> B.byteString (BS.take 4 (fp <> BS.replicate 4 0)) <> B.word16LE 0
  <> mconcat (zipWith one [1, 3 ..] exs)
  where
    one sq ex =
      let u = BSC.pack (exUrl ex)
          ct = exCt ex
      in    B.word8 0x02 <> B.word32LE sq <> B.word64LE 0 <> B.word16LE (fromIntegral (7 + BS.length u))
         <> B.word8 0 <> B.word32LE (exRid ex) <> B.word16LE (fromIntegral (BS.length u)) <> B.byteString u
         <> B.word32LE 0
         <> B.word8 0x03 <> B.word32LE (sq + 1) <> B.word64LE 0 <> B.word16LE (fromIntegral (8 + BS.length ct))
         <> B.word16LE (exSt ex) <> B.word32LE (exRid ex) <> B.word16LE (fromIntegral (BS.length ct))
         <> B.byteString ct
         <> B.word32LE (fromIntegral (BS.length (exBody ex))) <> B.byteString (exBody ex)

flipAt :: Int -> BS.ByteString -> BS.ByteString
flipAt i bs = BS.concat [BS.take i bs, BS.singleton (BS.index bs i `xor` 0x80), BS.drop (i + 1) bs]

nonce :: BS.ByteString
nonce = BS.pack [0 .. 11]

j2c, sct, llsd :: BS.ByteString
j2c = BSC.pack "image/x-j2c"
sct = CS.markSealedCtype j2c
llsd = BSC.pack "application/llsd+xml"

url :: String -> String
url n = "https://asset.test/" ++ n

uu7, uu8, uu9 :: String
uu7 = "55555555-6666-7777-8888-999999999999"
uu8 = "66666666-7777-8888-9999-aaaaaaaaaaaa"
uu9 = "77777777-8888-9999-aaaa-bbbbbbbbbbbb"

uu1, uu2, uu3, uu4, uu5, uu6 :: String
uu1 = "01234567-89ab-cdef-0123-456789abcdef"
uu2 = "fedcba98-7654-3210-fedc-ba9876543210"
uu3 = "11111111-2222-3333-4444-555555555555"
uu4 = "22222222-3333-4444-5555-666666666666"
uu5 = "33333333-4444-5555-6666-777777777777"
uu6 = "44444444-5555-6666-7777-888888888888"

-- | What the replay reports about its seal state while loaded: bodies, bundle, key, replayIsSealed.
data SealSeen = SealSeen Bool Bool (Either CS.SealErr ()) Bool
  deriving (Eq, Show)

type Served = Maybe (Word16, BS.ByteString, BS.ByteString)

-- | Write the capture, load it through the real loader, serve each url once, close.
replayServe :: FilePath -> BS.ByteString -> [String] -> IO (Maybe (SealSeen, [Served]))
replayServe path bytes urls = do
  BS.writeFile path bytes
  ok <- NR.initReplayFromArgs ["--replay-mode", "--replay-capture", path]
  if not ok then pure Nothing else do
    rs <- NR.getReplaySeal
    sealed <- NR.replayIsSealed
    served <- mapM NR.lookupReplayHttpResponse urls
    NR.closeReplaySingleton
    pure (Just (SealSeen (NR.rsealBodies rs) (NR.rsealBundle rs) (fmap (const ()) (NR.rsealKey rs)) sealed, served))

type Cnt = (Int, Int, Int, Int, Int)   -- sealed opened nokey fp tag

zero :: Cnt
zero = (0, 0, 0, 0, 0)

-- | Run an action; the [REPLAY-SEAL] counter delta it caused.
delta :: IO a -> IO (a, Cnt)
delta act = do
  (s0, o0, n0, f0, t0) <- NR.replaySealCounts
  a <- act
  (s1, o1, n1, f1, t1) <- NR.replaySealCounts
  pure (a, (s1 - s0, o1 - o0, n1 - n0, f1 - f0, t1 - t0))

bodyOf :: Served -> Maybe BS.ByteString
bodyOf = fmap (\(_, _, b) -> b)

data T = T
  { tCheck :: String -> Bool -> IO ()
    -- | every result for a SEALED input goes through here (I1 reads them all); under NEG an absent
    -- result becomes the stored bytes, i.e. the replay before the unseal.
  , tServe :: String -> BS.ByteString -> Maybe BS.ByteString -> IO (Maybe BS.ByteString)
  , tTmp   :: FilePath
  }

-- ============================================================
-- Phases (order matters: E1 runs before this user has a key)
-- ============================================================

phaseNoKey :: T -> CS.SealKey -> IO ()
phaseNoKey t kA = do
  let pt = BSC.pack "E1 texture body: never served on a PC without the key"
      ex = Ex (url "e1") 7 200 sct (CS.sealHttpBodyWithNonce kA nonce 7 200 pt)
  (r, d) <- delta (replayServe (tTmp t </> "e1.nrpcap") (captureBytes CS.sealFlagBodies (CS.sealKeyFingerprint kA) [ex])
                               [exUrl ex])
  case r of
    Just (seen, [s]) -> do
      tCheck t "E1 header read: bodies=1 bundle=0 key=nokey, replayIsSealed" (seen == SealSeen True False (Left CS.SealNoKey) True)
      v <- tServe t "E1 nokey" (exBody ex) (bodyOf s)
      tCheck t "E1 no key: the body is absent" (isNothing v)
      tCheck t "E1 counters: sealed +1, nokey +1" (d == (1, 0, 1, 0, 0))
    _ -> tCheck t "E1 capture loads, one result" False
  keyNow <- doesFileExist CS.sealKeyPath
  tCheck t "E1 a replay never creates a key" (not keyNow)

phaseOwn :: T -> CS.SealKey -> CS.SealKey -> IO ()
phaseOwn t kOwn kA = do
  let good = CS.sealHttpBodyWithNonce kOwn nonce
      pA = BSC.pack "E2a texture plaintext"
      pB = BSC.pack "E2b partial-content plaintext"
      clearB = BSC.pack "<llsd><map /></llsd>"
      exA = Ex (url "e2a") 11 200 sct (good 11 200 pA)
      exB = Ex (url "e2b") 12 206 sct (good 12 206 pB)
      exC = Ex (url "e2c") 13 200 llsd clearB                                        -- clear: untouched
      exD = Ex (url "e2d") 14 200 sct (flipAt 20 (good 14 200 pA))                   -- flipped byte
      exE = Ex (url "e2e") 15 200 sct (good 99 200 pA)                               -- sealed for reqId 99
      exF = Ex (url "e2f") 16 200 sct (good 16 404 pA)                               -- sealed for status 404
      exG = Ex (url "e2g") 17 200 sct (BS.take 10 (good 17 200 pA))                  -- shorter than its framing
      exH = Ex (url "e2h") 18 200 sct (CS.sealHttpBodyWithNonce kA nonce 18 200 pA)  -- another key's body
      exI = Ex (url "e2i") 19 200 sct (good 19 200 BS.empty)                         -- empty plaintext
      exs = [exA, exB, exC, exD, exE, exF, exG, exH, exI]
  (r, d) <- delta (replayServe (tTmp t </> "e2.nrpcap") (captureBytes CS.sealFlagBodies (CS.sealKeyFingerprint kOwn) exs)
                               (map exUrl exs))
  case r of
    Just (seen, [sA, sB, sC, sD, sE, sF, sG, sH, sI]) -> do
      tCheck t "E2 header read: bodies=1 bundle=0 key=ok" (seen == SealSeen True False (Right ()) True)
      tCheck t "E2a opened: status 200, marker stripped, plaintext" (sA == Just (200, j2c, pA))
      tCheck t "E2b opened under its own status 206" (sB == Just (206, j2c, pB))
      tCheck t "E2c a clear body is served exactly as stored" (sC == Just (200, llsd, clearB))
      tCheck t "E2i an empty body opens to empty" (sI == Just (200, j2c, BS.empty))
      forM_ [("E2a", exA, sA), ("E2b", exB, sB), ("E2i", exI, sI)] $ \(n, ex, s) ->
        void (tServe t n (exBody ex) (bodyOf s))
      forM_ [ ("E2d flipped ciphertext byte", exD, sD), ("E2e sealed for another reqId", exE, sE)
            , ("E2f sealed for another status", exF, sF), ("E2g short body", exG, sG)
            , ("E2h another key's body under this fp", exH, sH) ] $ \(n, ex, s) -> do
        v <- tServe t n (exBody ex) (bodyOf s)
        tCheck t (n ++ ": absent") (isNothing v)
      tCheck t "E2 counters: sealed +8, opened +3, tag +5" (d == (8, 3, 0, 0, 5))
    _ -> tCheck t "E2 capture loads, one result per url" False

phaseFp :: T -> CS.SealKey -> IO ()
phaseFp t kA = do
  let ex = Ex (url "e3") 21 200 sct (CS.sealHttpBodyWithNonce kA nonce 21 200 (BSC.pack "E3 other-PC body"))
  (r, d) <- delta (replayServe (tTmp t </> "e3.nrpcap") (captureBytes CS.sealFlagBodies (CS.sealKeyFingerprint kA) [ex])
                               [exUrl ex])
  case r of
    Just (seen, [s]) -> do
      tCheck t "E3 another PC's capture: key=fp" (seen == SealSeen True False (Left CS.SealFp) True)
      v <- tServe t "E3 fp" (exBody ex) (bodyOf s)
      tCheck t "E3 fp: the body is absent" (isNothing v)
      tCheck t "E3 counters: sealed +1, fp +1" (d == (1, 0, 0, 1, 0))
    _ -> tCheck t "E3 capture loads, one result" False

phaseUnsealedHeader :: T -> CS.SealKey -> IO ()
phaseUnsealedHeader t kOwn = do
  let pt = BSC.pack "E4 marked body in a capture whose header says clear"
      exM = Ex (url "e4m") 31 200 sct (CS.sealHttpBodyWithNonce kOwn nonce 31 200 pt)
      exC = Ex (url "e4c") 32 200 llsd (BSC.pack "<llsd />")
  (r, d) <- delta (replayServe (tTmp t </> "e4.nrpcap") (captureBytes 0 BS.empty [exM, exC]) [exUrl exM, exUrl exC])
  case r of
    Just (seen, [sM, sC]) -> do
      tCheck t "E4 clear header: nothing sealed, key never loaded" (seen == SealSeen False False (Left CS.SealNoKey) False)
      v <- tServe t "E4 marker under a clear header" (exBody exM) (bodyOf sM)
      tCheck t "E4 a marked body under a clear header is absent (malformed)" (isNothing v)
      tCheck t "E4 the clear body is served as stored" (sC == Just (200, llsd, exBody exC))
      tCheck t "E4 counters: sealed +1, tag +1" (d == (1, 0, 0, 0, 1))
    _ -> tCheck t "E4 capture loads, two results" False
  let exB = Ex (url "e5") 41 200 llsd (BSC.pack "<llsd />")
  (r5, d5) <- delta (replayServe (tTmp t </> "e5.nrpcap")
                                 (captureBytes CS.sealFlagBundle (CS.sealKeyFingerprint kOwn) [exB]) [exUrl exB])
  case r5 of
    Just (seen, [s]) -> do
      tCheck t "E5 bundle-only capture: bodies=0 bundle=1 key=ok, replayIsSealed" (seen == SealSeen False True (Right ()) True)
      tCheck t "E5 its clear body is served as stored, uncounted" (s == Just (200, llsd, exBody exB) && d5 == zero)
    _ -> tCheck t "E5 capture loads, one result" False

-- | DEVTOOLS review L1: header bit2 set (a layout this build does not know). The body is sealed under
-- the OWN key with the right reqId + status, so without L1 it would open; with L1 it is absent.
phaseUnknownFlags :: T -> CS.SealKey -> IO ()
phaseUnknownFlags t kOwn = do
  let pt = BSC.pack "L1 body under a header with bit2 set"
      ex = Ex (url "l1") 51 200 sct (CS.sealHttpBodyWithNonce kOwn nonce 51 200 pt)
  (r, d) <- delta (replayServe (tTmp t </> "l1.nrpcap") (captureBytes 0x05 (CS.sealKeyFingerprint kOwn) [ex])
                               [exUrl ex])
  case r of
    Just (seen, [s]) -> do
      tCheck t "L1 header bit2 set: all sealed, key refused (short), replayIsSealed"
        (seen == SealSeen True True (Left CS.SealShort) True)
      v <- tServe t "L1 unknown flag bits" (exBody ex) (bodyOf s)
      tCheck t "L1 a body that would open under the own key is absent" (isNothing v)
      tCheck t "L1 counters: sealed +1, tag +1" (d == (1, 0, 0, 0, 1))
    _ -> tCheck t "L1 capture loads, one result" False

-- | R / H: the two refuse arms no real run reaches (DEVTOOLS LOW-1 on 638193d0e, Envy 12-19 01:5x).
-- loadReplaySeal refuses on a read-back mismatch (RSG.sealReadBackBad); OpenGirl.hs refuses a sealed
-- replay whose HUD-cache flag was read True before the env was set (RSG.sealHudCacheWitness). A real
-- setenv reads back and nothing reads the flag early at this sha, so a run never reaches either arm:
-- these drive the SAME pure functions the shipping code calls. (The flag itself is not read here:
-- Viewer.HudCache imports Viewer.SceneFFI, and this exe stubs one engine import, not the scene's.)
-- NEG: the replay before r3 (1) / (1b), no read-back and no witness: R1 and H1 must fail.
phaseRefuse :: T -> Bool -> IO ()
phaseRefuse t neg = do
  let readBackBad = if neg then const [] else RSG.sealReadBackBad
      hudWitness  = if neg then const (Right "NEG: no HUD-cache witness, the replay runs (before 1b)")
                           else RSG.sealHudCacheWitness
      okBack = [("OPENGIRL_HUDCACHE", "0", Just "0"), ("OPENGIRL_LADDER", "0", Just "0")]
      wrong  = [("OPENGIRL_HUDCACHE", "0", Just "1")]
      unset  = [("OPENGIRL_TAM_BC7", "0", Nothing)]
  tCheck t "R0 control: a read-back that matches = no refusal (the replay runs)"
    (null (RSG.sealReadBackBad okBack))
  tCheck t ("R1 a read-back mismatch REFUSES the sealed replay: wrong value " ++ show (readBackBad wrong)
            ++ ", unset " ++ show (readBackBad unset))
    (readBackBad wrong == ["OPENGIRL_HUDCACHE=1 (wanted 0)"]
     && readBackBad unset == ["OPENGIRL_TAM_BC7=<unset> (wanted 0)"]
     && length (readBackBad (okBack ++ wrong)) == 1)
  tCheck t "H0 control: the HUD-cache flag read False = the exact witness line (the G5 re-run requires it)"
    (RSG.sealHudCacheWitness False
       == Right "[REPLAY-SEAL] HUD cache off: HudCache.hudCacheEnabled=False (forced before the frame loop)")
  tCheck t ("H1 the HUD-cache flag read True before the env was set REFUSES the sealed replay ("
            ++ either id id (hudWitness True) ++ ")")
    (either ("[REPLAY-SEAL] REFUSED: HudCache.hudCacheEnabled=True" `isPrefixOf`) (const False) (hudWitness True))

-- | (2) + (2a): the new-file sweep and the crash marker, on temp roots only (never the run's cwd).
-- NEG: the sweep counts but deletes nothing (the replay before the guard): G2 and M2 must fail.
phaseDiskGuard :: T -> Bool -> IO ()
phaseDiskGuard t neg = do
  let base = tTmp t </> "sw"
      cache = base </> "cache"
      hud = base </> "hudcache"
      rootJ = base </> "rootj"
      outside = tTmp t </> "sw_outside"
      outside2 = tTmp t </> "sw_outside2"
      fOld = cache </> "old.bin"
      fMod = cache </> "mod.bin"
      fNew = cache </> "ladders" </> "pending" </> "new.ast"
      fHud = hud </> "agent" </> "new.bin"
      fIn = outside </> "inside.bin"
      fIn2 = outside2 </> "inside2.bin"
      doDel = not neg
  forM_ [cache </> "ladders" </> "pending", hud </> "agent", outside, outside2] (createDirectoryIfMissing True)
  BS.writeFile fOld (BSC.pack "old: written before the stamp")
  BS.writeFile fMod (BSC.pack "mod: written before the stamp")
  threadDelay 200000
  stamp <- RSG.fileTimeNow
  threadDelay 200000
  BS.appendFile fMod (BSC.pack ", and again after it")
  BS.writeFile fNew (BSC.pack "new: a raw mesh spill")
  BS.writeFile fHud (BSC.pack "new: a hud cache file")
  BS.writeFile fIn (BSC.pack "new, behind a junction inside a root")
  BS.writeFile fIn2 (BSC.pack "new, behind a root that is a junction")
  j1 <- dirLink (cache </> "jn") outside
  j2 <- dirLink rootJ outside2
  -- G0 is a FIXTURE: a box that cannot make a directory link SKIPs the link checks with the reasons;
  -- they must then run on a box that can (BoxName runs every pin's selftest at PIN-OK). (12-19: the first
  -- mklink /J passed argv, which process quotes on Windows, and cmd cannot run a QUOTED built-in:
  -- '"mklink"' is not recognized (BoxName's PIN-OK run; BoxName's earlier G0 fail fits the same cause).
  -- dirLink now hands cmd one raw line.)
  let linksMade = either (const False) (const True) j1 && either (const False) (const True) j2
      linkWhy = either id id j1 ++ " / " ++ either id id j2
  if linksMade
    then tCheck t ("G0 fixture: two directory links made (" ++ linkWhy ++ ")") True
    else putStrLn ("SKIP G0 fixture: directory links could not be made here (" ++ linkWhy
                   ++ ")  <-- G3's behind-junction half, G4's link part and G5 NOT run on this box") >> hFlush stdout
  r <- RSG.sealDiskSweep doDel stamp [cache, hud, rootJ, base </> "absent"]
  putStrLn (RSG.sweepLine "selftest" r)
  tCheck t "G1 found exactly the 3 files created OR written after the stamp (mod.bin counts)" (RSG.swFound r == 3)
  gone <- mapM (fmap not . doesFileExist) [fNew, fMod, fHud]
  tCheck t "G2 all 3 deleted" (and gone && RSG.swDeleted r == 3)
  kept <- mapM doesFileExist [fOld, fIn, fIn2]
  -- Without links fIn / fIn2 sit outside every root, so G3's junction half would pass vacuously: say so.
  tCheck t (if linksMade then "G3 kept: the old file and both files behind junctions (a link is never entered)"
                         else "G3 kept: the old file (links SKIPPED: the behind-junction half is vacuous)") (and kept)
  dirs <- mapM doesDirectoryExist ([cache </> "ladders" </> "pending", hud </> "agent", outside, outside2]
                                   ++ (if linksMade then [cache </> "jn", rootJ] else []))
  tCheck t (if linksMade then "G4 no directory or junction deleted" else "G4 no directory deleted (links SKIPPED)")
    (and dirs)
  when linksMade $
    tCheck t "G5 the root junction is named NOT swept, the inner junction a link not entered"
      (any ("rootj is a junction / link: NOT swept" `isInfixOf`) (RSG.swNotes r)
       && any ("link not entered: cache" `isInfixOf`) (RSG.swNotes r))
  -- (2a) a sealed replay dies after writing: the next launch sweeps from the marker's stamp
  me <- RSG.selfOwner
  dead <- deadOwner
  let mdir = tTmp t </> "sw_markers"
      mk = RSG.sealMarkerFor mdir (RSG.moPid dead)
      fNew2 = cache </> "textures_bc7" </> "after_crash.bc7"
  createDirectoryIfMissing True mdir
  createDirectoryIfMissing True (cache </> "textures_bc7")
  threadDelay 200000
  stamp2 <- RSG.fileTimeNow
  okW <- RSG.writeSweepMarker mk dead stamp2 [cache, hud]
  rb <- RSG.readSweepMarker mk
  tCheck t "M1 marker written and read back (owner + stamp + roots)" (okW && rb == Just (dead, stamp2, [cache, hud]))
  threadDelay 200000
  BS.writeFile fNew2 (BSC.pack "written by a sealed replay that then died")
  l <- RSG.staleSweepAt doDel mk
  maybe (pure ()) putStrLn l
  gone2 <- not <$> doesFileExist fNew2
  mkGone <- not <$> doesFileExist mk
  oldStill <- doesFileExist fOld
  tCheck t "M2 next launch: the dead replay's new file swept, the marker removed, the old file kept"
    (maybe False ("disk-new=1 " `isInfixOf`) l && gone2 && mkGone && oldStill)
  l2 <- RSG.staleSweepAt doDel mk
  tCheck t "M3 no marker: nothing to do" (isNothing l2)
  -- M4: the launch sweep finds marker files by name only
  let mdir2 = tTmp t </> "sw_markers2"
      named = map (RSG.sealMarkerFor mdir2) [7, 4294967295]
      junk = map (mdir2 </>) ["replay_seal_sweep.marker", "replay_seal_sweep.x1.marker",
                              "replay_seal_sweep.4294967296.marker", "replay_seal_sweep.7.marker.bak", "other.txt"]
  createDirectoryIfMissing True mdir2
  forM_ (named ++ junk) $ \p -> BS.writeFile p (BSC.pack "x")
  found <- RSG.sealMarkersIn mdir2
  tCheck t "M4 marker files found by name: <pid>.marker only (no pid, non-digit, > 32 bit, other suffix ignored)"
    (sort found == sort named && RSG.markerPidOf "replay_seal_sweep.123.marker" == Just 123)
  -- (2b) DEVTOOLS r3 M1: the owner test. O1 is the real test; A1 / D1 go through staleSweepWith,
  -- whose owner test NEG inverts (a live owner swept = r3; a dead one left = over-cautious).
  (aSelf, wSelf) <- RSG.ownerAlive me
  (aDead, wDead) <- RSG.ownerAlive dead
  (aReuse, wReuse) <- RSG.ownerAlive me { RSG.moStart = RSG.moStart me + 1 }
  tCheck t ("O1 owner test: this process running (" ++ wSelf ++ "); an exited child gone (" ++ wDead
            ++ "); this pid with another start time gone (" ++ wReuse ++ ")")
    (aSelf && not aDead && not aReuse && RSG.moStart me /= 0 && RSG.moPid dead /= 0)
  let ownerTest o = do
        (a, w) <- RSG.ownerAlive o
        pure (if neg then (not a, "NEG inverted: " ++ w) else (a, w))
      mkA = RSG.sealMarkerFor mdir (RSG.moPid me)
      mkD = RSG.sealMarkerFor mdir (RSG.moPid dead)
      fA = cache </> "textures_bc7" </> "live_run.bc7"
      fD = cache </> "ladders" </> "pending" </> "dead_run.ast"
  threadDelay 200000
  stamp3 <- RSG.fileTimeNow
  _ <- RSG.writeSweepMarker mkA me stamp3 [cache, hud]
  threadDelay 200000
  BS.writeFile fA (BSC.pack "written by a sealed replay that is STILL RUNNING")
  lA <- RSG.staleSweepWith ownerTest True mkA
  maybe (pure ()) putStrLn lA
  aKept <- doesFileExist fA
  mkAKept <- doesFileExist mkA
  tCheck t "A1 a RUNNING sealed replay's marker: a second launch sweeps nothing, the marker stays"
    (aKept && mkAKept && maybe False ("RUNNING" `isInfixOf`) lA)
  _ <- RSG.writeSweepMarker mkD dead stamp3 [cache, hud]
  BS.writeFile fD (BSC.pack "written by a sealed replay that then died")
  lD <- RSG.staleSweepWith ownerTest True mkD
  maybe (pure ()) putStrLn lD
  dGone <- not <$> doesFileExist fD
  mkDGone <- not <$> doesFileExist mkD
  tCheck t "D1 a DEAD owner's marker (exited child): its files swept, the marker removed" (dGone && mkDGone)
  void (try (removeFile mkA) :: IO (Either SomeException ()))
  where
    -- a process that ran and exited: its PID is gone (or, if reused at once, a different start time)
    deadOwner = do
      (_, _, _, ph) <- createProcess (proc "cmd" ["/c", "exit", "0"])
      mp <- getPid ph
      _ <- waitForProcess ph
      pure (RSG.MarkerOwner (maybe 0 fromIntegral mp) 1)
    -- a directory link @link@ -> @target@: a junction (cmd mklink /J), else a directory symlink (both
    -- are reparse points, which is all the sweep looks at). Right = which; Left = why neither was made.
    -- mklink is a cmd BUILT-IN: `proc "cmd" [...]` quotes every argv element on Windows and cmd then
    -- looks for a program named "mklink" (not found). `shell` passes "cmd /c <line>" with the line RAW;
    -- the paths are quoted here (a Windows path cannot hold a double quote).
    dirLink link target = do
      e <- try (readCreateProcessWithExitCode
                  (shell ("mklink /J \"" ++ link ++ "\" \"" ++ target ++ "\"")) "")
             :: IO (Either SomeException (ExitCode, String, String))
      ok <- doesDirectoryExist link
      if either (const False) (\(c, _, _) -> c == ExitSuccess) e && ok then pure (Right "junction") else do
        let why1 = either (\x -> "mklink /J: " ++ show x)
                          (\(c, o, er) -> "mklink /J: " ++ show c ++ " " ++ unwords (words (o ++ er))) e
        e2 <- try (createDirectoryLink target link) :: IO (Either SomeException ())
        ok2 <- doesDirectoryExist link
        pure $ case e2 of
          Right () | ok2 -> Right "directory symlink"
          _ -> Left (why1 ++ "; directory symlink: " ++ either show (const "made, but not a directory") e2)

phaseBundle :: T -> CS.SealKey -> CS.SealKey -> IO ()
phaseBundle t kOwn kA = do
  let dir = tTmp t </> "bundle"
      clearName uuid ext = dir </> (uuid ++ "." ++ ext)
      bgs uuid ext = clearName uuid ext ++ CS.bundleSealedSuffix
      own = Just (Right kOwn)
      look s cls uuid = RA.lookupBundleAssetIn s dir cls uuid
      p1 = BSC.pack "B1 j2c plaintext"
      f1 = CS.sealBundleBodyWithNonce kOwn nonce "j2c" uu1 p1
  BS.writeFile (bgs uu1 "j2c") f1
  (r1, d1) <- delta (look own ACTex uu1)
  tCheck t "B1 a .bgs opens with the own key" (r1 == Just p1 && d1 == (1, 1, 0, 0, 0))
  void (tServe t "B1" f1 r1)
  (r2, d2) <- delta (look Nothing ACTex uu1)
  tCheck t "B2 a clear bundle never reads the .bgs" (isNothing r2 && d2 == zero)
  BS.writeFile (bgs uu2 "j2c") f1
  (r3, d3) <- delta (look own ACTex uu2)
  v3 <- tServe t "B3 .bgs renamed to another uuid" f1 r3
  tCheck t "B3 a .bgs renamed to another uuid is absent (tag)" (isNothing v3 && d3 == (1, 0, 0, 0, 1))
  BS.writeFile (bgs uu3 "sculpt") f1
  (r4, d4) <- delta (look own ACSculpt uu3)
  v4 <- tServe t "B4 .bgs renamed to another ext" f1 r4
  tCheck t "B4 a .bgs renamed to another ext is absent (tag)" (isNothing v4 && d4 == (1, 0, 0, 0, 1))
  (r5, d5) <- delta (look (Just (Left CS.SealNoKey)) ACTex uu1)
  v5 <- tServe t "B5 bundle, no key" f1 r5
  tCheck t "B5 no key: absent (nokey)" (isNothing v5 && d5 == (1, 0, 1, 0, 0))
  (r6, d6) <- delta (look (Just (Right kA)) ACTex uu1)
  v6 <- tServe t "B6 bundle, another key" f1 r6
  tCheck t "B6 another key: absent (fp)" (isNothing v6 && d6 == (1, 0, 0, 1, 0))
  let p7 = BSC.pack "B7 clear bundle file"
  BS.writeFile (clearName uu4 "j2c") p7
  (r7, d7) <- delta (look own ACTex uu4)
  tCheck t "B7 the clear-name fallback still serves, uncounted" (r7 == Just p7 && d7 == zero)
  let p8 = BSC.pack "B8 bake plaintext"
      f8 = CS.sealBundleBodyWithNonce kOwn nonce "bake.j2c" uu5 p8
  BS.writeFile (bgs uu5 "bake.j2c") f8
  (r8, d8) <- delta (look own ACTex uu5)
  void (tServe t "B8" f8 r8)
  tCheck t "B8 the ACTex ext chain reaches <uuid>.bake.j2c.bgs" (r8 == Just p8 && d8 == (1, 1, 0, 0, 0))
  -- DEVTOOLS review L3: the AAD binds the uuid string; a caller's upper-case uuid must still open
  (r10, d10) <- delta (look own ACTex (map toUpper uu1))
  void (tServe t "B10" f1 r10)
  tCheck t "B10 an upper-case uuid opens the entry sealed under the canonical lower-case form"
    (r10 == Just p1 && d10 == (1, 1, 0, 0, 0))
  (r9, d9) <- delta (look own ACTex "not-a-uuid")
  tCheck t "B9 a non-uuid name is refused before any read" (isNothing r9 && d9 == zero)
  -- DEVTOOLS review L2: an entry that opens to EMPTY (our writer never stores one) = tag, nothing served
  let f11 = CS.sealBundleBodyWithNonce kOwn nonce "j2c" uu9 BS.empty
  BS.writeFile (bgs uu9 "j2c") f11
  (r11, d11) <- delta (look own ACTex uu9)
  void (tServe t "B11" f11 r11)
  tCheck t "B11 (L2) a .bgs that opens to empty: tag, serves nothing" (isNothing r11 && d11 == (1, 0, 0, 0, 1))

phaseWriter :: T -> CS.SealKey -> IO ()
phaseWriter t kOwn = do
  let wdir = tTmp t </> "bundle_w"
      pW = BSC.pack "W1 bake plaintext through lane-SUITE's writer"
  CS.setWriterSealKey (Just kOwn)
  ok <- RA.storeBundleAsset ACBake uu6 pW
  CS.setWriterSealKey Nothing
  clearThere <- doesFileExist (wdir </> (uu6 ++ ".bake.j2c"))
  bgsThere <- doesFileExist (wdir </> (uu6 ++ ".bake.j2c" ++ CS.bundleSealedSuffix))
  tCheck t "W1 storeBundleAsset with a writer key wrote ONLY <uuid>.bake.j2c.bgs" (ok && bgsThere && not clearThere)
  has <- RA.bundleHas ACTex uu6
  tCheck t "W2 bundleHas counts the .bgs as present" has
  fileW <- if bgsThere then BS.readFile (wdir </> (uu6 ++ ".bake.j2c" ++ CS.bundleSealedSuffix)) else pure BS.empty
  tCheck t "W3 the .bgs does not hold the plaintext" (not (pW `BS.isInfixOf` fileW))
  (r, d) <- delta (RA.lookupBundleAssetIn (Just (Right kOwn)) wdir ACTex uu6)
  tCheck t "W4 writer -> reader agree: opens through the ACTex ext chain" (r == Just pW && d == (1, 1, 0, 0, 0))
  -- DEVTOOLS review L3: the AAD binds the uuid string; CaptureSeal canonicalises it, so the case a
  -- caller used on either side must not matter
  let pU = BSC.pack "W5 written under an upper-case uuid"
  CS.setWriterSealKey (Just kOwn)
  okU <- RA.storeBundleAsset ACTex (map toUpper uu3) pU
  CS.setWriterSealKey Nothing
  (rU, dU) <- delta (RA.lookupBundleAssetIn (Just (Right kOwn)) wdir ACTex uu3)
  tCheck t "W5 written under an UPPER-case uuid, read under the lower-case one: opens"
    (okU && rU == Just pU && dU == (1, 1, 0, 0, 0))

phasePure :: T -> CS.SealKey -> CS.SealKey -> IO ()
phasePure t kOwn kA = do
  let fpO = CS.sealKeyFingerprint kOwn
      rsOwn = NR.replaySealOf True False fpO (Right kOwn)
      keyOf rs = fmap (const ()) (NR.rsealKey rs)
      pt = BSC.pack "P plaintext"
      body = CS.sealHttpBodyWithNonce kOwn nonce 5 200 pt
  tCheck t "P1 replaySealOf: own key under own fp = ok" (keyOf rsOwn == Right ())
  tCheck t "P2 replaySealOf: a key under another fp = fp" (keyOf (NR.replaySealOf True False fpO (Right kA)) == Left CS.SealFp)
  tCheck t "P3 replaySealOf: no key stays nokey" (keyOf (NR.replaySealOf True False fpO (Left CS.SealNoKey)) == Left CS.SealNoKey)
  tCheck t "P4 openCannedBody: clear ctype = Nothing (serve as stored)" (isNothing (NR.openCannedBody rsOwn 5 200 j2c body))
  tCheck t "P5 openCannedBody: opens, marker stripped" (NR.openCannedBody rsOwn 5 200 sct body == Just (Right (j2c, pt)))
  tCheck t "P6 openCannedBody: marker under bodies=0 = SealShort"
    (NR.openCannedBody (NR.replaySealOf False True fpO (Right kOwn)) 5 200 sct body == Just (Left CS.SealShort))
  tCheck t "V1 sealCacheOffEnv: sealed -> the 4 engine disk caches off, clear -> nothing"
    (RSG.sealCacheOffEnv True == [ ("OPENGIRL_TAM_BC7", "0"), ("OPENGIRL_LADDER", "0")
                                 , ("OPENGIRL_STATIC_LADDER", "0"), ("OPENGIRL_LADDER_HOT", "0") ]
     && null (RSG.sealCacheOffEnv False))
  tCheck t "V5 sealProcOffEnv: sealed -> OPENGIRL_HUDCACHE=0 (the viewer's HUD cache), clear -> nothing"
    (RSG.sealProcOffEnv True == [("OPENGIRL_HUDCACHE", "0")] && null (RSG.sealProcOffEnv False))

-- ============================================================
-- Main
-- ============================================================

wipe :: FilePath -> IO ()
wipe p = do
  ex <- doesDirectoryExist p
  when ex $ void (try (removeDirectoryRecursive p) :: IO (Either SomeException ()))

main :: IO ()
main = do
  args <- getArgs
  let neg = "--neg-wrong-result" `elem` args
  tmp <- newRunDir
  forM_ ["lad", "bundle"] $ \d -> createDirectoryIfMissing True (tmp </> d)
  -- before anything reads Viewer.DevRoot.userBaseDir (the key path) or resolves the bundle dir
  setEnv "LOCALAPPDATA" (tmp </> "lad")
  setEnv "OPENGIRL_VACUUM_DIR" (tmp </> "bundle_w")
  passed <- newIORef (0 :: Int)
  failed <- newIORef ([] :: [String])
  serves <- newIORef ([] :: [(String, BS.ByteString, Maybe BS.ByteString)])
  let check name ok = do
        putStrLn ((if ok then "ok   " else "FAIL ") ++ name) >> hFlush stdout
        if ok then modifyIORef' passed (+ 1) else modifyIORef' failed (name :)
      serve name stored r = do
        let r' = if neg then maybe (Just stored) Just r else r
        modifyIORef' serves ((name, stored, r') :)
        pure r'
      t = T check serve tmp
  let keyUnderTmp = (tmp </> "lad") `isPrefixOf` CS.sealKeyPath
  check ("K0 the key path is under the temp LOCALAPPDATA (" ++ CS.sealKeyPath ++ ")") keyUnderTmp
  case CS.sealKeyFromBytes (BS.pack [0 .. 31]) of
    _ | not keyUnderTmp -> pure ()   -- never create or read a key in the real profile
    Nothing -> check "K1 a key from 32 bytes" False
    Just kA -> do
      keyBefore <- doesFileExist CS.sealKeyPath
      check "K1 the temp LOCALAPPDATA has no key yet" (not keyBefore)
      -- r3 controls, BEFORE the first sealed load (E1): the L3 flag is never cleared, and the C runtime
      -- env must be shown to hold something else first
      let offs = RSG.sealCacheOffEnv True
      v0 <- forM offs $ \(k, _) -> RSG.crtPutEnv k "1" >> RSG.crtGetEnv k
      check "V0 control: the C runtime env takes a value and getenv reads it back (each set to 1)"
        (length v0 == 4 && all (== Just "1") v0)
      let poffs = RSG.sealProcOffEnv True
      p0 <- forM poffs $ \(k, _) -> setEnv k "1" >> lookupEnv k
      check "V3 control: the process env (GHC setEnv / lookupEnv, HudCache's read) holds OPENGIRL_HUDCACHE=1"
        (length p0 == 1 && all (== Just "1") p0)
      sealedBefore <- CS.loadedBundleSealed
      okC <- RA.storeBundleAsset ACBake uu7 (BSC.pack "L3 control: no writer key, no sealed capture loaded yet")
      clearC <- doesFileExist (tmp </> "bundle_w" </> (uu7 ++ ".bake.j2c"))
      -- [SEALFIX 12-20] the record (capture-only) build stores ONLY a sealed .bgs and nothing at all without a key
      -- (ReplayAssets.storeBundleAsset, fail closed), so its control is "nothing written"; the clear-write control
      -- (and with it the L3b flag discrimination) is proven by the dev and user pins. Same check count in every flavour.
      if RA.captureOnlyBuild
        then do
          bgsC <- doesFileExist (tmp </> "bundle_w" </> (uu7 ++ ".bake.j2c" ++ CS.bundleSealedSuffix))
          check "L3a control (record build, before any sealed load): a no-key bundle store writes nothing (fail closed)"
            (not sealedBefore && not okC && not clearC && not bgsC)
        else check "L3a control (before any sealed load): a no-key bundle store writes the clear file"
            (not sealedBefore && okC && clearC)
      phaseNoKey t kA
      v2 <- mapM (RSG.crtGetEnv . fst) offs
      check "V2 after a sealed load the C runtime's getenv (the engine's read) gives 0 for each"
        (length v2 == 4 && all (== Just "0") v2)
      p2 <- mapM (lookupEnv . fst) poffs
      check "V4 after a sealed load the process env (HudCache.hudCacheEnabled's lookupEnv) gives OPENGIRL_HUDCACHE=0"
        (length p2 == 1 && all (== Just "0") p2)
      sealedAfter <- CS.loadedBundleSealed
      okS <- RA.storeBundleAsset ACBake uu8 (BSC.pack "L3: must never be written")
      clearS <- doesFileExist (tmp </> "bundle_w" </> (uu8 ++ ".bake.j2c"))
      bgsS <- doesFileExist (tmp </> "bundle_w" </> (uu8 ++ ".bake.j2c" ++ CS.bundleSealedSuffix))
      check "L3b after a sealed (bodies-only) load: flag set, the same no-key store writes nothing"
        (sealedAfter && not okS && not clearS && not bgsS)
      -- the writer path creates this user's key (DPAPI, temp profile); the reader cache then answers it
      ek <- CS.cachedSealKey True
      case ek of
        Left e -> check ("K2 key store created (" ++ show e ++ ")") False
        Right kOwn -> do
          check "K2 key store created, the reader sees the same key"
            . either (const False) ((== CS.sealKeyFingerprint kOwn) . CS.sealKeyFingerprint) =<< CS.cachedSealKey False
          phaseOwn t kOwn kA
          phaseFp t kA
          phaseUnsealedHeader t kOwn
          phaseUnknownFlags t kOwn
          phaseBundle t kOwn kA
          phaseWriter t kOwn
          phasePure t kOwn kA
      (line, otherPc) <- NR.replaySealSummary
      putStrLn line
      check "S1 the end-of-run [REPLAY-SEAL] line counts and names the other-PC case"
        ("[REPLAY-SEAL] sealed=" `isPrefixOf` line && otherPc && "another PC" `isInfixOf` line)
  phaseDiskGuard t neg
  phaseRefuse t neg
  ss <- readIORef serves
  let asStored = [n | (n, stored, r) <- ss, r == Just stored]
  check ("I1 no served body is ever its stored sealed bytes (" ++ show (length ss) ++ " sealed serves"
         ++ (if null asStored then "" else "; served as stored: " ++ show (reverse asStored)) ++ ")")
        (null asStored && length ss >= 15)
  wipe tmp
  n <- readIORef passed
  bad <- readIORef failed
  if null bad
    then putStrLn ("REPLAY-SEAL-SELFTEST PASS " ++ show n ++ "/" ++ show n)
    else do
      putStrLn ("REPLAY-SEAL-SELFTEST FAIL " ++ show (length bad) ++ " of " ++ show (n + length bad)
                ++ ": " ++ show (reverse bad))
      hFlush stdout
      exitWith (ExitFailure 1)

-- | A new folder under the temp folder, for this run only. Two builds on one box run this program at the same time with
-- one shared temp folder; with a fixed name one run deleted the other's files (12-23, BoxName). createDirectory fails when
-- the folder exists, so two runs never get the same one. The run removes it at its end.
newRunDir :: IO FilePath
newRunDir = do
  base <- getTemporaryDirectory
  let go :: Int -> IO FilePath
      go n = do
        let dir = base </> ("replay-seal-selftest-" ++ show n)
        made <- try (createDirectory dir) :: IO (Either IOException ())
        case made of
          Right () -> pure dir
          Left e | isAlreadyExistsError e && n < 1000 -> go (n + 1)
                 | otherwise -> ioError e
  go 1
