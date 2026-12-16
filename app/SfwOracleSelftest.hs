{-# LANGUAGE ScopedTypeVariables #-}
-- | sfw-oracle-selftest -- [FZ-R1 SFW ORACLE] (lane-HPFEED 2026-12-12; Envy ruling: old call vs new call into temp
-- dirs, bytes + end state, a NEG, and read-after-write).
--
-- FZ-R1 moved three hs-render file writes to the SmallFileWriter thread:
--   F1 the camera guide's "Show at launch" marker (tickbox 7411 -> setCameraGuideShow -> cameraGuideMarkerSet),
--   F2 import_seen.txt cleared by Prefs > Privacy (button 19150 -> clearImportSeen),
--   F3 the HUD cache's .bin deletes (loadHudFile corrupt file, graceScan legacy purge: a bare SFW.swDelete).
-- Each POS row starts two dirs in the same state, runs the OLD call (master d943bf914, copied verbatim below) in one
-- and the NEW production call on a fresh async writer in the other, drains that writer (the same final drain logout /
-- tp-restart / resume-relog run), and compares the two dirs: every file name and every byte.
-- NEG rows plant a mutation in the new path (one byte of the marker, a skipped delete) and must FAIL the compare.
-- F1h holds the write 500 ms: the dir read BEFORE the drain must differ, the read AFTER it must match (drain-then-read).
-- F3d (INFO, not gating): a queued save of the same .bin before the delete. Pre-stated: DIFFER.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, catch, try)
import Control.Monad (forM, forM_, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LBS
import Data.Either (isLeft)
import Data.IORef
import Data.List (intercalate, sort)
import qualified Data.Text as T
import Numeric (showHex)
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getCurrentDirectory, listDirectory
  , removeDirectoryRecursive, removeFile )
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (BufferMode(..), hSetBuffering, stdout)

import qualified Viewer.SmallFileWriter as SFW
import Viewer.GUI.CameraGuideMarker (cameraGuideHiddenFile, cameraGuideMarkerSet, cameraGuideMarkerText)
import Viewer.ImportApply (clearImportSeen, importSeenFile)

-- | A dir's end state: Nothing = no dir; else every entry by name (a subdir as "name/") with its bytes.
type Snap = Maybe [(FilePath, BS.ByteString)]

snap :: FilePath -> IO Snap
snap d = do
  ex <- doesDirectoryExist d
  if not ex then pure Nothing else do
    names <- sort <$> listDirectory d
    Just <$> forM names (\n -> do
      isD <- doesDirectoryExist (d </> n)
      if isD then pure (n ++ "/", BS.empty) else (,) n <$> BS.readFile (d </> n))

showSnap :: Snap -> String
showSnap Nothing = "<no dir>"
showSnap (Just []) = "<empty>"
showSnap (Just fs) = unwords [ n ++ "(" ++ show (BS.length b) ++ "B .." ++ hexTail b ++ ")" | (n, b) <- fs ]

hexTail :: BS.ByteString -> String
hexTail b = concatMap h (BS.unpack (BS.drop (BS.length b - 4) b))
  where h x = let s = showHex x "" in if length s < 2 then '0' : s else s

data Run = Run
  { rOld :: Snap, rNewPre :: Snap, rNew :: Snap
  , rDrainOk :: Bool, rCounts :: [(String, Int)], rOldThrew :: Bool, rNewThrew :: Bool }

-- | The old call in <name>_old; the new call in <name>_new on a fresh async writer whose every disk action first
-- waits holdMs; the new dir read after the final drain (and before it, when holdMs > 0).
runPair :: FilePath -> String -> Int -> (FilePath -> IO ()) -> (FilePath -> IO ()) -> (FilePath -> IO ()) -> IO Run
runPair root name holdMs setup oldCall newCall = do
  let tag = takeWhile (/= ' ') name
      dOld = root </> (tag ++ "_old")
      dNew = root </> (tag ++ "_new")
  setup dOld
  setup dNew
  oldR <- try (oldCall dOld) :: IO (Either SomeException ())
  w <- SFW.newWriterWith True (\_ act -> when (holdMs > 0) (threadDelay (holdMs * 1000)) >> act)
  SFW.installWriter w
  newR <- try (newCall dNew) :: IO (Either SomeException ())
  -- only while the writer is held (it sleeps BEFORE opening the file): never read a file it may be writing
  pre <- if holdMs > 0 then snap dNew else pure Nothing
  rep <- SFW.swDrainFinalR 5000 ("sfw-oracle " ++ tag)
  cs <- SFW.swCountsOf w
  sOld <- snap dOld
  sNew <- snap dNew
  let dOk = not (SFW.drTimedOut rep) && SFW.drReconciled rep && null (SFW.drLostFiles rep)
  pure (Run sOld pre sNew dOk cs (isLeft oldR) (isLeft newR))

describe :: Run -> String
describe r = "old=" ++ showSnap (rOld r) ++ " | new=" ++ showSnap (rNew r)
  ++ (if rOld r == rNew r then " | SAME" else " | DIFFER")
  ++ " | drain=" ++ (if rDrainOk r then "ok" else "NOT-OK")
  ++ " oldThrew=" ++ show (rOldThrew r) ++ " newThrew=" ++ show (rNewThrew r)
  ++ " counts: " ++ unwords [ k ++ "=" ++ show v | (k, v) <- rCounts r, v /= 0 ]

-- | master d943bf914 Viewer.GUI.CameraGuide.setCameraGuideShow's act, verbatim, with the path passed in.
oldF1 :: FilePath -> Bool -> IO ()
oldF1 p showIt =
  if showIt
    then do
      present <- doesFileExist p
      when present (removeFile p)
    else writeFile p "Show at launch cleared in the camera guide\r\n"

-- | master d943bf914 Viewer.ImportApply.clearImportSeen, verbatim.
oldF2 :: FilePath -> IO ()
oldF2 dir = removeFile (dir </> "import_seen.txt")
  `catch` \(_ :: SomeException) -> pure ()

-- | master d943bf914 Viewer.HudCache graceScan (:739) / loadHudFile (:1190), verbatim.
oldF3 :: FilePath -> IO ()
oldF3 p = do
  _ <- try (removeFile p) :: IO (Either SomeException ())
  pure ()

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  root <- (</> "sfw_oracle_selftest") <$> getCurrentDirectory
  ex <- doesDirectoryExist root
  when ex (removeDirectoryRecursive root)
  createDirectoryIfMissing True root
  results <- newIORef ([] :: [(String, Bool)])
  let check name ok detail = do
        putStrLn ("[SFW-ORACLE] " ++ (if ok then "PASS " else "FAIL ") ++ name ++ " :: " ++ detail)
        modifyIORef' results ((name, ok) :)
      mk d = createDirectoryIfMissing True d
      put n bs d = mk d >> BS.writeFile (d </> n) bs
      gm d = d </> cameraGuideHiddenFile
      pos name holdMs setup oldCall newCall = do
        r <- runPair root name holdMs setup oldCall newCall
        check name (rOld r == rNew r && rDrainOk r) (describe r)
        pure r
      neg name setup oldCall newCall = do
        r <- runPair root name 0 setup oldCall newCall
        check name (rOld r /= rNew r && rDrainOk r) ("the planted mutation must FAIL the compare :: " ++ describe r)
      markerBytes = B8.pack "Show at launch cleared in the camera guide\r\r\n"
      seenBytes = B8.pack "2026-12-12T09:00:00Z\r\n"
      junk = B8.pack "not a hud cache file"
      good = LBS.fromStrict (B8.pack "HUDC good save")
      keyed = "0123456789abcdef.bin"
      legacy = ["legacy_av_1.bin", "legacy_av_2.bin"]
      f3setup d = mapM_ (\n -> put n junk d) (keyed : "keep.txt" : legacy)
      bump s = case s of { (c : cs) -> succ c : cs; [] -> [] }

  check "names" (cameraGuideHiddenFile == "camera_guide_hidden.txt" && importSeenFile == "import_seen.txt")
    "the moved / imported path constants equal master's literals"

  -- F1: tickbox 7411 -> setCameraGuideShow -> cameraGuideMarkerSet cameraGuideHiddenFile
  _ <- pos "F1a hide, no marker" 0 mk (\d -> oldF1 (gm d) False) (\d -> cameraGuideMarkerSet (gm d) False)
  _ <- pos "F1b hide, stale marker" 0 (put cameraGuideHiddenFile (B8.pack "stale\n"))
         (\d -> oldF1 (gm d) False) (\d -> cameraGuideMarkerSet (gm d) False)
  _ <- pos "F1c show, marker present" 0 (put cameraGuideHiddenFile markerBytes)
         (\d -> oldF1 (gm d) True) (\d -> cameraGuideMarkerSet (gm d) True)
  _ <- pos "F1d show, no marker" 0 mk (\d -> oldF1 (gm d) True) (\d -> cameraGuideMarkerSet (gm d) True)
  _ <- pos "F1e hide then show" 0 mk (\d -> oldF1 (gm d) False >> oldF1 (gm d) True)
         (\d -> cameraGuideMarkerSet (gm d) False >> cameraGuideMarkerSet (gm d) True)
  _ <- pos "F1f show then hide" 0 (put cameraGuideHiddenFile markerBytes)
         (\d -> oldF1 (gm d) True >> oldF1 (gm d) False)
         (\d -> cameraGuideMarkerSet (gm d) True >> cameraGuideMarkerSet (gm d) False)
  r1g <- pos "F1g hide, folder missing" 0 (const (pure ())) (\d -> oldF1 (gm d) False)
           (\d -> cameraGuideMarkerSet (gm d) False)
  check "F1g the failure is surfaced" (rOldThrew r1g && not (rNewThrew r1g) && lookup "fLost" (rCounts r1g) == Just 1)
    "old: writeFile threw (setCameraGuideShow's catch printed it); new: the caller returns, the writer prints [SFW] WRITE FAILED, fLost=1"
  r1h <- pos "F1h drain-then-read (every write held 500 ms)" 500 mk (\d -> oldF1 (gm d) False)
           (\d -> cameraGuideMarkerSet (gm d) False)
  check "NEG4 a read BEFORE the drain differs while the write is held" (rNewPre r1h /= rOld r1h)
    ("pre-drain new=" ++ showSnap (rNewPre r1h) ++ " | old=" ++ showSnap (rOld r1h))

  -- F2: button 19150 -> clearImportSeen "."
  _ <- pos "F2a clear, marker present" 0 (put "import_seen.txt" seenBytes) oldF2 clearImportSeen
  _ <- pos "F2b clear, no marker" 0 mk oldF2 clearImportSeen
  _ <- pos "F2c clear twice" 0 (put "import_seen.txt" seenBytes) (\d -> oldF2 d >> oldF2 d)
         (\d -> clearImportSeen d >> clearImportSeen d)

  -- F3: HudCache's bare SFW.swDelete (loadHudFile: the cache path; graceScan: dir ++ "/" ++ name)
  _ <- pos "F3a corrupt .bin delete" 0 (put keyed junk) (\d -> oldF3 (d </> keyed)) (\d -> SFW.swDelete (d </> keyed))
  _ <- pos "F3b legacy purge, dir ++ \"/\" ++ name" 0 f3setup
         (\d -> forM_ legacy (\n -> oldF3 (d ++ "/" ++ n))) (\d -> forM_ legacy (\n -> SFW.swDelete (d ++ "/" ++ n)))
  _ <- pos "F3c delete, no file" 0 mk (\d -> oldF3 (d </> keyed)) (\d -> SFW.swDelete (d </> keyed))
  rI <- runPair root "F3d" 300 (put keyed junk)
          (\d -> do
              w0 <- SFW.newWriterWith True (\_ act -> threadDelay 300000 >> act)
              SFW.installWriter w0
              SFW.swReplaceBytes (d </> keyed) SFW.MkDir good
              oldF3 (d </> keyed)
              _ <- SFW.swDrainFinalR 5000 "sfw-oracle F3d (old side)"
              pure ())
          (\d -> SFW.swReplaceBytes (d </> keyed) SFW.MkDir good >> SFW.swDelete (d </> keyed))
  putStrLn ("[SFW-ORACLE] INFO F3d a queued save of the same .bin, then the corrupt delete (pre-stated: DIFFER; "
            ++ "not gating) :: " ++ describe rI)

  -- NEG: planted mutations in the new path must FAIL the compare
  neg "NEG1 one byte changed in the F1 marker" mk (\d -> oldF1 (gm d) False)
    (\d -> SFW.swReplace (gm d) SFW.EncLocale SFW.NoMkDir (T.pack (bump cameraGuideMarkerText)))
  neg "NEG2 F2 delete skipped" (put "import_seen.txt" seenBytes) oldF2 (\_ -> pure ())
  neg "NEG3 F3 legacy purge skips one file" f3setup (\d -> forM_ legacy (\n -> oldF3 (d ++ "/" ++ n)))
    (\d -> forM_ (take 1 legacy) (\n -> SFW.swDelete (d ++ "/" ++ n)))
  neg "NEG5 F1 marker delete skipped" (put cameraGuideHiddenFile markerBytes) (\d -> oldF1 (gm d) True) (\_ -> pure ())

  rs <- reverse <$> readIORef results
  let bad = [ n | (n, ok) <- rs, not ok ]
  if null bad
    then putStrLn ("[SFW-ORACLE] RESULT PASS " ++ show (length rs) ++ "/" ++ show (length rs)) >> exitSuccess
    else do
      putStrLn ("[SFW-ORACLE] RESULT FAIL " ++ show (length bad) ++ " of " ++ show (length rs) ++ ": "
                ++ intercalate "; " bad)
      exitFailure
