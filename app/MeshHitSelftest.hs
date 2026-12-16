-- | mesh-hit-selftest -- [MESH-HIT] (lane-HPFEED 2026-11-30; card memory/lanes/lane-HPFEED_MESHHIT_CARD_2026-11-30.md
-- 175EE6B4 CODE PLAN, Envy GLANCE GO dcd9ae4d + riders R1-R4). The REAL 'noteCacheHit' through the process's REAL cap
-- ('capRef', installed READY over an injected index by 'installCapForTest') and the REAL MeshCache read seams on real files.
--
--   PRE  replay is NOT active (R3: H4 / H4N read the LIVE branch), and every injected entry is in the index with its
--        2000-01-01 time; else VOID (exit 2). The short-read floor is printed (R4): 32 B = each call site's own floor.
--   H1   live seam 'meshDiskReadWith noteCacheHit' on a 64 B file: the same bytes back, and the entry time moves to >= the
--        test start (the hit noted its access).
--   H2   the same on a 16 B file (under the floor): the same bytes back, the time does NOT move.
--   H3   the same on a missing file: empty, no throw (SafeFile's miss), the index unchanged.
--   H4   LOD worker seam 'lodWorkerAssetBytesWith noteCacheHit' (replay inactive) on a 64 B file: the same bytes, the time moves.
--   H1N / H4N  NEG: the same reads with the note @\\_ -> pure ()@ = the code before MESH-HIT. The "time moves" check must
--        FAIL on them (a trip); a NEG that does not trip = FAIL.
-- Exit 0 + "MESH-HIT-SELFTEST PASS (4 checks + 2 NEG trips + precondition)"; exit 1 = FAIL; exit 2 = VOID. Runs < 1 s.
-- Files live under the system temp dir (never the checkout), removed at the end.
module Main (main) where

import qualified OpenGirl.Env
import           Control.Exception   (SomeException, try)
import           Control.Monad       (unless, when)
import qualified Data.ByteString     as BS
import           Data.IORef
import           Data.Time.Calendar  (fromGregorian)
import           Data.Time.Clock     (UTCTime (..), getCurrentTime)
import           System.Directory    (createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly)
import           System.Exit         (exitFailure, exitSuccess, exitWith, ExitCode (..))
import           System.FilePath     ((</>))
import           System.IO           (hFlush, stdout)

import           LLCommon.UUID       (nullUUID)
import           Viewer.DiskCacheCap (entryForTest, installCapForTest, newDiskCapStateForTest, noteCacheHit)
import           Viewer.MeshCache    (lodWorkerAssetBytesWith, meshDiskReadWith)
import qualified Viewer.NetworkReplay as NetReplay

-- | R4: the floor both seams use (= fetchMeshDataObserved's `BS.length d >= 32` and meshLodWorker's `< 32 = retry`).
floorB :: Int
floorB = 32

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  tmp <- getTemporaryDirectory
  let root = tmp </> "mesh-hit-selftest"
  removePathForcibly root
  createDirectoryIfMissing True root
  let t2000 = UTCTime (fromGregorian 2000 1 1) 0
      big   = BS.pack (map fromIntegral [1 .. 64 :: Int])
      small = BS.pack (map fromIntegral [1 .. 16 :: Int])
      fH1  = root </> "h1.mesh";  fH1N = root </> "h1n.mesh"
      fH2  = root </> "h2.mesh";  fH3  = root </> "h3.mesh"   -- h3 is never written
      fH4  = root </> "h4.mesh";  fH4N = root </> "h4n.mesh"
  mapM_ (\(p, b) -> BS.writeFile p b) [(fH1, big), (fH1N, big), (fH2, small), (fH4, big), (fH4N, big)]
  let injected = [ (p, (fromIntegral (BS.length b), t2000))
                 | (p, b) <- [(fH1, big), (fH1N, big), (fH2, small), (fH4, big), (fH4N, big)] ]
  -- cap 1 GiB (non-zero: the cap is not all-off), reserve 0 = guard off, no volume reads
  st <- newDiskCapStateForTest (1024 * 1024 * 1024) 0 0 0 (\_ -> pure Nothing) injected
  installCapForTest st

  -- PRE (R3 + the injected index)
  replay <- NetReplay.isReplayActive
  pre <- mapM (\(p, _) -> fmap (fmap snd) (entryForTest st p)) injected
  putStrLn ("PRE replayActive=" ++ show replay ++ " injected=" ++ show (length injected)
            ++ " at2000=" ++ show (length (filter (== Just t2000) pre)) ++ " floorB=" ++ show floorB
            ++ " (live: fetchMeshDataObserved >= 32; LOD worker: < 32 = retry)")
  when (replay || any (/= Just t2000) pre) $ do
    putStrLn "MESH-HIT-SELFTEST VOID (PRE: replay active or the injected index is not as built)"
    hFlush stdout
    removePathForcibly root
    exitWith (ExitFailure 2)

  failed <- newIORef (0 :: Int)
  let check name ok detail = do
        putStrLn ((if ok then "PASS " else "FAIL ") ++ name ++ " | " ++ detail)
        hFlush stdout
        unless ok (modifyIORef' failed (+ 1))
      timeOf p = fmap (fmap snd) (entryForTest st p)
      noNote :: FilePath -> IO ()
      noNote _ = pure ()
  t0 <- getCurrentTime

  -- H1 live hit notes
  d1 <- meshDiskReadWith noteCacheHit fH1
  e1 <- timeOf fH1
  check "H1 live disk hit (64 B) notes its access" (d1 == big && maybe False (>= t0) e1)
        ("bytesEq=" ++ show (d1 == big) ++ " time=" ++ show e1)

  -- H2 under the floor: no note
  d2 <- meshDiskReadWith noteCacheHit fH2
  e2 <- timeOf fH2
  check "H2 live read under the floor (16 B): same bytes, no note" (d2 == small && e2 == Just t2000)
        ("bytesEq=" ++ show (d2 == small) ++ " time=" ++ show e2)

  -- H3 missing file: empty, no throw, index unchanged
  r3 <- try (meshDiskReadWith noteCacheHit fH3) :: IO (Either SomeException BS.ByteString)
  e3 <- timeOf fH3
  after <- mapM timeOf [fH1N, fH4, fH4N]
  check "H3 live read of a missing file: empty, no throw, no entry, others unchanged"
        (either (const False) BS.null r3 && e3 == Nothing && all (== Just t2000) after)
        ("result=" ++ either (\e -> "THREW " ++ show e) (\b -> show (BS.length b) ++ " B") r3
         ++ " entry=" ++ show e3)

  -- H4 LOD worker read (replay inactive = the disk branch) notes
  d4 <- lodWorkerAssetBytesWith noteCacheHit fH4 nullUUID
  e4 <- timeOf fH4
  check "H4 LOD worker disk read (64 B) notes its access" (d4 == big && maybe False (>= t0) e4)
        ("bytesEq=" ++ show (d4 == big) ++ " time=" ++ show e4)

  -- NEG: the same reads with no note (= the code before MESH-HIT): the "time moves" check must trip
  dn1 <- meshDiskReadWith noNote fH1N
  en1 <- timeOf fH1N
  let trip1 = dn1 == big && not (maybe False (>= t0) en1)
  check "H1N NEG (no note = today's code): H1's 'time moves' check trips" trip1
        ("bytesEq=" ++ show (dn1 == big) ++ " time=" ++ show en1 ++ " (want 2000-01-01 = TRIPPED)")
  dn4 <- lodWorkerAssetBytesWith noNote fH4N nullUUID
  en4 <- timeOf fH4N
  let trip4 = dn4 == big && not (maybe False (>= t0) en4)
  check "H4N NEG (no note = today's code): H4's 'time moves' check trips" trip4
        ("bytesEq=" ++ show (dn4 == big) ++ " time=" ++ show en4 ++ " (want 2000-01-01 = TRIPPED)")

  removePathForcibly root
  n <- readIORef failed
  if n == 0
    then putStrLn "MESH-HIT-SELFTEST PASS (4 checks + 2 NEG trips + precondition)" >> hFlush stdout >> exitSuccess
    else putStrLn ("MESH-HIT-SELFTEST FAIL (" ++ show n ++ " failed)") >> hFlush stdout >> exitFailure
