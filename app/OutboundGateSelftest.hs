{-# LANGUAGE OverloadedStrings #-}

-- | [OUTBOUND] outbound-gate-selftest (owner ruling 2026-12-13: a build made from the public source never contacts a
-- server we run). Built with DEFAULT flags it proves, without the network:
--
--   (a) every endpoint in Viewer.Release.Endpoints is empty and releaseBuild is False (the user flavour's start step
--       is armed by releaseBuild alone, so a source build has no expiry and no update check);
--   (b) the update plan (Viewer.BetaGate.updatePlan, the decision Viewer.BetaUpdate's start step runs) is NoFetch
--       for every armed x answer combination (OPENGIRL_AUTOUPDATE is not an input: it only stops downloads);
--   (c) the crash upload target (Viewer.CrashBundle.crashUploadTarget) is KeepLocal.
--
-- Positive controls run every time (P1-P5): fed a planted URL the same functions DO plan a fetch / an upload, so a
-- NoFetch above is the endpoints' doing, not a blind function. --negative-control plants endpoints in place of the
-- module's values: exactly the six endpoint-dependent checks must fail (rc 1, "NEG=FIRED"); any other outcome
-- prints NEG=WRONG and exits 2. Built with -f official, check (a) fails by design (that build names our servers).
--
-- Not covered here (GUI modules this light exe cannot link): the first-run card's update question and the
-- Preferences > Network checkbox read the same Endpoints.updateManifestUrl (FirstRunConsent.firstRunAsksUpdates,
-- BetaPref.autoUpdateRows). The exe-level proof is tools/devtools_absence_scan.ps1 -Source / -Official.
-- No network, no engine. Runs < 1 s. Exit 0 = PASS.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM_, unless, when)
import Data.IORef
import Data.List (sort)
import Data.Maybe (isNothing)
import Data.Text (Text)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, stdout)

import Viewer.BetaGate (UpdatePlan (..), updatePlan)
import Viewer.CrashBundle (UploadTarget (..), crashUploadTarget)
import qualified Viewer.Release.Endpoints as E

plantedManifest, plantedTest, plantedCrash :: Text
plantedManifest = "https://127.0.0.1:9/m.json"
plantedTest = "http://127.0.0.1:8765/manifest.json"
plantedCrash = "https://127.0.0.1:9/crash"

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  args <- getArgs
  let neg = "--negative-control" `elem` args
      (relB, upd, crash, key)
        | neg = (True, Just plantedManifest, Just plantedCrash, Just ("planted-key" :: Text))
        | otherwise = (E.releaseBuild, E.updateManifestUrl, E.crashUploadUrl, E.crashUploadKey)
  failed <- newIORef ([] :: [String])
  let check tag name ok = do
        putStrLn ((if ok then "PASS " else "FAIL ") ++ tag ++ " " ++ name)
        unless ok (modifyIORef' failed (tag :))
  putStrLn ("[OUTBOUND] outbound-gate-selftest" ++ (if neg then " --negative-control (planted endpoints)" else ""))

  -- (a) the build's endpoints
  check "A1" "releaseBuild is False (user flavour unarmed: no expiry, no update check)" (not relB)
  check "A2" "updateManifestUrl is Nothing" (isNothing upd)
  check "A3" "crashUploadUrl is Nothing" (isNothing crash)
  check "A4" "crashUploadKey is Nothing" (isNothing key)

  -- (b) the update plan, every armed x answer combination, no test URL (the user flavour has none)
  forM_ [ (a, c) | a <- [False, True], c <- [False, True] ] $ \(a, c) ->
    check ("B-" ++ show a ++ "-" ++ show c) ("plan armed=" ++ show a ++ " yes=" ++ show c ++ " = NoFetch")
          (updatePlan a c Nothing upd == NoFetch)

  -- (c) the crash bundle target
  check "C1" "crash upload target = KeepLocal" (crashUploadTarget crash == KeepLocal)

  -- positive controls: the same functions are not blind
  check "P1" "planted manifest URL + armed + yes = FetchFrom it"
        (updatePlan True True Nothing (Just plantedManifest) == FetchFrom plantedManifest)
  check "P2" "a dev test URL wins over the release URL"
        (updatePlan True True (Just plantedTest) (Just plantedManifest) == FetchFrom plantedTest)
  check "P3" "no yes = NoFetch even with a URL" (updatePlan True False Nothing (Just plantedManifest) == NoFetch)
  check "P4" "unarmed = NoFetch even with a URL" (updatePlan False True Nothing (Just plantedManifest) == NoFetch)
  check "P5" "planted crash URL = UploadTo it" (crashUploadTarget (Just plantedCrash) == UploadTo plantedCrash)

  fs <- sort <$> readIORef failed
  hFlush stdout
  if neg
    then do
      let expected = sort ["A1", "A2", "A3", "A4", "B-True-True", "C1"]
      if fs == expected
        then putStrLn ("NEG=FIRED (" ++ show (length fs) ++ " endpoint checks failed on planted endpoints, as they must)")
               >> exitWith (ExitFailure 1)
        else putStrLn ("NEG=WRONG: failed " ++ show fs ++ ", expected exactly " ++ show expected)
               >> exitWith (ExitFailure 2)
    else do
      when (null fs) (putStrLn "[OUTBOUND] PASS: this build names no server of ours and plans no call to one")
      unless (null fs) (putStrLn ("[OUTBOUND] FAIL: " ++ show fs) >> exitWith (ExitFailure 1))
