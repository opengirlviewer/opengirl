{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | [OUTBOUND] outbound-gate-selftest (owner ruling 2026-12-13: a build made from the public source never contacts a
-- server we run). Built with DEFAULT flags it proves, without the network:
--
--   (a) every endpoint in Viewer.Release.Endpoints is empty and releaseBuild is False (the user flavour's start step
--       is armed by releaseBuild alone, so a source build has no expiry and no update check);
--   (b) the update plan (Viewer.BetaGate.updatePlan, the decision Viewer.BetaUpdate's start step runs) is NoFetch
--       for every armed x answer combination (OPENGIRL_AUTOUPDATE is not an input: it only stops downloads);
--   (c) the crash upload target (Viewer.CrashBundle.crashUploadTarget) is KeepLocal;
--   (A5) no installer signer is pinned (updateSignerNames is empty), so the updater could not accept, and therefore
--        never downloads, any installer.
--
-- Positive controls run every time (P1-P5): fed a planted URL the same functions DO plan a fetch / an upload, so a
-- NoFetch above is the endpoints' doing, not a blind function. --negative-control plants endpoints in place of the
-- module's values: exactly the seven endpoint-dependent checks must fail (rc 1, "NEG=FIRED"); any other outcome
-- prints NEG=WRONG and exits 2.
--
-- [OUTBOUND-OFFICIAL] 2026-12-20 (lane-DEVTOOLS, Envy OK): tools/selftest_registry.txt runs this selftest in EVERY
-- BoxName pin, our official release pin included, and that pin builds it with -f official. The MODE comes from the
-- build flag (-f official defines BG_OFFICIAL in this stanza), NEVER from the endpoint values under test: a source or
-- user build that names our servers still runs the source checks above and FAILS. Official mode checks the release
-- build is armed as it must be:
--   (O1) releaseBuild is True;
--   (O2) updateManifestUrl is an https URL (the one REQUIRED key of tools/release_endpoints_gen.ps1);
--   (OB) armed + yes = FetchFrom that URL, every other armed x answer combination = NoFetch;
--   (OC) the crash upload target follows crashUploadUrl (optional in the endpoints file: UploadTo it, or KeepLocal);
--   (O3) at least one installer signer is pinned, none of them empty (the generator's REQUIRED signer file): without
--        one the release build's updater would download nothing.
-- P1-P5 and --negative-control are the SAME in both modes: the NEG plants endpoints and runs the source checks.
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
import qualified Data.Text as T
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

plantedSigner :: Text
plantedSigner = "Planted Test Signer"

-- | True only in a -f official build (the cabal stanza's cpp-options). Never derived from Viewer.Release.Endpoints.
officialFlag :: Bool
#ifdef BG_OFFICIAL
officialFlag = True
#else
officialFlag = False
#endif

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  args <- getArgs
  let neg = "--negative-control" `elem` args
      official = officialFlag && not neg
      (relB, upd, crash, key, signers)
        | neg = (True, Just plantedManifest, Just plantedCrash, Just ("planted-key" :: Text), [plantedSigner])
        | otherwise = (E.releaseBuild, E.updateManifestUrl, E.crashUploadUrl, E.crashUploadKey, E.updateSignerNames)
      combos = [ (a, c) | a <- [False, True], c <- [False, True] ]
  failed <- newIORef ([] :: [String])
  let check tag name ok = do
        putStrLn ((if ok then "PASS " else "FAIL ") ++ tag ++ " " ++ name)
        unless ok (modifyIORef' failed (tag :))
  putStrLn ("[OUTBOUND] outbound-gate-selftest"
            ++ (if neg then " --negative-control (planted endpoints)"
                else if official then " (official build: -f official)" else ""))

  if official
    then do
      -- (O) our release build: armed, and armed only through the manifest URL
      check "O1" "releaseBuild is True (official build)" relB
      check "O2" "updateManifestUrl is an https URL" (maybe False ("https://" `T.isPrefixOf`) upd)
      forM_ combos $ \(a, c) ->
        check ("OB-" ++ show a ++ "-" ++ show c)
              ("plan armed=" ++ show a ++ " yes=" ++ show c ++ " = " ++ (if a && c then "FetchFrom the manifest" else "NoFetch"))
              (updatePlan a c Nothing upd == (if a && c then maybe NoFetch FetchFrom upd else NoFetch))
      check "OC" "crash upload target follows crashUploadUrl" (crashUploadTarget crash == maybe KeepLocal UploadTo crash)
      check "O3" "an installer signer is pinned (none empty)" (not (null signers) && not (any T.null signers))
    else do
      -- (a) the build's endpoints
      check "A1" "releaseBuild is False (user flavour unarmed: no expiry, no update check)" (not relB)
      check "A2" "updateManifestUrl is Nothing" (isNothing upd)
      check "A3" "crashUploadUrl is Nothing" (isNothing crash)
      check "A4" "crashUploadKey is Nothing" (isNothing key)
      check "A5" "updateSignerNames is empty (no installer is ever accepted, so none is downloaded)" (null signers)

      -- (b) the update plan, every armed x answer combination, no test URL (the user flavour has none)
      forM_ combos $ \(a, c) ->
        check ("B-" ++ show a ++ "-" ++ show c) ("plan armed=" ++ show a ++ " yes=" ++ show c ++ " = NoFetch")
              (updatePlan a c Nothing upd == NoFetch)

      -- (c) the crash bundle target
      check "C1" "crash upload target = KeepLocal" (crashUploadTarget crash == KeepLocal)

  -- positive controls: the same functions are not blind (both modes)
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
      let expected = sort ["A1", "A2", "A3", "A4", "A5", "B-True-True", "C1"]
      if fs == expected
        then putStrLn ("NEG=FIRED (" ++ show (length fs) ++ " endpoint checks failed on planted endpoints, as they must)")
               >> exitWith (ExitFailure 1)
        else putStrLn ("NEG=WRONG: failed " ++ show fs ++ ", expected exactly " ++ show expected)
               >> exitWith (ExitFailure 2)
    else do
      when (null fs) (putStrLn (if official
                                  then "[OUTBOUND] PASS (official): release endpoints armed; armed + yes fetches the manifest"
                                  else "[OUTBOUND] PASS: this build names no server of ours and plans no call to one"))
      unless (null fs) (putStrLn ("[OUTBOUND] FAIL: " ++ show fs) >> exitWith (ExitFailure 1))
