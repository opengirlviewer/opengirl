{-# LANGUAGE OverloadedStrings #-}

-- | [BETAGATE] selftest (duet 2026-12-06, queue item 42). The real Viewer.BetaGate (pure: dates, manifest checks,
-- menu surfaces, clicks, state file, download / start decisions, signer pin) and Viewer.BetaVerify (SHA-256 in C,
-- the installer check chain). No network, no engine, no installer is ever run. Exit 0 = PASS.
--
-- NEG arms live next to their positives: a wrong signer / issuer / OS verdict must refuse, a flipped byte must change
-- the hash, a file with the right size and hash must still be refused when Windows has not vouched for it (off
-- Windows: always), a stale click on an id the surface did not draw must do nothing.
--
-- --negative-control (item 154 re-cut, 2026-12-21): the same checks, run once per planted broken rule; each must fail
-- EXACTLY its named checks (expectedFailures) and nothing else, so a check that cannot fail proves nothing:
--   --neg-gate-never-closes  the date gate's phase is always normal: G3-G8, E3, E10, E12, L6 must fail
--   --neg-url-accept-all     the URL policy allows every URL: the 12 "U" cases that must be refused fail
--   --mock-accept-all        a signer judge that accepts everyone: P2-P5, the 16 P6 OS verdicts and R1-R4 must fail
-- All three as expected = "NEG=FIRED (...)", exit 1. Any other outcome = "NEG-WRONG" lines + "NEG=WRONG (...)", exit 2.
-- The POS run (no argument) prints exactly what it printed before.
module Main (main) where

import qualified OpenGirl.Env
import Control.DeepSeq (force)
import Control.Exception (IOException, evaluate, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Either (isLeft, isRight)
import Data.IORef
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (addDays, fromGregorian)
import Data.Word (Word32)
import System.Directory (createDirectory, createDirectoryIfMissing, getTemporaryDirectory, listDirectory,
                         removeDirectoryRecursive, removeFile, renameFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (ReadWriteMode), hFlush, stdout, withBinaryFile)
import qualified GHC.Exts.Heap as H

import Viewer.BetaGate
import Viewer.BetaVerify
import Viewer.Release (alphaNumber, releaseName, releaseParts, releaseStage, releaseTag, releaseVersion, releaseVersionPrefix)
import Viewer.LaunchDisposition (ExistingExit (..), LaunchDisposition (..), LegacyCredentialAvailability (..),
                                 launchNeedsExpiryCheck, resolveLaunchDisposition)
import Viewer.StrictPublish (atomicWriteIORefForced)
import Viewer.UITypes (UICmd (..), UIEvent (..))

-- | The POS run, or one planted broken rule (--negative-control runs every NEG mode).
data NegMode = PosRun | NegGateNeverCloses | NegUrlAcceptAll | MockSignerAcceptAll
  deriving (Show, Eq)

negModes :: [NegMode]
negModes = [NegGateNeverCloses, NegUrlAcceptAll, MockSignerAcceptAll]

modeArg :: NegMode -> String
modeArg m = case m of
  PosRun -> ""
  NegGateNeverCloses -> "--neg-gate-never-closes"
  NegUrlAcceptAll -> "--neg-url-accept-all"
  MockSignerAcceptAll -> "--mock-accept-all"

-- | The checks (full names) each broken rule must fail, and no others.
expectedFailures :: NegMode -> [String]
expectedFailures m = case m of
  PosRun -> []
  NegGateNeverCloses ->
    [ "G3 day 76 notice (14 days left)", "G4 day 89 notice", "G5 day 90 grace (expired)", "G6 day 103 grace (last day)"
    , "G7 day 104 update-only", "G8 day 400 update-only"
    , "E3 extension's notice starts 14 days before the new date"
    , "E10 below oldest_allowed: update-only on day 1"
    , "E12 an extension does not lift a required update"
    , "L6 the launch gate agrees with the menu's gate under the same extension" ]
  NegUrlAcceptAll -> [ "U " ++ name | (name, _, _, False) <- urlCases ]
  MockSignerAcceptAll ->
    [ "P2 NEG empty pin refuses everyone", "P3 NEG other signer", "P4 NEG name differs by case", "P5 NEG other issuer" ]
    ++ [ p6Name revUnknown code | revUnknown <- [False, True], code <- p6Codes ]
    ++ [ "R1 revocation unreachable + the pin matches = accepted, and says so"
       , "R2 NEG revocation unreachable + empty pin (the shipped default) = REFUSED"
       , "R3 NEG revocation unreachable + another subject = REFUSED"
       , "R4 NEG revocation unreachable + another issuer = REFUSED" ]

-- | A failing check's label on the NEG line: its id ("U" cases keep their case name).
checkId :: String -> String
checkId nm = case words nm of
  ("U" : rest) -> unwords ("U" : rest)
  (w : _) -> w
  [] -> nm

-- | URL policy cases: (name, policy, URL, allowed?).
urlCases :: [(String, UrlPolicy, T.Text, Bool)]
urlCases =
        [ ("https", HttpsOnly, "https://updates.example.invalid/beta/manifest.json", True)
        , ("HTTPS upper", HttpsOnly, "HTTPS://updates.example.invalid/", True)
        , ("http", HttpsOnly, "http://updates.example.invalid/", False)
        , ("loopback in prod", HttpsOnly, "http://127.0.0.1:8000/m.json", False)
        , ("loopback in test", HttpsOrLoopback, "http://127.0.0.1:8000/m.json", True)
        , ("localhost in test", HttpsOrLoopback, "http://localhost:8000/m.json", True)
        , ("loopback look-alike", HttpsOrLoopback, "http://127.0.0.1.evil.example/m.json", False)
        , ("localhost look-alike", HttpsOrLoopback, "http://localhost.evil.example/m.json", False)
        , ("no host", HttpsOnly, "https:///path", False)
        , ("empty host", HttpsOnly, "https://", False)
        , ("space", HttpsOnly, "https://a b.com/", False)
        , ("backslash", HttpsOnly, "https://a.com\\x", False)
        , ("quote", HttpsOnly, "https://a.com/\"x", False)
        , ("non-ascii", HttpsOnly, "https://bábygirl.com/", False)
        , ("file", HttpsOnly, "file:///C:/x.exe", False)
        , ("too long", HttpsOnly, "https://a.com/" <> T.replicate 2100 "x", False) ]

-- | The OS verdicts that must refuse even with the pinned names (P6), and each case's check name.
p6Codes :: [VerifyCode]
p6Codes = [VerifyUnsigned, VerifyBadDigest, VerifyUntrusted, VerifyExpired, VerifyRevoked, VerifyOther, VerifyUnsupported, VerifyNoSigner]

p6Name :: Bool -> VerifyCode -> String
p6Name revUnknown code =
  "P6 NEG OS verdict " ++ show code ++ " (revocation unknown=" ++ show revUnknown ++ ") refuses even with the pinned names"

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  args <- getArgs
  if "--negative-control" `elem` args
    then do
      results <- forM negModes $ \m -> do
        (_, fs) <- runChecks m
        pure (m, fs)
      let wrong = [ (m, fs) | (m, fs) <- results, sort fs /= sort (expectedFailures m) ]
          summary = unwords [ modeArg m ++ "=" ++ show (map checkId fs) | (m, fs) <- results ]
      if null wrong
        then putStrLn ("NEG=FIRED (" ++ summary ++ ")") >> exitWith (ExitFailure 1)
        else do
          forM_ wrong $ \(m, fs) -> do
            forM_ [ x | x <- fs, x `notElem` expectedFailures m ] $ \x ->
              putStrLn ("NEG-WRONG " ++ modeArg m ++ " failed, not expected: " ++ x)
            forM_ [ x | x <- expectedFailures m, x `notElem` fs ] $ \x ->
              putStrLn ("NEG-WRONG " ++ modeArg m ++ " expected to fail, held: " ++ x)
          putStrLn ("NEG=WRONG (" ++ summary ++ ")") >> exitWith (ExitFailure 2)
    else do
      (n, fs) <- runChecks PosRun
      let f = length fs
      if f == 0
        then putStrLn ("BETA-GATE SELFTEST PASS (" ++ show n ++ " checks)") >> exitSuccess
        else putStrLn ("BETA-GATE SELFTEST FAIL (" ++ show f ++ " of " ++ show n ++ ")") >> exitFailure

-- | Every check once under the given mode: (checks run, names that failed, in order). Only the POS run prints the
-- FAIL / PINGUARD lines.
runChecks :: NegMode -> IO (Int, [String])
runChecks mode = do
  failed <- newIORef ([] :: [String])
  count <- newIORef (0 :: Int)
  let loud = mode == PosRun
      check name ok = do
        modifyIORef' count (+ 1)
        unless ok $ do
          modifyIORef' failed (name :)
          when loud (putStrLn ("FAIL " ++ name))
        hFlush stdout
      -- [PINGUARD] (AFTER_WED row 42) a gate that holds prints its own line, so a QC log shows G1-G5 one by one.
      gateCheck name ok = do
        check name ok
        when (ok && loud) (putStrLn ("PINGUARD PASS " ++ name))
        hFlush stdout
      -- The three decisions a NEG mode replaces; the POS run (and every other mode) calls the real ones.
      gateM dates today bInfo mm = case mode of
        NegGateNeverCloses -> (gate dates today bInfo mm) { gPhase = PhaseNormal }
        _ -> gate dates today bInfo mm
      urlOk pol u = case mode of
        NegUrlAcceptAll -> True
        _ -> isAllowedUrl pol u
      judge p revU code subj iss = case mode of
        MockSignerAcceptAll -> SignerAccepted
        _ -> judgeSigner p revU code subj iss

  -- ---------------------------------------------------------------- versions
  let v t = maybe (error ("bad version " ++ T.unpack t)) id (parseVersion t)
  check "V1 padded parts equal" (parseVersion "2026.12.07.09.30" == parseVersion "2026.12.7.9.30")
  check "V2 missing parts read as 0" (v "1.0" == v "1.0.0")
  check "V3 order by minute" (v "2026.12.07.09.30" < v "2026.12.07.09.31")
  check "V4 order by day beats minute" (v "2026.12.07.23.59" < v "2026.12.08.00.00")
  check "V5 numeric not lexical" (v "2026.12.10" > v "2026.12.9")
  forM_ ["", "1..2", "a.b", "1.2.3.4.5.6.7", "1234567890", "-1", " 1", "1.2 ", "1.", ".1", "１.2", "1,2"] $ \bad ->
    check ("V6 rejects " ++ show bad) (isNothing (parseVersion bad))
  check "V7 render pads" (renderVersion (v "2026.12.7.9.3") == "2026.12.07.09.03")
  check "V8 render round trip" (parseVersion (renderVersion (v "2027.1.2.3.4")) == Just (v "2027.1.2.3.4"))
  check "V9 epoch 0" (versionFromEpoch 0 == v "1970.1.1.0.0")
  -- 2026-12-07 09:30 UTC
  check "V10 epoch -> YYYY.MM.DD.HH.MM UTC" (renderVersion (versionFromEpoch 1796635800) == "2026.12.07.09.30")
  check "V11 build day from epoch" (biDay (buildInfoFromEpoch 1796635800) == fromGregorian 2026 12 7)
  check "V12 staged file name has no path" (stagedFileName (v "2026.12.7.9.30") == "2026.12.07.09.30.exe")

  -- ---------------------------------------------------------------- [RELEASE] the version follows the release tag
  -- (Envy, v0.7.2 job 2026-12-18) 0.7.1 shipped calling itself 0.7.0. Every name of the release comes from the one
  -- triple Viewer.Release.releaseParts; these checks fail if a later edit makes any of them a literal again.
  -- tools/release_version_gate.ps1 ties the triple to the tag an official build is cut for.
  let (majorPart, minorPart, patchPart) = releaseParts
      readPart s = case reads (T.unpack s) of
        [(n, "")] -> Just (n :: Int)
        _         -> Nothing
      tagOf p = "v" <> p <> "-" <> releaseStage
  putStrLn ("RELEASE version=" ++ T.unpack releaseVersionPrefix ++ " tag=" ++ T.unpack releaseTag
            ++ " stage=" ++ T.unpack releaseStage)
  check "R1 the version prefix is the three release parts"
    (mapM readPart (T.splitOn "." releaseVersionPrefix) == Just [majorPart, minorPart, patchPart])
  check "R2 the tag is v<prefix>-<stage>" (releaseTag == tagOf releaseVersionPrefix)
  check "R3 the alpha number is the minor part" (alphaNumber == minorPart)
  check "R4 the release name is <Stage> <minor>" (releaseName == T.toTitle releaseStage <> " " <> T.pack (show minorPart))
  check "R7 the stage word is one lower-case word" (not (T.null releaseStage) && T.all (\c -> c >= 'a' && c <= 'z') releaseStage)
  check "R5 the version is the prefix plus the commit count" (releaseVersion 12 == releaseVersionPrefix <> ".12")
  check "R6 NEG a 0.7.0 build is not this release (what shipped in 0.7.1)" (tagOf "0.7.0" /= releaseTag)

  -- ---------------------------------------------------------------- the gate by date
  let bi = buildInfoFromEpoch 1796635800          -- built 2026-12-07
      d0 = biDay bi
      ours = biVersion bi
      at n = gateM BetaDates (addDays n d0) bi Nothing
      ph n = gPhase (at n)
  check "G1 day 0 normal" (ph 0 == PhaseNormal)
  check "G2 day 75 normal (15 days left)" (ph 75 == PhaseNormal)
  check "G3 day 76 notice (14 days left)" (ph 76 == PhaseNotice)
  check "G4 day 89 notice" (ph 89 == PhaseNotice)
  check "G5 day 90 grace (expired)" (ph 90 == PhaseGrace)
  check "G6 day 103 grace (last day)" (ph 103 == PhaseGrace)
  check "G7 day 104 update-only" (ph 104 == PhaseUpdateOnly (PastGrace (addDays 103 d0)))
  check "G8 day 400 update-only" (case ph 400 of PhaseUpdateOnly (PastGrace _) -> True; _ -> False)
  check "G9 clock before the build reads normal (rollback beats it, by design)" (ph (-30) == PhaseNormal)
  check "G10 expiry = build + 90" (gExpiry (at 0) == addDays 90 d0)
  check "G11 end = expiry + 14" (gEndDay (at 0) == addDays 104 d0)

  -- ---------------------------------------------------------------- manifest validation
  let goodSha = T.replicate 64 "a"
      newestRaw ver = RawNewest (Just ver) (Just "https://updates.example.invalid/beta/OpenGirl-Setup.exe") (Just goodSha)
                                (Just 123456) (Just "Faster login.") (Just "https://updates.example.invalid/beta/notes") Nothing
      raw = emptyRawManifest { rmSchema = Just 1 }
      ok r = case validateManifest HttpsOnly ours r of
        Right (m, _) -> m
        Left why -> error ("unexpected manifest reject: " ++ T.unpack why)
      notesOf r = either (const []) snd (validateManifest HttpsOnly ours r)
  check "M1 no schema rejects" (either (const True) (const False) (validateManifest HttpsOnly ours emptyRawManifest))
  check "M2 schema 2 rejects" (either (const True) (const False) (validateManifest HttpsOnly ours raw { rmSchema = Just 2 }))
  let m3 = ok raw { rmNewest = Just (newestRaw "2027.01.10.12.00") }
  check "M3 good newest kept" (fmap nrVersion (mNewest m3) == Just (v "2027.1.10.12.0"))
  check "M3b default download page" (mDownloadPage m3 == defaultDownloadPage)
  let shaUpper = (newestRaw "2027.1.10") { rnSha256 = Just (T.replicate 64 "A") }
  check "M4 sha256 lower-cased" (fmap nrSha256 (mNewest (ok raw { rmNewest = Just shaUpper })) == Just goodSha)
  forM_ [ ("sha 63", (newestRaw "2027.1.10") { rnSha256 = Just (T.replicate 63 "a") })
        , ("sha not hex", (newestRaw "2027.1.10") { rnSha256 = Just (T.replicate 64 "g") })
        , ("size 0", (newestRaw "2027.1.10") { rnSize = Just 0 })
        , ("size > 2 GiB", (newestRaw "2027.1.10") { rnSize = Just (maxInstallerBytes + 1) })
        , ("http installer", (newestRaw "2027.1.10") { rnInstallerUrl = Just "http://updates.example.invalid/x.exe" })
        , ("loopback installer in prod policy", (newestRaw "2027.1.10") { rnInstallerUrl = Just "http://127.0.0.1:8000/x.exe" })
        , ("no version", (newestRaw "2027.1.10") { rnVersion = Nothing })
        , ("bad version", (newestRaw "2027.1.10") { rnVersion = Just "latest" }) ] $ \(name, rn) -> do
    let r = raw { rmNewest = Just rn, rmOldestAllowed = Just "2026.12.1" }
        m = ok r
    check ("M5 " ++ name ++ ": newest dropped") (isNothing (mNewest m))
    check ("M5 " ++ name ++ ": oldest_allowed still counts") (mOldestAllowed m == Just (v "2026.12.1"))
    check ("M5 " ++ name ++ ": a note says why") (any ("newest dropped" `T.isPrefixOf`) (notesOf r))
  let loopPolicy = validateManifest HttpsOrLoopback ours
        raw { rmNewest = Just ((newestRaw "2027.1.10") { rnInstallerUrl = Just "http://127.0.0.1:8000/x.exe" }) }
  check "M6 loopback installer allowed in test policy" (either (const False) (isJust . mNewest . fst) loopPolicy)
  let longNotes = T.replicate 50 "é"   -- 100 bytes
      mClip = ok raw { rmNewest = Just ((newestRaw "2027.1.10") { rnNotes = Just longNotes }) }
  check "M7 notes clipped to 80 bytes on a whole character"
        (fmap (BS.length . TE.encodeUtf8 . nrNotes) (mNewest mClip) == Just 80
         && fmap nrNotes (mNewest mClip) == Just (T.replicate 40 "é"))
  let mLine = ok raw { rmNewest = Just ((newestRaw "2027.1.10") { rnNotes = Just "line one\nline two" }) }
  check "M8 notes keep their first line only" (fmap nrNotes (mNewest mLine) == Just "line one")
  let mNurl = ok raw { rmNewest = Just ((newestRaw "2027.1.10") { rnNotesUrl = Just "http://x.com/n" }) }
  check "M9 http notes_url dropped, release kept" (fmap nrNotesUrl (mNewest mNurl) == Just Nothing)
  check "M10 http download_page -> default" (mDownloadPage (ok raw { rmDownloadPage = Just "http://evil.example/" }) == defaultDownloadPage)
  check "M11 https download_page kept" (mDownloadPage (ok raw { rmDownloadPage = Just "https://updates.example.invalid/get" }) == "https://updates.example.invalid/get")
  let mAbove = ok raw { rmNewest = Just (newestRaw "2027.1.10"), rmOldestAllowed = Just "2027.2.1" }
  check "M12 oldest_allowed above newest dropped (can't require what doesn't exist)" (isNothing (mOldestAllowed mAbove))
  check "M13 oldest_allowed garbage dropped" (isNothing (mOldestAllowed (ok raw { rmOldestAllowed = Just "soon" })))

  -- ---------------------------------------------------------------- extensions and oldest_allowed in the gate
  let ext ver dayT = RawExtension (Just ver) (Just dayT)
      oursT = renderVersion ours
      gWith r n = gateM BetaDates (addDays n d0) bi (Just (ok r))
  let rLonger = raw { rmExtend = [ext oursT "2027-04-06"] }            -- d0 + 120
  check "E1 extension for our version lengthens expiry" (gExpiry (gWith rLonger 0) == fromGregorian 2027 4 6)
  check "E2 day 104 normal again under the extension" (gPhase (gWith rLonger 104) == PhaseNormal)
  check "E3 extension's notice starts 14 days before the new date" (gPhase (gWith rLonger 106) == PhaseNotice)
  let rShorter = raw { rmExtend = [ext oursT "2027-01-01"] }
  check "E4 a shorter extension never shortens" (gExpiry (gWith rShorter 0) == addDays 90 d0)
  let rOther = raw { rmExtend = [ext "2026.11.30.10.00" "2027-12-31"] }
  check "E5 extension for another version ignored" (gExpiry (gWith rOther 0) == addDays 90 d0)
  let rPrefix = raw { rmExtend = [ext (T.intercalate "." (take 3 (T.splitOn "." oursT))) "2027-12-31"] }
  check "E6 extension for our DAY but not our exact version ignored" (gExpiry (gWith rPrefix 0) == addDays 90 d0)
  let rTwo = raw { rmExtend = [ext oursT "2027-04-06", ext oursT "2027-05-01", ext "x" "y"] }
  check "E7 two entries for us: the later wins" (gExpiry (gWith rTwo 0) == fromGregorian 2027 5 1)
  check "E7b malformed entry noted" (any ("extend:" `T.isPrefixOf`) (notesOf rTwo))
  check "E8 bad until date ignored" (gExpiry (gWith raw { rmExtend = [ext oursT "2027-02-30"] } 0) == addDays 90 d0)
  let filler = replicate maxExtensions (ext "1.0" "2030-01-01")
  check "E9 entries past 64 ignored" (gExpiry (gWith raw { rmExtend = filler ++ [ext oursT "2027-12-31"] } 0) == addDays 90 d0)
  let rOld = raw { rmOldestAllowed = Just "2027.1.1" }
  check "E10 below oldest_allowed: update-only on day 1" (gPhase (gWith rOld 1) == PhaseUpdateOnly (BelowOldestAllowed (v "2027.1.1")))
  check "E11 equal to oldest_allowed: allowed" (gPhase (gWith raw { rmOldestAllowed = Just oursT } 1) == PhaseNormal)
  check "E12 an extension does not lift a required update" (gPhase (gWith rOld { rmExtend = [ext oursT "2028-01-01"] } 1)
                                                            == PhaseUpdateOnly (BelowOldestAllowed (v "2027.1.1")))
  check "E13 newer recorded" (fmap nrVersion (gNewer (gWith raw { rmNewest = Just (newestRaw "2027.1.10") } 0)) == Just (v "2027.1.10"))
  check "E14 same version not newer" (isNothing (gNewer (gWith raw { rmNewest = Just (newestRaw oursT) } 0)))
  check "E15 older newest not newer" (isNothing (gNewer (gWith raw { rmNewest = Just (newestRaw "2026.1.1") } 0)))

  -- ---------------------------------------------------------------- [ITEM42 F1] a launch away from the menu
  let lg n st' = gPhase (launchGate (addDays n d0) bi st')
      remember ver dayT = emptyUpdateState { usExtended = Just (ver, dayT) }
      legacyDisp = resolveLaunchDisposition LegacyCredentialsReadable [] []
      pastGrace = PhaseUpdateOnly (PastGrace (addDays 103 d0))
  check "L1 no-argument launch with a readable legacy card = DirectLegacy (every returning tester)" (legacyDisp == Right DirectLegacy)
  check "L2 NEG legacy card + expired past grace = REFUSED" (fmap launchNeedsExpiryCheck legacyDisp == Right True
                                                            && lg 104 emptyUpdateState == pastGrace)
  check "L3 legacy card on the last grace day = allowed" (lg 103 emptyUpdateState == PhaseGrace)
  check "L4 a remembered extension for our version = allowed past baked grace" (lg 104 (remember ours (fromGregorian 2027 4 6)) == PhaseNormal)
  check "L5 NEG a remembered extension for another version = REFUSED" (lg 104 (remember (v "2026.11.30.10.00") (fromGregorian 2027 12 31)) == pastGrace)
  check "L6 the launch gate agrees with the menu's gate under the same extension"
    (and [ lg n (remember ours (fromGregorian 2027 4 6)) == gPhase (gWith rLonger n) | n <- [0, 89, 90, 103, 104, 106, 130, 133, 134, 400] ])
  check "L7 every login source is gated, the menu's own child too"
    (all launchNeedsExpiryCheck [DirectLegacy, DirectLastUsed, DirectProfile "a", DirectCredentialFile "c", ResumeNoCredentials]
     && fmap launchNeedsExpiryCheck (resolveLaunchDisposition LegacyCredentialsReadable ["--from-login-menu", "--legacy-login"] []) == Right True)
  check "L8 --skip-login is gated" (fmap launchNeedsExpiryCheck (resolveLaunchDisposition LegacyCredentialsUnavailable ["--skip-login"] []) == Right True)
  check "L9 not gated here: the menu (gates itself), replay, the early exits"
    (not (any launchNeedsExpiryCheck [InteractiveMenu, ReplayNoCredentials, ExistingEarlyExit SmokeTestExit]))
  check "L10 extension round trip in the state file" (parseUpdateState (renderUpdateState (remember ours (fromGregorian 2027 4 6))) == remember ours (fromGregorian 2027 4 6))
  check "L11 a bad extension date reads as none" (usExtended (parseUpdateState (T.replace "2027-04-06" "2027-02-30" (renderUpdateState (remember ours (fromGregorian 2027 4 6))))) == Nothing)

  -- ---------------------------------------------------------------- URL policy
  forM_ urlCases $ \(name, pol, u, want) ->
    check ("U " ++ name) (urlOk pol u == want)

  -- ---------------------------------------------------------------- surfaces
  let nr = maybe (error "no newest") id (mNewest m3)
      g0 = gate BetaDates d0 bi Nothing
      gN = gate BetaDates d0 bi (Just m3)                    -- newer exists
      gNotice = gate BetaDates (addDays 80 d0) bi (Just m3)
      gGrace = gate BetaDates (addDays 95 d0) bi (Just m3)
      gEnd = gate BetaDates (addDays 110 d0) bi (Just m3)
      gReq = gate BetaDates d0 bi (Just (ok raw { rmNewest = Just (newestRaw "2027.1.10"), rmOldestAllowed = Just "2027.1.1" }))
      upd = Updated (v "2026.12.1") "Faster login." (Just "https://updates.example.invalid/beta/notes") False
      mv g = MenuView g True ProgressIdle Nothing False defaultDownloadPage False
      stagedP = ProgressStaged (nrVersion nr)
  check "S1 normal, nothing newer: nothing" (surfaceFor (mv g0) == SurfaceNone)
  check "S2 normal, newer, auto on, downloading quietly: nothing" (surfaceFor (mv gN) == SurfaceNone)
  check "S3 normal, newer, auto OFF: new-beta line" (surfaceFor (mv gN) { mvAutoUpdate = False } == SurfaceLine (LineNewBeta (nrVersion nr)))
  check "S4 normal, newer, download failed: new-beta line" (surfaceFor (mv gN) { mvProgress = ProgressFailed "x" } == SurfaceLine (LineNewBeta (nrVersion nr)))
  check "S5 notice line" (surfaceFor (mv gNotice) == SurfaceLine (LineNotice (addDays 90 d0) NotStaged))
  check "S6 notice line with an update staged" (surfaceFor (mv gNotice) { mvProgress = stagedP } == SurfaceLine (LineNotice (addDays 90 d0) StagedNextStart))
  check "S7 staged but auto off: not promised" (surfaceFor (mv gNotice) { mvProgress = stagedP, mvAutoUpdate = False } == SurfaceLine (LineNotice (addDays 90 d0) NotStaged))
  check "S8 grace line" (surfaceFor (mv gGrace) == SurfaceLine (LineGrace (addDays 90 d0) (addDays 103 d0) NotStaged))
  check "S9 dismiss hides notice" (surfaceFor (mv gNotice) { mvDismissed = True } == SurfaceNone)
  check "S10 dismiss hides grace" (surfaceFor (mv gGrace) { mvDismissed = True } == SurfaceNone)
  check "S11 dismiss does NOT hide update-only" (surfaceFor (mv gEnd) { mvDismissed = True } == SurfaceUpdateOnly (PastGrace (addDays 103 d0)))
  check "S12 required update is update-only" (surfaceFor (mv gReq) == SurfaceUpdateOnly (BelowOldestAllowed (v "2027.1.1")))
  check "S13 just-updated line in normal phase" (surfaceFor (mv g0) { mvJustUpdated = Just upd } == SurfaceLine (LineUpdated (v "2026.12.1") "Faster login." (Just "https://updates.example.invalid/beta/notes")))
  check "S14 expiry line outranks just-updated" (surfaceFor (mv gNotice) { mvJustUpdated = Just upd } == SurfaceLine (LineNotice (addDays 90 d0) NotStaged))
  check "S15 only update-only is modal" (surfaceIsModal (surfaceFor (mv gEnd)) && not (surfaceIsModal (surfaceFor (mv gGrace))))

  -- ---------------------------------------------------------------- commands and clicks, over a grid of views
  let gates = [g0, gN, gNotice, gGrace, gEnd, gReq]
      progresses = [ProgressIdle, ProgressFetching 5 10, ProgressFailed "x", ProgressRefused "x", stagedP]
      views = [ MenuView g auto p ju dis defaultDownloadPage held
              | g <- gates, auto <- [True, False], p <- progresses, ju <- [Nothing, Just upd], dis <- [False, True], held <- [False, True] ]
      idsOf cs = [ i | c <- cs, i <- case c of
                                       Button i _ -> [i]
                                       TextButton i _ _ _ _ -> [i]
                                       _ -> [] ]
      labelsOf cs = [ l | c <- cs, l <- case c of
                                          Button _ l -> [l]
                                          TextButton _ l _ _ _ -> [l]
                                          BeginWindow l -> [l]
                                          _ -> [] ]
      begins cs = length [ () | BeginWindow _ <- cs ]
      ends cs = length [ () | EndWindow <- cs ]
      titles cs = [ t | BeginWindow t <- cs ]
      band = [betaIdMin .. betaIdMax] :: [Word32]
  forM_ (zip [0 :: Int ..] views) $ \(k, view) -> do
    let cs = betaMenuCommands 1280 720 view
        s = surfaceFor view
        tag = "C[" ++ show k ++ "] "
    case s of
      SurfaceNone -> check (tag ++ "no surface draws nothing") (null cs)
      SurfaceLine _ -> check (tag ++ "line: one window ##hs_betaline") (begins cs == 1 && ends cs == 1 && titles cs == [betaLineWindowTitle])
      SurfaceUpdateOnly _ -> check (tag ++ "update-only: one window ##hs_betagate") (begins cs == 1 && ends cs == 1 && titles cs == [betaGateWindowTitle])
    check (tag ++ "every id in the 62000-62019 band") (all (\i -> i >= betaIdMin && i <= betaIdMax) (idsOf cs))
    check (tag ++ "ids unique") (nub (idsOf cs) == idsOf cs)
    check (tag ++ "every label fits the 127-byte FFI field") (all (\l -> BS.length (TE.encodeUtf8 l) <= 127) (labelsOf cs))
    -- every drawn id does something, and no undrawn id does anything (stale clicks are ignored)
    forM_ band $ \i -> do
      let acts = betaActionsFor view [ButtonClicked i]
      check (tag ++ "id " ++ show i ++ " acts iff drawn") (null acts == (i `notElem` idsOf cs))
    check (tag ++ "install button only when staged with auto on, on a line only when held")
          ((idGateInstall `elem` idsOf cs) == (mvAutoUpdate view && isStaged (mvProgress view) && case s of
              SurfaceUpdateOnly _ -> True
              SurfaceLine (LineUpdated _ _ _) -> False
              SurfaceLine _ -> mvHeld view
              SurfaceNone -> False))
    check (tag ++ "non-click events ignored") (null (betaActionsFor view [CheckboxToggled idLineLink True, TextChanged idGateQuit]))
  -- specific clicks
  let notice = mv gNotice
  check "A1 dismiss" (betaActionsFor notice [ButtonClicked idLineDismiss] == [ActDismiss])
  check "A2 update-here opens the download page" (betaActionsFor notice [ButtonClicked idLineLink] == [ActOpenUrl defaultDownloadPage])
  check "A3 what-changed opens the notes" (betaActionsFor (mv g0) { mvJustUpdated = Just upd } [ButtonClicked idLineLink]
                                           == [ActOpenUrl "https://updates.example.invalid/beta/notes"])
  check "A4 stale quit on the line does nothing" (null (betaActionsFor notice [ButtonClicked idGateQuit]))
  check "A5 quit on update-only" (betaActionsFor (mv gEnd) [ButtonClicked idGateQuit] == [ActQuit])
  check "A6 install only when staged" (null (betaActionsFor (mv gEnd) [ButtonClicked idGateInstall])
                                       && betaActionsFor (mv gEnd) { mvProgress = stagedP } [ButtonClicked idGateInstall] == [ActInstallNow])
  check "A7 install refused with auto off even if staged" (null (betaActionsFor (mv gEnd) { mvProgress = stagedP, mvAutoUpdate = False } [ButtonClicked idGateInstall]))
  -- a held update (cancelled, or failed twice) keeps its notice and its button
  let heldV g = (mv g) { mvProgress = stagedP, mvHeld = True }
      textsOf view = T.concat [ t | ColorText t _ _ _ <- betaMenuCommands 1280 720 view ]
  check "H1 held, no date to show: the ready line" (surfaceFor (heldV gN) == SurfaceLine (LineReady (nrVersion nr)))
  check "H2 held, no manifest this launch: still the ready line" (surfaceFor (heldV g0) == SurfaceLine (LineReady (nrVersion nr)))
  check "H3 staged and not held: nothing to click, it installs by itself" (surfaceFor (heldV gN) { mvHeld = False } == SurfaceNone)
  check "H4 the button on the ready line installs" (betaActionsFor (heldV gN) [ButtonClicked idGateInstall] == [ActInstallNow])
  check "H5 held on the notice and grace lines: the button, no link" (and
    [ betaActionsFor (heldV g) [ButtonClicked idGateInstall] == [ActInstallNow] && null (betaActionsFor (heldV g) [ButtonClicked idLineLink])
    | g <- [gNotice, gGrace] ])
  check "H6 held: the line never promises the next start" (not (any (\g -> "next time" `T.isInfixOf` textsOf (heldV g)) [gN, gNotice, gGrace])
    && "next time" `T.isInfixOf` textsOf (heldV gNotice) { mvHeld = False })
  check "H7 held with automatic updates off: the link to the page, no button"
    (surfaceFor (heldV gN) { mvAutoUpdate = False } == SurfaceLine (LineNewBeta (nrVersion nr)))
  check "H8 dismiss hides the ready line" (surfaceFor (heldV gN) { mvDismissed = True } == SurfaceNone)
  -- a file that failed its checks (12-23): said in plain words, with or without a manifest this launch
  let refusedV g = (mv g) { mvProgress = ProgressRefused "zq-why" }
  check "R10 refused: its own line, newer version known or not" (all (\g -> surfaceFor (refusedV g) == SurfaceLine LineRefused) [g0, gN])
  check "R11 refused: the text says deleted and nothing installed, never the reason" (let t = textsOf (refusedV g0) in
    "was deleted" `T.isInfixOf` t && "Nothing was installed" `T.isInfixOf` t && not ("zq-why" `T.isInfixOf` t))
  check "R12 refused: the link opens the download page, no install button" (betaActionsFor (refusedV g0) [ButtonClicked idLineLink] == [ActOpenUrl defaultDownloadPage]
    && null (betaActionsFor (refusedV g0) [ButtonClicked idGateInstall]))
  check "R13 a failed download without a newer version stays quiet" (surfaceFor (mv g0) { mvProgress = ProgressFailed "x" } == SurfaceNone)
  check "R14 dismiss hides it; an expiry date outranks it" (surfaceFor (refusedV g0) { mvDismissed = True } == SurfaceNone
    && surfaceFor (refusedV gNotice) == SurfaceLine (LineNotice (addDays 90 d0) NotStaged))
  check "A8 page on update-only" (betaActionsFor (mv gEnd) [ButtonClicked idGatePage] == [ActOpenUrl defaultDownloadPage])
  check "A9 the line's text says the expiry date" (any (\c -> case c of ColorText t _ _ _ -> "expires on 7 March 2027" `T.isInfixOf` t; _ -> False)
                                                  (betaMenuCommands 1280 720 notice))
  check "A10 renderDate" (renderDate (fromGregorian 2027 3 6) == "6 March 2027")
  check "A11 a narrow window still has a sane width" (any (\c -> case c of SetWindowSizeAlways w _ -> w >= 240; _ -> False)
                                                     (betaMenuCommands 200 300 notice))

  -- ---------------------------------------------------------------- 2026-12-20: the "Get it" link that opened nothing
  -- The caller logged "opened <url>" whatever the launch did, so a launch that started no browser looked fine in the
  -- log. openLinkLogLine takes the launcher, so a failing one is injected here. Monad = Maybe: a launcher that
  -- answers Nothing turns the whole result into Nothing, which shows whether it ran at all.
  let page = defaultDownloadPage
      failingL, okL, notCalled :: String -> Maybe (Either String ())
      failingL _ = Just (Left "Windows error 2 (file not found), code 1, hInstApp 2")
      okL _ = Just (Right ())
      notCalled _ = Nothing
      -- today's (pre-fix) caller: launch, ignore the answer, log "opened"
      todaysShape :: (String -> Maybe (Either String ())) -> T.Text -> Maybe String
      todaysShape launch u = launch (T.unpack u) >> pure ("opened " ++ T.unpack u)
      saysNotOpened r = case r of
        Just l -> "link not opened: Windows error 2" `isPrefixOf` l && T.unpack page `isInfixOf` l
        Nothing -> False
  check "L1 a failing launcher logs 'link not opened' + why + the url" (saysNotOpened (openLinkLogLine failingL page))
  check "L2 a launcher that worked logs 'opened <url>'" (openLinkLogLine okL page == Just ("opened " ++ T.unpack page))
  check "L3 a non-https link is refused before any launch" (openLinkLogLine notCalled "http://opengirlviewer.com/"
                                                             == Just "link not opened: not https")
  check "L4 NEG: today's shape with the same failing launcher fails L1 (it says opened)"
        (not (saysNotOpened (todaysShape failingL page)) && todaysShape failingL page == Just ("opened " ++ T.unpack page))
  -- The update-only window shows the page's address as copyable text (a dead launcher strands nobody); every
  -- surface uses real buttons, not text links.
  let pageBoxes cs = [ (i, t) | SelectableText i t _ _ <- cs ]
  forM_ (zip [0 :: Int ..] views) $ \(k, view) -> do
    let cs = betaMenuCommands 1280 720 view
        tag = "U[" ++ show k ++ "] "
    check (tag ++ "real buttons, no text links") (null [ () | TextButton {} <- cs ])
    check (tag ++ "update-only shows the page as copyable text; a line does not")
          (pageBoxes cs == (if surfaceIsModal (surfaceFor view) then [(idGateUrlText, mvPage view)] else []))
  let longPage = "https://opengirlviewer.com/" <> T.replicate 120 "a"
      longCs = betaMenuCommands 1280 720 (mv gEnd) { mvPage = longPage }
  check "U1 an address over 127 bytes is shown whole as text, not cut short in the copy box"
        (null (pageBoxes longCs) && any (\c -> case c of ColorText t _ _ _ -> t == longPage; _ -> False) longCs)
  check "U2 the default page fits the copy box" (BS.length (TE.encodeUtf8 defaultDownloadPage) <= 127)
  check "U3 a click on the address box means nothing" (null (betaActionsFor (mv gEnd) [ButtonClicked idGateUrlText]))
  -- The stage word comes from Viewer.Release.releaseStage (Envy 12-20: a beta build flips ONE value). B1: the line
  -- uses it. B2 NEG: no window text over the whole grid says the OTHER stage word, so a hard-coded literal fails.
  check "B1 the new-version line uses the stage word" (any (\c -> case c of ColorText t _ _ _ -> ("A new " <> releaseStage <> " is available") `T.isInfixOf` t; _ -> False)
                                                        (betaMenuCommands 1280 720 (mv gN) { mvAutoUpdate = False }))
  let otherStage = if releaseStage == "alpha" then "beta" else "alpha"
      wordsOf t = T.words (T.map (\c -> if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else if c >= 'a' && c <= 'z' then c else ' ') t)
      personTexts cs = [ t | c <- cs, t <- case c of
                                             UIText x -> [x]
                                             ColorText x _ _ _ -> [x]
                                             Button _ x -> [x]
                                             _ -> [] ]
      saysOther cs = any (\t -> otherStage `elem` wordsOf t) (personTexts cs)
  check "B2 NEG no window text says the other stage word" (not (any (saysOther . betaMenuCommands 1280 720) views))
  check "B3 the stage word itself is said (B2 reads real text)" (any (\vw -> releaseStage `elem` concatMap wordsOf (personTexts (betaMenuCommands 1280 720 vw))) views)
  check "B4 POS plant: B2's reader catches a hard-coded other word" (saysOther [ColorText ("This " <> T.toTitle otherStage <> " expires.") 1 1 1])

  -- ---------------------------------------------------------------- state file
  let st = Staged (v "2027.1.10.12.0") goodSha 123456 "Faster login." (Just "https://updates.example.invalid/beta/notes") 1 True
      full = UpdateState (Just st) (Just upd { upShown = True }) (Just (v "2026.12.20")) (Just (ours, fromGregorian 2027 4 6))
                         (Just (v "2027.1.10", fromGregorian 2027 1 12))
  check "F1 round trip" (parseUpdateState (renderUpdateState full) == full)
  check "F2 empty round trip" (parseUpdateState (renderUpdateState emptyUpdateState) == emptyUpdateState)
  check "F3 garbage is empty" (parseUpdateState "\0\1\2 not=a=state\nstaged_version=" == emptyUpdateState)
  let badSha = T.replace ("staged_sha256=" <> goodSha) "staged_sha256=../../evil" (renderUpdateState full)
  check "F4 a bad staged field drops only the staged block" (parseUpdateState badSha == full { usStaged = Nothing })
  check "F5 negative attempts read as 0" (fmap stAttempts (usStaged (parseUpdateState (T.replace "staged_attempts=1" "staged_attempts=-5" (renderUpdateState full)))) == Just 0)
  check "F6 newline in notes cannot inject a key" (
    let s2 = full { usStaged = Just st { stNotes = "x\nskipped_version=9999" }, usSkipped = Nothing }
    in usSkipped (parseUpdateState (renderUpdateState s2)) == Nothing)
  check "F7 http notes url in the file dropped" (fmap stNotesUrl (usStaged (parseUpdateState (T.replace "https://updates.example.invalid/beta/notes" "http://x/" (renderUpdateState full { usUpdated = Nothing })))) == Just Nothing)
  check "F8 CRLF file reads" (parseUpdateState (T.replace "\n" "\r\n" (renderUpdateState full)) == full)

  -- ---------------------------------------------------------------- download and start decisions
  let newer = nr                                              -- 2027.01.10.12.00 > ours
      stSame = Staged (nrVersion newer) (nrSha256 newer) (nrSize newer) "" Nothing 0 False
  check "D1 no manifest newest" (decideDownload ours True emptyUpdateState Nothing == NoNewer)
  check "D2 newest not newer" (decideDownload (v "2028.1.1") True emptyUpdateState (Just newer) == NoNewer)
  check "D3 auto off" (decideDownload ours False emptyUpdateState (Just newer) == AutoOff)
  check "D4 skipped version" (decideDownload ours True emptyUpdateState { usSkipped = Just (nrVersion newer) } (Just newer) == SkippedVersion)
  check "D5 already staged" (decideDownload ours True emptyUpdateState { usStaged = Just stSame } (Just newer) == AlreadyStaged)
  check "D6 staged with another hash: fetch again" (decideDownload ours True emptyUpdateState { usStaged = Just stSame { stSha256 = T.replicate 64 "b" } } (Just newer) == Fetch newer)
  check "D7 fetch" (decideDownload ours True emptyUpdateState (Just newer) == Fetch newer)
  check "D8 skipped is only that version" (decideDownload ours True emptyUpdateState { usSkipped = Just (v "2027.1.9") } (Just newer) == Fetch newer)
  check "T1 nothing staged" (decideAtStart ours True False emptyUpdateState == StartNormally)
  check "T2 staged, first start: run installer" (decideAtStart ours True False emptyUpdateState { usStaged = Just stSame } == StartRunInstaller stSame)
  check "T3 staged, one attempt: run again" (decideAtStart ours True False emptyUpdateState { usStaged = Just stSame { stAttempts = 1 } } == StartRunInstaller stSame { stAttempts = 1 })
  check "T4 failed twice: held, not started by itself, still downloaded" (
    decideAtStart ours True False emptyUpdateState { usStaged = Just stSame { stAttempts = 2 } } == StartHeld stSame { stAttempts = 2 })
  check "T5 auto off: the installer waits" (decideAtStart ours False False emptyUpdateState { usStaged = Just stSame } == StartNormally)
  check "T6 we now run it: updated line, staged cleared" (
    decideAtStart (nrVersion newer) True False emptyUpdateState { usStaged = Just stSame { stNotes = "n" } }
      == StartAfterUpdate emptyUpdateState { usUpdated = Just (Updated (nrVersion newer) "n" Nothing False) })
  check "T7 newer than staged also counts as updated" (case decideAtStart (v "2028.1.1") True False emptyUpdateState { usStaged = Just stSame } of
                                                          StartAfterUpdate _ -> True; _ -> False)
  check "T9 another OpenGirl open: the installer waits, the attempt is not counted" (
    decideAtStart ours True True emptyUpdateState { usStaged = Just stSame { stAttempts = 1 } } == StartWaitForOthers stSame { stAttempts = 1 })
  check "T10 another OpenGirl open but we already run it: updated" (case decideAtStart (nrVersion newer) True True emptyUpdateState { usStaged = Just stSame } of
                                                                      StartAfterUpdate _ -> True; _ -> False)
  check "T11 another OpenGirl open, failed twice: held" (case decideAtStart ours True True emptyUpdateState { usStaged = Just stSame { stAttempts = 2 } } of
                                                           StartHeld _ -> True; _ -> False)
  check "T8 after update even with auto off" (case decideAtStart (nrVersion newer) False False emptyUpdateState { usStaged = Just stSame } of
                                                 StartAfterUpdate _ -> True; _ -> False)

  -- ---------------------------------------------------------------- how the last launch ended (Envy 2026-12-21)
  let launchedN n = emptyUpdateState { usStaged = Just stSame { stAttempts = n, stLaunched = True } }
      after n = emptyUpdateState { usStaged = Just stSame { stAttempts = n, stLaunched = False } }
      settle w = settleLaunch ours False w (launchedN 0)
  forM_ [ ("failed", Just "failed\r\n", (after 1, False))
        , ("installing (Setup died midway)", Just "installing\r\n", (after 1, False))
        , ("started (Setup died early)", Just "started\r\n", (after 1, False))
        , ("no file (Setup never got going)", Nothing, (after 1, False))
        , ("an empty file", Just "", (after 1, False))
        , ("an unknown word", Just "finished\r\n", (after 1, False))
        , ("half a word", Just "cancel", (after 1, False))
        , ("done, but we are still the old version", Just "done\r\n", (after 1, False))
        , ("cancelled: held at once", Just "cancelled\r\n", (after maxInstallAttempts, False))
        , ("blocked: not counted, not started again right away", Just "blocked\r\n", (after 0, True)) ] $ \(name, w, want) ->
    check ("R " ++ name) (settle w == want)
  check "R Setup still runs: not read yet, not started again" (settleLaunch ours True (Just "installing\r\n") (launchedN 1) == (launchedN 1, True))
  check "R nothing was launched: an old word is ignored" (settleLaunch ours False (Just "failed\r\n") (after 1) == (after 1, False))
  check "R we run the new version: nothing counted, whatever the word" (all (\w -> settleLaunch (nrVersion newer) False w (launchedN 1) == (launchedN 1, False))
                                                                            [Nothing, Just "failed", Just "installing", Just "done"])
  check "R the launched mark survives the state file" (parseUpdateState (renderUpdateState (launchedN 1)) == launchedN 1
                                                       && parseUpdateState (renderUpdateState (after 1)) == after 1)
  -- Whole runs: one element per viewer start, True = that start launched Setup (and so did not open the menu).
  let runStarts rule word = go (emptyUpdateState { usStaged = Just stSame }) :: [Bool]
        where go us = let (us1, skipNow) = rule word us
                      in case decideAtStart ours True False us1 of
                           StartRunInstaller s | not skipNow -> True : go us1 { usStaged = Just s { stLaunched = True } }
                           _ -> False : go us1
      newRule = settleLaunch ours False
      -- today's 0.7.3 rule: the launch itself counts, whatever happened
      oldRule _ us = case usStaged us of
        Just s | stLaunched s -> (us { usStaged = Just s { stAttempts = stAttempts s + 1, stLaunched = False } }, False)
        _ -> (us, False)
      -- the rule without the "no word" case: nothing is counted
      noCountRule _ us = (us { usStaged = fmap (\s -> s { stLaunched = False }) (usStaged us) }, False)
  check "R run: Setup never gets going: two launches, then the menu opens every time" (take 5 (runStarts newRule Nothing) == [True, True, False, False, False])
  check "R run: it fails every time: the same" (take 5 (runStarts newRule (Just "failed")) == [True, True, False, False, False])
  check "R run: one cancel: the menu opens every time after it" (take 4 (runStarts newRule (Just "cancelled")) == [True, False, False, False])
  check "R run: always blocked: every second start opens the menu" (take 6 (runStarts newRule (Just "blocked")) == [True, False, True, False, True, False])
  check "R NEG the old rule starts Setup again after a cancel" (take 3 (runStarts oldRule (Just "cancelled")) == [True, True, False])
  check "R NEG without the no-word case OpenGirl never opens" (and (take 50 (runStarts noCountRule Nothing)))
  check "R a held update stays 'already staged', a newer one is fetched" (
    let heldS = after maxInstallAttempts
        newerStill = newer { nrVersion = v "2027.2.1", nrSha256 = T.replicate 64 "c" }
    in stagedHeld heldS && not (stagedHeld (after 1))
       && decideDownload ours True heldS (Just newer) == AlreadyStaged && decideDownload ours True heldS (Just newerStill) == Fetch newerStill)
  check "R the command line: small window, errors shown, the quoted result file" (
    installerCommandLine "C:\\Users\\A B\\updates\\setup_result.txt"
      == "/SILENT /NORESTART /UPDATERESULT=\"C:\\Users\\A B\\updates\\setup_result.txt\"")

  -- ---------------------------------------------------------------- signer pin
  let pin = SignerPin ["Envy Example LLC"] "Microsoft ID Verified CS"
      issuer = "Microsoft ID Verified CS EOC CA 01"
      accepted vd = vd == SignerAccepted || vd == SignerAcceptedRevocationUnreachable
  check "P1 pinned name + issuer accepted" (judge pin False VerifyOk "Envy Example LLC" issuer == SignerAccepted)
  -- [PINGUARD] an empty pin (the shipped default) must not download: the installer could only be refused afterwards.
  let emptyPin = SignerPin [] "Microsoft ID Verified CS"
      oldAuto settingsYes folderUsable = settingsYes && folderUsable          -- the formula before the guard
  gateCheck "G1 empty pin: not armed" (not (autoUpdateArmed True True emptyPin))
  gateCheck "G2 empty pin: a newer beta is line + link only, no download"
    (decideDownload ours (autoUpdateArmed True True emptyPin) emptyUpdateState (Just newer) == AutoOff)
  gateCheck "G3 NEG the old formula downloads under an empty pin (what the guard stops)"
    (decideDownload ours (oldAuto True True) emptyUpdateState (Just newer) == Fetch newer)
  gateCheck "G4 a pinned name still downloads" (decideDownload ours (autoUpdateArmed True True pin) emptyUpdateState (Just newer) == Fetch newer)
  gateCheck "G5 NEG a pinned name does not override settings off or an unusable folder"
    (not (autoUpdateArmed False True pin) && not (autoUpdateArmed True False pin))
  check "P2 NEG empty pin refuses everyone" (not (accepted (judge (SignerPin [] "Microsoft ID Verified CS") False VerifyOk "Envy Example LLC" issuer)))
  check "P3 NEG other signer" (not (accepted (judge pin False VerifyOk "Someone Else LLC" issuer)))
  check "P4 NEG name differs by case" (not (accepted (judge pin False VerifyOk "envy example llc" issuer)))
  check "P5 NEG other issuer" (not (accepted (judge pin False VerifyOk "Envy Example LLC" "Fake CA Microsoft ID Verified CS")))
  forM_ [False, True] $ \revUnknown ->
    forM_ p6Codes $ \code ->
      check (p6Name revUnknown code)
            (not (accepted (judge pin revUnknown code "Envy Example LLC" issuer)))
  -- [ITEM42 F4] revocation unreachable: a soft fail ONLY when the pin matches (pinned name + pinned issuer prefix)
  check "R1 revocation unreachable + the pin matches = accepted, and says so"
    (judge pin True VerifyOk "Envy Example LLC" issuer == SignerAcceptedRevocationUnreachable)
  check "R2 NEG revocation unreachable + empty pin (the shipped default) = REFUSED"
    (not (accepted (judge (SignerPin [] "Microsoft ID Verified CS") True VerifyOk "Envy Example LLC" issuer)))
  check "R3 NEG revocation unreachable + another subject = REFUSED" (not (accepted (judge pin True VerifyOk "Someone Else LLC" issuer)))
  check "R4 NEG revocation unreachable + another issuer = REFUSED"
    (not (accepted (judge pin True VerifyOk "Envy Example LLC" "Fake CA Microsoft ID Verified CS")))
  check "P7 codes" (map verifyCodeFromInt [0 .. 9] == [VerifyOk, VerifyUnsigned, VerifyBadDigest, VerifyUntrusted, VerifyExpired, VerifyRevoked, VerifyOther, VerifyUnsupported, VerifyNoSigner, VerifyOther])

  -- ---------------------------------------------------------------- SHA-256 (cbits/bg_sha256.c)
  h0 <- sha256Hex BS.empty
  check "H1 empty" (h0 == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
  h1 <- sha256Hex "abc"
  check "H2 abc" (h1 == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  h2 <- sha256Hex "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
  check "H3 448-bit" (h2 == "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1")
  h3 <- sha256Hex (BS8.replicate 1000000 'a')
  check "H4 a million a" (h3 == "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0")
  ctx <- newSha256
  forM_ (chunks 7 (BS8.replicate 1000000 'a')) (sha256Update ctx)
  h4 <- sha256FinalHex ctx
  check "H5 chunked == whole" (h4 == h3)
  hNeg <- sha256Hex "abd"
  check "H6 NEG one flipped byte changes the hash" (hNeg /= h1)

  -- ---------------------------------------------------------------- the installer check chain on a real file
  tmp <- newRunDir
  let path = tmp </> "beta-gate-selftest-installer.bin"
      body = BS.concat (replicate 3000 "not really an installer ")
  BS.writeFile path body
  hb <- sha256Hex body
  hf <- sha256File path
  check "I1 file hash == bytes hash" (hf == Right (fromIntegral (BS.length body), hb))
  r1 <- checkInstallerFile pin False path (fromIntegral (BS.length body) + 1) hb
  check "I2 NEG wrong size refused" (either ("size " `T.isPrefixOf`) (const False) r1)
  r2 <- checkInstallerFile pin False path (fromIntegral (BS.length body)) (T.replicate 64 "0")
  check "I3 NEG wrong sha256 refused" (either ("sha256 " `T.isPrefixOf`) (const False) r2)
  r3 <- checkInstallerFile pin False path (fromIntegral (BS.length body)) hb
  check "I4 NEG right size and hash, no OS-trusted signature: refused" (either ("signature check:" `T.isPrefixOf`) (const False) r3)
  r4 <- checkInstallerFile (SignerPin [""] "") False path (fromIntegral (BS.length body)) hb
  check "I5 NEG even a pin that names the empty signer refuses an unsigned file" (either (const True) (const False) r4)
  r5 <- checkInstallerFile pin False (tmp </> "beta-gate-selftest-missing.bin") 1 hb
  check "I6 missing file refused" (either ("read failed" `T.isPrefixOf`) (const False) r5)
  rep <- checkSignature False path
  when (srCode rep == VerifyOk) $ putStrLn "WARN the OS called a plain data file signed"
  check "I7 OS verdict on a plain file is not OK" (srCode rep /= VerifyOk)

  -- ---------------------------------------------------------------- [ITEM42 F3] verify + launch the SAME bytes
  -- The hold denies writers / renamers / deleters; every check reads through the held handle; the launch runs while
  -- the private copy is still held. NEG arms: each change attempt under the hold must fail, and a swap of the staged
  -- file must never reach the bytes launched.
  let blen = fromIntegral (BS.length body) :: Integer
      tryIO :: IO a -> IO (Either IOException a)
      tryIO = try
      writeOpen p = tryIO (withBinaryFile p ReadWriteMode (\_ -> pure ()))
      moved = path ++ ".moved"
  held <- withHeldFile path $ \hf -> do
    hh <- sha256Held hf
    w <- writeOpen path
    rn <- tryIO (renameFile path moved)
    rm <- tryIO (removeFile path)
    c1 <- checkHeldInstaller pin False hf (blen + 1) hb
    c2 <- checkHeldInstaller pin False hf blen (T.replicate 64 "0")
    c3 <- checkHeldInstaller pin False hf blen hb
    pure [ ("K2 held: size and sha256 read through the handle", hh == Right (blen, hb))
         , ("K3 NEG held: opening it for writing fails", isLeft w)
         , ("K4 NEG held: renaming it fails", isLeft rn)
         , ("K5 NEG held: deleting it fails", isLeft rm)
         , ("K6 NEG held check: wrong size refused", either ("size " `T.isPrefixOf`) (const False) c1)
         , ("K7 NEG held check: wrong sha256 refused", either ("sha256 " `T.isPrefixOf`) (const False) c2)
         , ("K8 NEG held check: right size and hash, no OS-trusted signature: refused"
           , either ("signature check:" `T.isPrefixOf`) (const False) c3) ]
  check "K1 a plain file can be held" (isRight held)
  forM_ (either (\_ -> replicate 7 ("K2-K8 not run: the hold failed", False)) id held) (uncurry check)
  _ <- tryIO (renameFile moved path)   -- puts the file back only if K4 failed
  wAfter <- writeOpen path
  check "K9 control: released, the same write-open works (K3 failed on the hold, not the file)" (isRight wAfter)
  busy <- withBinaryFile path ReadWriteMode (\_ -> withHeldFile path (\_ -> pure ()))
  check "K10 NEG a file another handle has open for writing cannot be held" (either ("hold refused" `T.isPrefixOf`) (const False) busy)

  -- The launch step (copy -> hold -> check -> launch under the hold). A hash-only check stands in for the signature
  -- (no signed installer on a test box); K17 runs the real chain and must refuse before the launch.
  let upd = tmp </> "beta-gate-selftest-updates"
      hashOnly hf = do
        r <- sha256Held hf
        pure (if r == Right (blen, hb) then Right () else Left ("hash" :: T.Text))
      noCopies = either (const True) null <$> tryIO (listDirectory (launchCopyRoot upd))
  createDirectoryIfMissing True upd
  lr <- withCheckedCopy upd path hashOnly $ \() copy -> do
    w <- writeOpen copy
    BS.writeFile path "swapped while the launch runs"
    seen <- sha256File copy
    pure (copy, isLeft w, seen)
  BS.writeFile path body
  let lrows = case lr of
        Left why -> replicate 3 ("K11-K13 not run: " ++ T.unpack why, False)
        Right (copy, wDenied, seen) ->
          [ ("K11 the launch gets a private copy in <updates>\\launch\\<n>\\, not the staged file"
            , copy /= path && takeDirectory (takeDirectory copy) == launchCopyRoot upd)
          , ("K12 NEG the copy is held while the launch runs (a write-open fails)", wDenied)
          , ("K13 NEG a swap of the staged file during the launch does not reach the copy", seen == Right (blen, hb)) ]
  forM_ lrows (uncurry check)
  wCopy <- either (\_ -> pure False) (\(copy, _, _) -> isRight <$> writeOpen copy) lr
  check "K14 control: the hold ends with the launch call (the copy opens for writing after it)" wCopy
  clearLaunchCopies upd
  cleared <- noCopies
  check "K15 clearLaunchCopies removes a finished launch's copy" cleared
  BS.writeFile path "the staged file was swapped before the launch step"
  ranSwap <- newIORef False
  rs <- withCheckedCopy upd path hashOnly (\() _ -> writeIORef ranSwap True)
  ranS <- readIORef ranSwap
  noS <- noCopies
  check "K16 NEG staged file swapped: refused, launch not run, no copy left" (rs == Left "hash" && not ranS && noS)
  BS.writeFile path body
  ranReal <- newIORef False
  rv <- withVerifiedInstaller pin False upd path blen hb (\_ _ -> writeIORef ranReal True)
  ranR <- readIORef ranReal
  noR <- noCopies
  check "K17 NEG real chain, unsigned: refused at the signature, launch not run, no copy left"
    (either ("signature check:" `T.isPrefixOf`) (const False) rv && not ranR && noR)
  removeFile path
  _ <- tryIO (removeDirectoryRecursive tmp)

  -- ---------------------------------------------------------------- [ITEM42 F2] the first Runtime store is forced
  -- BetaUpdate's continueWith steps, verbatim on RtMirror: evaluate the record, deep-force the fields, then
  -- atomicWriteIORefForced (Just rt0). HEAP (GHC.Exts.Heap, nothing forced by the check): the ref holds an evaluated
  -- Just with no thunk reachable. NEG: the pre-F2 plain atomicWriteIORef of a lazily built record MUST show a thunk,
  -- or the oracle does not discriminate.
  heapRef <- newIORef Nothing
  rt0 <- evaluate (RtMirror (ProgressStaged (v "2026.12.20.18.05")) Nothing emptyUpdateState Nothing (tmp </> "updates"))
  _ <- evaluate (force (case rt0 of RtMirror p m s u d -> (p, m, s, u, d)))
  atomicWriteIORefForced heapRef (Just rt0)
  pos <- readIORef heapRef
  posRoot <- rootIsConstr pos
  posThunks <- thunksIn pos
  negRef <- newIORef Nothing
  atomicWriteIORef negRef (Just (mkRtLazy (tmp </> "updates")))
  neg <- readIORef negRef
  negThunks <- thunksIn neg
  putStrLn ("HEAP F2 pos root=" ++ (if posRoot then "constr" else "NOT-constr") ++ " thunks=" ++ show posThunks
            ++ " | neg thunks=" ++ show negThunks)
  check "HP1 F2 forced first store: the ref holds an evaluated Just" posRoot
  check "HP2 F2 forced first store: no thunk reachable from the published record" (posThunks == 0)
  check "HP3 NEG a plain atomicWriteIORef of a lazily built record leaves a thunk (the oracle discriminates)" (negThunks > 0)

  n <- readIORef count
  fs <- readIORef failed
  pure (n, reverse fs)
  where
    isStaged p = case p of
      ProgressStaged _ -> True
      _ -> False
    chunks :: Int -> BS.ByteString -> [BS.ByteString]
    chunks k b
      | BS.null b = []
      | otherwise = let (a, rest) = BS.splitAt k b in a : chunks (k * 3 `mod` 9973 + 1) rest

-- | [ITEM42 F2] The Runtime fields BetaUpdate's first store deep-forces, with the same strictness. The real record
-- lives in Viewer.BetaUpdate, which this light exe cannot link (HTTP client + GUI); the store steps below are the
-- call site's, verbatim, through the same helper (Viewer.StrictPublish.atomicWriteIORefForced).
data RtMirror = RtMirror !Progress !(Maybe Manifest) !UpdateState !(Maybe Updated) !FilePath

-- | A new folder under the temp folder, for this run only. Two builds on one box run this program at the same time with
-- one shared temp folder: with fixed names one run's held installer file made the other fail (12-22, BoxName). createDirectory
-- fails when the folder exists, so two runs never get the same one. The run removes it at its end.
newRunDir :: IO FilePath
newRunDir = do
  base <- getTemporaryDirectory
  let go :: Int -> IO FilePath
      go n = do
        let dir = base </> ("beta-gate-selftest-" ++ show n)
        made <- try (createDirectory dir) :: IO (Either IOException ())
        case made of
          Right () -> pure dir
          Left e | n >= 1000 -> ioError e
                 | otherwise -> go (n + 1)
  go 1

-- | The pre-F2 shape for the NEG arm: a record built lazily under a lazy Just.
{-# NOINLINE mkRtLazy #-}
mkRtLazy :: FilePath -> RtMirror
mkRtLazy d = RtMirror (ProgressStaged (versionFromEpoch 0)) Nothing emptyUpdateState Nothing d

-- | Unevaluated closures reachable from a value, WITHOUT forcing anything (app/StrictPublishSelftest.hs's walk).
thunksIn :: a -> IO Int
thunksIn x0 = go [H.asBox x0] (0 :: Int) 0
  where
    go [] _ n = pure n
    go _ seen n | seen > 2000000 = pure n
    go (H.Box b : rest) seen n = do
      c <- H.getClosureData b
      case c of
        H.ThunkClosure{}                       -> go rest (seen + 1) (n + 1)
        H.APClosure{}                          -> go rest (seen + 1) (n + 1)
        H.SelectorClosure{}                    -> go rest (seen + 1) (n + 1)
        H.APStackClosure{}                     -> go rest (seen + 1) (n + 1)
        H.BlackholeClosure{ H.indirectee = i } -> go (i : rest) (seen + 1) n
        H.IndClosure{ H.indirectee = i }       -> go (i : rest) (seen + 1) n
        H.ConstrClosure{ H.ptrArgs = ps }      -> go (ps ++ rest) (seen + 1) n
        _                                      -> go rest (seen + 1) n

-- | True when the root (indirections followed) is an evaluated constructor.
rootIsConstr :: a -> IO Bool
rootIsConstr x0 = go (H.asBox x0) (0 :: Int)
  where
    go (H.Box b) d = do
      c <- H.getClosureData b
      case c of
        H.BlackholeClosure{ H.indirectee = i } | d < 16 -> go i (d + 1)
        H.IndClosure{ H.indirectee = i }       | d < 16 -> go i (d + 1)
        H.ConstrClosure{} -> pure True
        _                 -> pure False
