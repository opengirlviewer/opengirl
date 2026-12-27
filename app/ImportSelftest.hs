{-# LANGUAGE OverloadedStrings #-}

-- | [IMPORT] selftest (lane-IMPORT 2026-11-13). The real Viewer.ImportScan + Viewer.ImportApply against a
-- SYNTHETIC other-viewer data tree written here (every name and line is made up). Exit 0 = PASS.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Maybe (isJust, listToMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
  ( createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getCurrentDirectory
  , getTemporaryDirectory, listDirectory, removePathForcibly, setCurrentDirectory )
import System.Environment (setEnv, unsetEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, stdout)
import System.IO.Error (isAlreadyExistsError)

import Viewer.GUI.ImportDialog
import Viewer.ImportApply
import Viewer.ImportScan
import Viewer.LaunchDisposition (LegacyCredentialAvailability(..), launchHasMenu, launchIsAttended, loginMenuHandoffFlag, resolveLaunchDisposition)
import Viewer.UITypes (UICmd(..), UIEvent(..))

secret :: Text
secret = "PLANTED-SECRET-7731"

w :: FilePath -> Text -> IO ()
w path txt = do
  createDirectoryIfMissing True (takeDirectory path)
  BS.writeFile path (TE.encodeUtf8 txt)

setting :: Text -> Text -> Text -> Text -> Text
setting key typ tag val = T.concat
  [ "    <key>", key, "</key>\n        <map>\n        <key>Backup</key>\n            <boolean>1</boolean>\n"
  , "        <key>Comment</key>\n            <string>sample</string>\n        <key>Type</key>\n"
  , "            <string>", typ, "</string>\n        <key>Value</key>\n            <", tag, ">", val, "</", tag, ">\n"
  , "        </map>\n" ]

writeTree :: FilePath -> IO ()
writeTree base = do
  let root = base </> "Firestorm_x64"
      us = root </> "user_settings"
  w (us </> "settings.xml") (T.concat
    [ "<llsd>\n    <map>\n"
    , setting "RenderFarClip" "F32" "real" "192"
    , setting "UserLoginInfo" "LLSD" "string" secret
    , setting "FSSomeAuthToken" "String" "string" secret
    , "    <key>NestedCredentialStore</key>\n        <map>\n        <key>Value</key>\n            <map>\n"
    , "            <key>inner</key>\n                <string>", secret, "</string>\n            </map>\n        </map>\n"
    , setting "WindowWidth" "U32" "integer" "1920"
    , "    </map>\n</llsd>\n" ])
  w (us </> "stored_favorites.xml") (T.concat
    [ "<llsd>\n    <map>\n    <key>Sample Tester @ Second Life</key>\n        <array>\n"
    , "            <map>\n            <key>save_password</key>\n                <boolean>0</boolean>\n            </map>\n"
    , fav "Sample Park" "http://maps.secondlife.com/secondlife/Sample%20Region/128/64/30"
    , fav "Dock \233t\233" "http://maps.secondlife.com/secondlife/Second%20Place/10/250/2001"
    , fav "Broken" "not a link"
    , "        </array>\n"
    -- an account NAME with credential-like words in it: its bar must still come over
    , "    <key>Zed Cookietoken @ Second Life</key>\n        <array>\n"
    , "            <map>\n            <key>save_password</key>\n                <boolean>0</boolean>\n            </map>\n"
    , fav "Zed Spot" "http://maps.secondlife.com/secondlife/Zed%20Region/1/2/3"
    , "        </array>\n    </map>\n</llsd>\n" ])
  w (us </> "bin_conf.dat") (secret <> "\n")
  forM_ ["sample_tester", "other_resident", "sample_tester.othergrid"] $ \acct -> do
    let a = root </> acct
    w (a </> "settings_per_account.xml") (T.concat
      [ "<llsd>\n    <map>\n"
      , setting "DoNotDisturbModeResponse" "String" "string" "Busy right now (sample)."
      , setting "WebProfilePassword" "String" "string" secret
      , "    </map>\n</llsd>\n" ])
    w (a </> "teleport_history.txt") (T.concat
      [ "{'date':d\"2026-05-23T17:20:34.98Z\",'global_pos':[r259628,r256984,r1559.49],'slurl':'','title':'Sample Park, Sample Region'}\n"
      , "{'date':d\"2026-08-10T12:31:50.83Z\",'global_pos':[r217932,r229302,r23.2568],'slurl':'','title':'Bob\\'s Dock, with a comma, Second Place'}\n"
      , "{'date':d\"2026-11-05T05:25:56.42Z\",'global_pos':[r179017,r331974,r2003.63],'slurl':'hop://localhost/Third%20Place/75/196/2004','title':'Sky Box, Wrong Name'}\n"
      , "this line is broken on purpose\n" ])
    w (a </> "typed_locations.txt") ""
    w (a </> "conversation.log") "[1762300000] 0 0 0 Friend One| 00000000-0000-4000-8000-0000000000f1 00000000-0000-4000-8000-0000000000f2 Friend One|\n"
    w (a </> "Friend One.txt") "[2026/11/01 20:15]  Friend One: hello (sample)\n[2026/11/01 20:16]  Sample Tester: a message\n over two lines\n"
    w (a </> "Sample Group (group).txt") "[2026/11/03 21:00]  Friend Two: group line (sample)\n"
    w (a </> "chat.txt") "[2026/11/03 21:05]  Friend Two: nearby chat line (sample)\n"
    w (a </> "secret.dat") (secret <> "\n")
  -- C5: two .txt files whose NAMES say login data (never listed or copied as logs)
  w (root </> "sample_tester" </> "Session_Cookie.txt") (secret <> "\n")
  w (root </> "sample_tester" </> "API KEY.txt") (secret <> "\n")
  w (root </> "zed_cookietoken" </> "typed_locations.txt") ""
  -- a folder that is NOT an account (no per-account file in it): never offered, nothing in it touched
  w (root </> "not_an_account" </> "notes.txt") (secret <> "\n")
  w (root </> "not_an_account" </> "Cookies") (secret <> "\n")
  createDirectoryIfMissing True (root </> "logs")
  createDirectoryIfMissing True (root </> "empty_account")
  -- a second tree: one account, a far clip above our own slider's top
  let root2 = takeDirectory base </> "Roaming2" </> "Firestorm_x64"
  w (root2 </> "user_settings" </> "settings.xml") (T.concat
    [ "<llsd>\n    <map>\n", setting "RenderFarClip" "F32" "real" "1024", "    </map>\n</llsd>\n" ])
  w (root2 </> "far_clipper" </> "typed_locations.txt") ""
  where
    fav name slurl = T.concat
      [ "            <map>\n            <key>asset_id</key>\n                <uuid>00000000-0000-4000-8000-000000000001</uuid>\n"
      , "            <key>id</key>\n                <uuid>00000000-0000-4000-8000-0000000000a1</uuid>\n"
      , "            <key>name</key>\n                <string>", name, "</string>\n"
      , "            <key>slurl</key>\n                <string>", slurl, "</string>\n            </map>\n" ]

-- | Every regular file under a folder.
walk :: FilePath -> IO [FilePath]
walk dir = do
  names <- listDirectory dir
  fmap concat $ forM names $ \n -> do
    let p = dir </> n
    isDir <- doesDirectoryExist p
    if isDir then walk p else pure [p]

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  failures <- newIORef (0 :: Int)
  printed <- newIORef ([] :: [Text])
  let say t = modifyIORef' printed (t :) >> putStrLn (T.unpack t) >> hFlush stdout
      check name ok = do
        say ((if ok then "PASS " else "FAIL ") <> name)
        unless ok (modifyIORef' failures (+ 1))
  top <- newRunDir
  let src = top </> "Roaming"
      out = top </> "ours"
      out2 = top </> "ours_nospace"
  writeTree src
  createDirectoryIfMissing True out
  createDirectoryIfMissing True out2
  BS.writeFile (out </> "tp_history.txt") "Home Region|1.0|2.0|3.0|12:00\r\n"
  BS.writeFile (out </> "preferences.txt") "DrawDistance=64.0\r\nShowTimestamps=True\r\n"

  -- unit checks
  check "credentialKey names" (all credentialKey ["UserLoginInfo", "UserLoginInfoCmdLine", "save_password", "FSSomeAuthToken", "SessionCookie", "x_credential"]
                               && not (any credentialKey ["RenderFarClip", "DoNotDisturbModeResponse", "InstantMessageLogPath"]))
  check "deniedFile .dat" (deniedFile "a\\bin_conf.dat" && deniedFile "X.DAT" && not (deniedFile "chat.txt"))
  check "C5 + D2 + D5 + D6 credentialNamedFile, held back (D5: a lower->Upper change and a letter<->digit change also end a word: SessionCookie, key2, AuthToken, myLogin2; D6: so do two capitals when the second is followed by a lower-case letter: APIKey, OAuthToken, MyAPIKeys, and the D5 pieces still count: KEYs): password / passwd / credential anywhere in the name; key, token, session, login, secret, cookie (+ s) as WHOLE WORDS, any case (\"Sessions with Bob.txt\" is held: \"sessions\" is a whole word)"
    (all credentialNamedFile ["Session_Cookie.txt", "API KEY.txt", "my_passwords.txt", "auth_token.txt", "login.txt", "Secret notes.txt", "passwd.txt", "x_credential.txt", "Sessions with Bob.txt", "my-keys.txt", "COOKIES.TXT", "old tokens (2).txt", "SessionCookie.txt", "key2.txt", "AuthToken.dat", "myLogin2.txt", "KEYS.txt", "APIKey.txt", "OAuthToken.txt", "MyAPIKeys.txt", "KEYs.txt"])
  check "D2 + D5 + D6 credentialNamedFile, NOT held back: a name that only CONTAINS a short word (Mikey, Keyla, monkey, Tokenizer, MonkeyBusiness; KEYNOTE = a run of capitals is one word, Keynote), and ordinary log names"
    (not (any credentialNamedFile ["Mikey.txt", "Keyla Resident.txt", "monkey business.txt", "Tokenizer.txt", "MonkeyBusiness.txt", "KEYNOTE.txt", "Keynote.txt", "Loginov Resident.txt", "chat.txt", "conversation.log", "Friend One.txt", "Sample Group (group).txt"]))
  check "C1 opt-out value: \"0\", \"0 \", \" 0\", blanks + tab = off; unset, empty, \"1\", \"00\", \"off\", \"0 1\" = on"
    (all (importOptedOut . Just) ["0", "0 ", " 0", " 0 \t"]
     && not (any importOptedOut [Nothing, Just "", Just "1", Just "00", Just "off", Just "0 1"]))
  datRead <- readDataFile (src </> "Firestorm_x64" </> "user_settings" </> "bin_conf.dat")
  check "readDataFile refuses .dat" (datRead == Nothing)
  check "parseSlurl" (parseSlurl "hop://localhost/Third%20Place/75/196/2004" == Just ("Third Place", 75, 196, 2004))

  -- scan
  scan <- scanOtherViewers src
  let accts = allAccounts scan
      names = map (faFolder . snd) accts
  check "one viewer, four accounts (empty folder dropped; a folder with no per-account file is not an account)"
    (length (scViewers scan) == 1 && names == ["other_resident", "sample_tester", "sample_tester.othergrid", "zed_cookietoken"])
  scan2 <- scanOtherViewers (top </> "Roaming2")
  check "a far clip above our slider's top comes over as 512"
    ([ (stOurKey s, stValue s) | (_, a) <- allAccounts scan2, s <- faSettings a ] == [("DrawDistance", "512.0")])
  case accts of
    [(_, other), (_, st), (_, stGrid), (_, zed)] -> do
      check "favorites: an account name with credential-like words in it keeps its bar"
        (map frName (faFavs zed) == ["Zed Spot"] && map frRegion (faFavs zed) == ["Zed Region"] && null (faLogs zed))
      check "login name from the folder name" (faLoginName st == "Sample Tester" && faLoginName other == "Other Resident")
      check "grid from the folder name" (faGrid stGrid == "othergrid" && faGrid st == "")
      check "4 log files, history + typed locations + .dat not among them"
        (map lfName (faLogs st) == ["chat.txt", "conversation.log", "Friend One.txt", "Sample Group (group).txt"])
      check "C5 two login-data-named .txt files: not among the logs, counted in that account's note only"
        (not (any (credentialNamedFile . T.unpack . lfName) (concatMap (faLogs . snd) accts))
         && any ("2 files are not brought over" `T.isInfixOf`) (faNotes st)
         && not (any ("not brought over" `T.isInfixOf`) (faNotes other)))
      check "3 history rows, 1 bad line" (length (faTp st) == 3 && faTpBad st == 1)
      case faTp st of
        [r1, r2, r3] -> do
          check "C1 empty link: title region, global mod 256, approximate"
            (tpRegion r1 == "Sample Region" && tpX r1 == 44 && tpY r1 == 216 && tpApprox r1)
          check "escaped quote + commas in the title: region = after the last comma" (tpRegion r2 == "Second Place" && tpX r2 == 76)
          check "C1 link present: link's region and coordinates win, exact"
            (tpRegion r3 == "Third Place" && tpX r3 == 75 && tpY r3 == 196 && tpZ r3 == 2004 && not (tpApprox r3))
        _ -> check "history rows shape" False
      check "favorites: 2 of 3 (broken link dropped), bar order, owner matched to both grids' folders"
        (map frName (faFavs st) == ["Sample Park", "Dock \233t\233"] && map frRegion (faFavs st) == ["Sample Region", "Second Place"]
         && null (faFavs other) && length (faFavs stGrid) == 2)
      check "settings rows" (map (\s -> (stOurKey s, stValue s)) (faSettings st)
                              == [("DrawDistance", "192.0"), ("BusyMessage", "Busy right now (sample).")])
    _ -> check "account shape" False
  check "C3 the planted secret is not in the scan result" (not (secret `T.isInfixOf` T.pack (show scan)))

  -- apply: everything ticked
  let allTicks = Set.fromList [ Tick i k | i <- [0 .. length accts - 1], k <- [minBound .. maxBound] ]
      env dir free = ImportEnv dir (pure free) "selftest"
  summary <- applyImport (env out (Just (100 * 1024 * 1024 * 1024))) scan allTicks
  forM_ (isLines summary) (\l -> say ("  | " <> l))
  tp <- BS.readFile (out </> "tp_history.txt")
  check "history: 3 imported places in front (oldest first), ours kept last"
    (BS8.lines tp == [ "Sample Region|44.0|216.0|1559.49|17:20\r", "Second Place|76.0|182.0|23.2568|12:31\r"
                     , "Third Place|75.0|196.0|2004.0|05:25\r", "Home Region|1.0|2.0|3.0|12:00\r" ])
  prefs <- BS.readFile (out </> "preferences.txt")
  check "preferences: replaced, kept, added"
    (BS8.lines prefs == ["DrawDistance=192.0\r", "ShowTimestamps=True\r", "BusyMessage=Busy right now (sample).\r"])
  favs <- BS.readFile (out </> "favorites.txt")
  check "favorites.txt: 3 rows, tab separated, UTF-8" (length (BS8.lines favs) == 3 && "Sample Park\tSample Region\t128.0\t64.0\t30.0" `BS.isPrefixOf` favs
                                                 && TE.encodeUtf8 "Dock \233t\233\tSecond Place\t" `BS.isInfixOf` favs
                                                 && "Zed Spot\tZed Region\t1.0\t2.0\t3.0" `BS.isInfixOf` favs)
  prefill <- readImportPrefill out
  check "login name pre-fill = first ticked account, name only" (prefill == "Other Resident")
  copied <- doesFileExist (out </> "imported_logs" </> "Firestorm" </> "sample_tester" </> "Friend One.txt")
  noDat <- not <$> doesFileExist (out </> "imported_logs" </> "Firestorm" </> "sample_tester" </> "secret.dat")
  srcLog <- BS.readFile (src </> "Firestorm_x64" </> "sample_tester" </> "Friend One.txt")
  dstLog <- if copied then BS.readFile (out </> "imported_logs" </> "Firestorm" </> "sample_tester" </> "Friend One.txt") else pure ""
  check "logs copied as they are (byte equal), no .dat copied" (copied && noDat && srcLog == dstLog)
  seen <- importSeen out
  check "seen marker written" seen

  -- C3: the secret is in NO output file and in nothing printed
  files <- walk out
  hits <- fmap concat $ forM files $ \f -> do
    bytes <- BS.readFile f
    pure [ f | TE.encodeUtf8 secret `BS.isInfixOf` bytes ]
  check ("C3 planted secret in no output file (" <> T.pack (show (length files)) <> " files read)") (null hits)
  forM_ hits (\f -> say ("  secret found in " <> T.pack f))

  -- second run: nothing new
  summary2 <- applyImport (env out (Just (100 * 1024 * 1024 * 1024))) scan allTicks
  tpAgain <- BS.readFile (out </> "tp_history.txt")
  favsAgain <- BS.readFile (out </> "favorites.txt")
  prefsAgain <- BS.readFile (out </> "preferences.txt")
  forM_ (isLines summary2) (\l -> say ("  2nd | " <> l))
  check "second run: history unchanged" (tpAgain == tp)
  check "second run: favorites unchanged (a non-ASCII name matches its own line)" (favsAgain == favs)
  check "second run: preferences unchanged" (prefsAgain == prefs)
  check "second run: no log copied again" (any ("0 copied, 12 already there" `T.isInfixOf`) (isLines summary2))

  -- C4: too little free space = no log copied, the rest still done
  summary3 <- applyImport (env out2 (Just 1000)) scan allTicks
  noFolder <- not <$> doesDirectoryExist (out2 </> "imported_logs")
  tp3 <- doesFileExist (out2 </> "tp_history.txt")
  check "C4 too little space: no log folder, reason reported, other steps done"
    (noFolder && tp3 && any ("NOT copied" `T.isInfixOf`) (isLines summary3))
  check "C4 logsFit" (logsFit 10 Nothing && logsFit 0 (Just 0) && not (logsFit 10 (Just (logReserveBytes + 9))) && logsFit 10 (Just (logReserveBytes + 10)))
  check "defaultTicks drops logs that do not fit, keeps the rest"
    (let d = defaultTicks False scan (Just 1000) in not (any (\(Tick _ k) -> k == KLogs) (Set.toList d)) && Set.member (Tick 1 KTp) d)
  -- S1: the settings row is ticked only on a fresh install (no preferences file of our own yet)
  let settingsTicks own = length [ () | Tick _ KSettings <- Set.toList (defaultTicks own scan Nothing) ]
  check "S1 settings start ticked on a fresh install only (our own preferences exist = unticked)"
    (settingsTicks False == 1 && settingsTicks True == 0)
  -- C4: an error while looking for our own preferences answers True = the settings row starts unticked
  let ownWith = top </> "own_with"
      ownWithout = top </> "own_without"
  createDirectoryIfMissing True ownWithout
  w (ownWith </> "preferences.txt") "DrawDistance=64.0\r\n"
  ownA <- ownPreferencesExist ownWith
  ownB <- ownPreferencesExist ownWithout
  ownErr <- ownPreferencesExistWith (\_ -> ioError (userError "planted probe failure")) ownWithout
  check "C4 ownPreferencesExist: file there = True, not there = False, a probe that throws = True (settings start unticked)"
    (ownA && not ownB && ownErr && settingsTicks ownErr == 0 && settingsTicks ownB == 1)
  -- S3: an account past the 100 that are drawn is never ticked, and the window says how many are left out
  let big = ScanResult [ FoundViewer "Many" "nowhere" (take (maxAccounts + 3) (cycle (map snd (allAccounts scan)))) ]
      bigTicks = defaultTicks False big Nothing
      bigCmds = renderImportDialog 800 1 ImportChoose (Just (big, Nothing, False)) bigTicks False Nothing
  check "S3 accounts past the 100 drawn: no tick, and a line says 3 more are not brought over"
    (not (Set.null bigTicks) && all (\(Tick i _) -> i < maxAccounts) (Set.toList bigTicks)
     && any (\c -> case c of { ColorText t _ _ _ -> "3 more accounts are not shown" `T.isInfixOf` t; _ -> False }) bigCmds)
  -- D1: Import / Skip / Close are in a footer OUTSIDE the list that scrolls, and the window opens
  -- with a height of its own that fits the chooser, at 1, 6 and 103 accounts, UI scale 1 and 1.5
  let d1Scan n = ScanResult [ FoundViewer "Many" "nowhere" (take n (cycle (map snd (allAccounts scan)))) ]
      d1Choose viewH s n =
        let found = d1Scan n
        in renderImportDialog viewH s ImportChoose (Just (found, Nothing, False)) (defaultTicks False found Nothing) False Nothing
      d1IsList c = case c of { BeginChild _ _ _ _ -> True; _ -> False }
      d1IsTick c = case c of { Checkbox _ _ _ -> True; _ -> False }
      d1List cmds = takeWhile (/= EndChild) (drop 1 (dropWhile (not . d1IsList) cmds))
      d1Footer cmds = drop 1 (dropWhile (/= EndChild) cmds)
      d1Labels cmds = [ l | Button _ l <- cmds ]
      d1FooterOk s cmds =
        [ h | BeginChild _ _ h _ <- cmds ] == [negate (70 * s)]
        && d1Labels (d1Footer cmds) == ["Import", "Skip"] && not (any d1IsTick (d1Footer cmds))
        && any d1IsTick (d1List cmds) && not (any (`elem` ["Import", "Skip"]) (d1Labels (d1List cmds)))
      d1Counts = [1, 6, maxAccounts + 3] :: [Int]
      d1Sizes viewH s = [ wh | n <- d1Counts, SetWindowSizeOnAppearance sw sh <- d1Choose viewH s n, let wh = (sw, sh) ]
      d1Done = renderImportDialog 800 1 ImportDone Nothing Set.empty False
                 (Just (ImportSummary (replicate 300 "line") "import_log.txt"))
  check "D1 footer: Import + Skip come after the end of the list at 1, 6 and 103 accounts (scale 1 and 1.5), no tick row in the footer; Close likewise on a 300-line Done page"
    (all (d1FooterOk 1 . d1Choose 800 1) d1Counts && all (d1FooterOk 1.5 . d1Choose 1600 1.5) d1Counts
     && d1Labels (d1Footer d1Done) == ["Close"] && length (d1List d1Done) == 300)
  check "D1 window height in an 800-high chooser: 1 account opens smaller than the cap, 6 and 103 accounts open AT the cap (800 less 100), never taller; width 640, x 1.5 at scale 1.5"
    (case (d1Sizes 800 1, d1Sizes 1600 1.5) of
       ([(w1, h1), (_, h6), (_, hBig)], [(wS, _), (_, h6S), _]) ->
         w1 == 640 && h1 >= 240 && h1 < 700 && h6 == 700 && hBig == 700 && wS == 960 && h6S == 1450
       _ -> False)
  -- B2: no automated launch shape reaches the login chooser, and the import window opens from the
  -- chooser only (PreSession: LivePreSession). A person's launch still gets the chooser.
  let menu avail args envs = launchHasMenu (resolveLaunchDisposition avail args envs)
      noCard = LegacyCredentialsUnavailable
  check "B2 replay, resume, any argument, a credential or profile directive, an automation variable, a readable card: never the chooser"
    (not (or
      [ menu noCard ["--replay-mode"] [], menu noCard ["--replay-test-mode"] [], menu noCard ["--tp-resume"] []
      , menu noCard ["--smoke-test"] [], menu noCard ["--login-profile", "p1"] [], menu noCard ["--legacy-login"] []
      , menu noCard ["--skip-login"] [], menu noCard ["--some-flag"] []
      , menu noCard [] [("OPENGIRL_CREDS", "x")], menu noCard [] [("OPENGIRL_LOGIN_PROFILE", "p1")]
      , menu noCard [] [("OPENGIRL_NONINTERACTIVE", "1")], menu noCard [] [("OPENGIRL_AUTO_TP", "0")]
      , menu LegacyCredentialsReadable [] [], menu LegacyCredentialsReadable [] [("OPENGIRL_IMPORT", "0")]
      ]))
  check "B2 a person's launch still gets the chooser, with or without the import switches"
    (menu noCard [] [] && menu noCard [] [("OPENGIRL_IMPORT", "0")] && menu noCard [] [("OPENGIRL_IMPORT_ROOT", "x")])
  -- RECKIT (Bug 1): a recording is a person at the chooser (the record kit), so the recorder's path alone
  -- no longer refuses the menu; a real automation marker beside it still does, and so does the scout.
  check "RECKIT a recording launch (recorder path set, no card) gets the chooser; NONINTERACTIVE or SCOUT beside it does not"
    (menu noCard [] [("OPENGIRL_NETCAPTURE_PATH", "x.nrpcap")]
     && menu noCard [] [("OPENGIRL_NETCAPTURE_PATH", "x.nrpcap"), ("GHCRTS", "-N6 -qn6"), ("START_LOC", "last")]
     && not (menu noCard [] [("OPENGIRL_NETCAPTURE_PATH", "x.nrpcap"), ("OPENGIRL_NONINTERACTIVE", "1")])
     && not (menu noCard [] [("OPENGIRL_SCOUT", "1")]))
  -- CAMGUIDE: the camera guide opens by itself only on a person's launch (launchIsAttended).
  let att = launchIsAttended
      hand = loginMenuHandoffFlag
      startHereEnv = [("OPENGIRL_ORACLE_CHORD", "x"), ("GHCRTS", "-xn")]
  check "CAMGUIDE attended: a bare launch, the chooser's child (profile or legacy, START HERE variables), bare + OPENGIRL_PERF_LOG=1"
    (and
      [ att [] [], att ["--login-profile", "p1", hand] startHereEnv, att ["--legacy-login", hand] startHereEnv
      , att [] [("OPENGIRL_PERF_LOG", "1")]
      ])
  check "CAMGUIDE unattended: 3 replay shapes, TP resume, a credential file, NONINTERACTIVE, the chooser's child + AUTO_TP, a hidden replay window"
    (not (or
      [ att ["--replay-mode"] [], att ["--replay-test-mode"] [], att ["--replay-headless"] []
      , att ["--tp-resume"] [], att [] [("OPENGIRL_CREDS", "x")], att [] [("OPENGIRL_NONINTERACTIVE", "1")]
      , att ["--legacy-login", hand] [("OPENGIRL_AUTO_TP", "0")], att [] [("opengirl_replay_hide_window", "1")]
      ]))

  -- The window's own path, with no renderer: scan worker -> offer -> a click on Import -> import
  -- worker -> Done. Same functions the login chooser calls each frame; the folder is the current one.
  let out4 = top </> "ours_dialog"
  createDirectoryIfMissing True out4
  setEnv "OPENGIRL_IMPORT_ROOT" src
  unsetEnv "OPENGIRL_IMPORT"
  cwd0 <- getCurrentDirectory
  setCurrentDirectory out4
  -- B2: the opt-out. Other viewer's folders are there and the marker is not, yet nothing opens,
  -- nothing is scanned and no marker is written.
  setEnv "OPENGIRL_IMPORT" "0"
  dlgOff <- newImportDialog
  openImportDialogFirstLaunch dlgOff
  threadDelay 200000
  offCmds <- importDialogFrame 800 1 dlgOff
  offModal <- importDialogModal dlgOff
  offSeen <- importSeen "."
  check "B2 OPENGIRL_IMPORT=0: no window, not modal, no marker written" (null offCmds && not offModal && not offSeen)
  -- C1 on the real start: a value with a blank after it (a .bat `set` line) still switches the offer off
  setEnv "OPENGIRL_IMPORT" "0 "
  dlgOff2 <- newImportDialog
  openImportDialogFirstLaunch dlgOff2
  threadDelay 200000
  off2Cmds <- importDialogFrame 800 1 dlgOff2
  off2Phase <- importDialogPhase dlgOff2
  off2Seen <- importSeen "."
  check "C1 OPENGIRL_IMPORT=\"0 \" on the real start: nothing scanned, no window, no marker written"
    (null off2Cmds && off2Phase == ImportHidden && not off2Seen)
  unsetEnv "OPENGIRL_IMPORT"
  -- frames until the scan worker's result was taken (the phase leaves "scanning")
  let settle d n = do
        _ <- importDialogFrame 800 1 d
        ph <- importDialogPhase d
        if ph /= ImportScanning || n <= (0 :: Int) then pure ph else threadDelay 10000 >> settle d (n - 1)
  -- C2: a scan that THROWS hides the window for this start and writes NO marker
  dlgThrow <- newImportDialog
  openImportDialogWith (ioError (userError "planted scan failure")) dlgThrow
  phThrow0 <- importDialogPhase dlgThrow
  phThrow <- settle dlgThrow 500
  throwCmds <- importDialogFrame 800 1 dlgThrow
  throwModal <- importDialogModal dlgThrow
  throwSeen <- importSeen "."
  check "C2 a scan that throws: scanning -> hidden, no window, NO marker written (offered again at the next start)"
    (phThrow0 == ImportScanning && phThrow == ImportHidden && null throwCmds && not throwModal && not throwSeen)
  -- C2 contrast, in a folder of its own: a scan that RAN and found nothing writes the marker
  let out5 = top </> "ours_empty"
  createDirectoryIfMissing True out5
  setCurrentDirectory out5
  dlgEmpty <- newImportDialog
  openImportDialogWith (pure (emptyScan, Nothing, False)) dlgEmpty
  phEmpty <- settle dlgEmpty 500
  emptySeen <- importSeen "."
  setCurrentDirectory out4
  check "C2 contrast: a scan that ran and found nothing writes the marker (never asked again)"
    (phEmpty == ImportHidden && emptySeen)
  -- C7: Esc with the window up closes ONLY the window ("not now", no marker); with no window the
  -- key is not the import's (the chooser's own Esc applies). The real key is tested on the pin.
  dlgEsc <- newImportDialog
  escNoWindow <- importDialogEscape dlgEsc
  openImportDialogFirstLaunch dlgEsc
  phEsc0 <- settle dlgEsc 500
  escTook <- importDialogEscape dlgEsc
  phEsc1 <- importDialogPhase dlgEsc
  escCmds <- importDialogFrame 800 1 dlgEsc
  escSeen <- importSeen "."
  escAgain <- importDialogEscape dlgEsc
  check "C7 Esc on the import window: taken, window gone, NO marker; with no import window the key is not taken"
    (not escNoWindow && phEsc0 == ImportChoose && escTook && phEsc1 == ImportHidden && null escCmds
     && not escSeen && not escAgain)
  dlg <- newImportDialog
  openImportDialogFirstLaunch dlg
  let frames n p = do
        cmds <- importDialogFrame 800 1 dlg
        if p cmds || n <= (0 :: Int) then pure cmds else threadDelay 10000 >> frames (n - 1) p
      buttonId label cmds = listToMaybe [ i | Button i l <- cmds, l == (label :: Text) ]
      hasButton label = isJust . buttonId label
  offered <- frames 500 (hasButton "Import")
  modal <- importDialogModal dlg
  check "dialog: the scan worker's result opens the window (modal), 17 tick rows for 4 accounts, no row for the non-account folder"
    (hasButton "Import" offered && modal && length [ () | Checkbox _ _ _ <- offered ] == 17
     && not (any (\c -> case c of { UIText t -> "Not An Account" `T.isInfixOf` t; _ -> False }) offered))
  stray <- importDialogEvent dlg (ButtonClicked 123)
  check "dialog: an event that is not its own is not taken" (not stray)
  case buttonId "Import" offered of
    Nothing -> check "dialog: Import button present" False
    Just bid -> do
      taken <- importDialogEvent dlg (ButtonClicked bid)
      doneCmds <- frames 1000 (hasButton "Close")
      check "dialog: the click on Import runs the import worker and the window ends on Close"
        (taken && hasButton "Close" doneCmds)
      logText <- readDataFile importLogFile
      say "  import_log.txt written by the window's import (the real writer):"
      forM_ (maybe [] T.lines logText) (\l -> say ("  log | " <> T.filter (/= '\r') l))
      check "dialog: import_log.txt lists the copied logs, the places and the settings"
        (maybe False (\t -> all (`T.isInfixOf` t) ["  copied ", "  place Third Place", "  setting DrawDistance", "No password was kept, copied or logged"]) logText)
      dlgCopied <- doesFileExist ("imported_logs" </> "Firestorm" </> "sample_tester" </> "chat.txt")
      dlgSeen <- importSeen "."
      check "dialog: logs copied into the current folder, marker written" (dlgCopied && dlgSeen)
  dlg2 <- newImportDialog
  openImportDialogFirstLaunch dlg2
  again <- importDialogFrame 800 1 dlg2
  modal2 <- importDialogModal dlg2
  check "dialog: not offered a second time once the marker is there" (null again && not modal2)
  setCurrentDirectory cwd0

  out3 <- readIORef printed
  check "C3 planted secret in nothing printed" (not (any (secret `T.isInfixOf`) out3))
  removePathForcibly top
  n <- readIORef failures
  when (n > 0) (putStrLn ("IMPORT SELFTEST: FAIL (" ++ show n ++ ")") >> exitFailure)
  putStrLn "IMPORT SELFTEST: PASS"
  exitSuccess

-- | A new folder under the temp folder, for this run only. Two builds on one box run this program at the same time with
-- one shared temp folder; with a fixed name one run deleted the other's files (12-23, BoxName). createDirectory fails when
-- the folder exists, so two runs never get the same one. The run removes it at its end.
newRunDir :: IO FilePath
newRunDir = do
  base <- getTemporaryDirectory
  let go :: Int -> IO FilePath
      go n = do
        let dir = base </> ("import-selftest-" ++ show n)
        made <- try (createDirectory dir) :: IO (Either IOException ())
        case made of
          Right () -> pure dir
          Left e | isAlreadyExistsError e && n < 1000 -> go (n + 1)
                 | otherwise -> ioError e
  go 1
