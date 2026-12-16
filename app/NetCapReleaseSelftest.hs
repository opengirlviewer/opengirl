{-# LANGUAGE OverloadedStrings #-}
-- | netcap-release-selftest — proves the RELEASE copy of the network capture recorder cannot write
-- chat, IM or avatar/agent names, whatever OPENGIRL_ env variables are set (Duet item 77, 2026-12-13).
--
-- BUILD IT AGAINST THE RELEASE COPY. tools/release_recorder/run_release_selftest.sh strips the
-- recorder (tools/release_recorder/strip_recorder.py) into a scratch folder and compiles this file
-- with that folder FIRST on the search path, so 'Viewer.NetworkCapture' and 'Viewer.NetCapPrivacy'
-- below are the stripped copies. Built against src/ instead, it is the negative control.
--
-- ENV. The test scans the checkout (src, app, engine, tools) for every OPENGIRL_* name — every env
-- switch the project has ever spelled — and sets ALL of them, for each of several values
-- ("0", "1", "off", "false", "no", "raw", "debug"). Only OPENGIRL_NETCAPTURE_PATH is then pointed
-- at the scratch capture, because that is the recorder's own on switch.
--
-- SESSIONS. The same random synthetic sessions as netcap-privacy-selftest (app/NetCapSynth.hs:
-- made-up names, random ids, chat, IM in and out, name replies, avatar NameValue, display names
-- over the event queue and HTTP, bake URLs), plus one RenderMaterials request whose body is an LLSD
-- name list and one mesh-fetch ledger row, so all four files the recorder writes get bytes.
--
-- PASS (release build) when, for every value and every session:
--   (1) no name, display name, user name, group title, chat text, IM text, IM bucket text, agent
--       id (binary / text / TEXT) or IM session id appears in ANY of the four output files
--       (.nrpcap, .idx, .meshfetch.jsonl, .rendermaterials.jsonl);
--   (2) header byte 24 is 1 (filtered);
--   (3) the recorder really recorded: the .nrpcap records equal the expected RELEASE session record
--       for record ('releaseExpected': no-layout datagram dropped, group name -> txt#N token, hover
--       text empty, asset body empty), so a release copy that wrote nothing, or dropped everything, fails;
--   (4) DENY BY DEFAULT (Duet 77 r1): none of 11 planted made-up names survives in any output file
--       ('plantLabels': no-layout datagram, JSON body, ObjectUpdate hover, ObjectProperties name,
--       AgentDataUpdate group name, ObjectUpdateCompressed hover, unknown EQ key, unknown LLSD HTTP
--       key, asset body, asset type with an LLSD body, one name twice) and the name planted twice
--       becomes the SAME txt#N token both times (token stability).
--
-- NEGATIVE CONTROL (--negative-control, build against src/): with every switch set to "0", the
-- internal recorder must leak on EVERY session, AND with the internal filter ON ("1") EVERY planted
-- name must survive. That proves the leak search can see a leak, and that each plant sits where only
-- the release rules (not item 69's filter) remove it.
--
-- DOCUMENTED LIMIT (printed, not a pass condition): an LLSD string under a KEPT key is written as-is.
module Main (main) where

import Control.Monad (forM, forM_, when, unless)
import Data.Char (isAsciiUpper, isDigit)
import Data.IORef
import Data.List (isPrefixOf, nub, sort)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import System.Directory
import System.Environment (getArgs, setEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>), takeExtension, takeFileName)
import System.IO (hFlush, stdout)
import Test.QuickCheck

import LLCommon.LLSD (LLSD(..))
import qualified LLCommon.LLSDSerialize as LLSDS
import qualified Viewer.NetCapPrivacy as P
import qualified Viewer.NetworkCapture as NC

import NetCapSynth

-- ============================================================
-- Every OPENGIRL_ env name the checkout spells
-- ============================================================

scanDirs :: [FilePath]
scanDirs = ["src", "app", "engine", "tools"]

scanExts :: [String]
scanExts = [".hs", ".hsc", ".c", ".cpp", ".h", ".hpp", ".ps1", ".py", ".bat", ".cmd", ".sh", ".js", ".glsl", ".comp", ".vert", ".frag"]

skipDir :: FilePath -> Bool
skipDir d = let n = takeFileName d
            in n `elem` [".git", "dist-newstyle", "node_modules", "third_party", "external"] || "build" `isPrefixOf` n

listFilesRec :: FilePath -> IO [FilePath]
listFilesRec dir = do
  ok <- doesDirectoryExist dir
  if not ok then pure [] else do
    es <- listDirectory dir
    fmap concat $ forM es $ \e -> do
      let p = dir </> e
      isD <- doesDirectoryExist p
      if isD then (if skipDir p then pure [] else listFilesRec p)
             else pure [ p | takeExtension p `elem` scanExts ]

envNamesIn :: BS.ByteString -> [String]
envNamesIn b = case BS.breakSubstring "OPENGIRL_" b of
  (_, rest) | BS.null rest -> []
  (_, rest) ->
    let after = BS.drop 9 rest
        suf = BS8.takeWhile (\c -> isAsciiUpper c || isDigit c || c == '_') after
        name = "OPENGIRL_" ++ reverse (dropWhile (== '_') (reverse (BS8.unpack suf)))
    in [ name | name /= "OPENGIRL_" ] ++ envNamesIn after

collectEnvNames :: FilePath -> IO [String]
collectEnvNames root = do
  fs <- concat <$> mapM (listFilesRec . (root </>)) scanDirs
  names <- forM fs $ \f -> do
    sz <- getFileSize f
    if sz > 8 * 1024 * 1024 then pure [] else envNamesIn <$> BS.readFile f
  pure (sort (nub (concat names)))

setAll :: [String] -> String -> FilePath -> IO ()
setAll names val capPath = do
  forM_ names $ \n -> setEnv n val
  setEnv "OPENGIRL_NETCAPTURE_PATH" capPath

-- ============================================================
-- One session through the recorder under test
-- ============================================================

outputs :: FilePath -> [FilePath]
outputs p = [ p ++ ext | ext <- ["", ".idx", ".meshfetch.jsonl", ".rendermaterials.jsonl"] ]

-- | Extra calls beyond the item-69 session: a RenderMaterials request whose body names every agent
-- (LLSD XML, no content type given to the filter), and one mesh-fetch ledger row.
extraCalls :: Session -> IO ()
extraCalls s = do
  let ags = sSelf s : sOthers s
      body = LLSDS.serializeXML (LLSDMap (Map.fromList
               [ ("agents", LLSDArray (V.fromList (map row ags))) ]))
      row a = LLSDMap (Map.fromList
        [ ("id", uuidV (agId a)), ("display_name", str (agDisp a))
        , ("legacy_first_name", str (agFirst a)), ("legacy_last_name", str (agLast a)) ])
  _ <- NC.captureRenderMaterialsRequest "POST" "https://cap.example.invalid/rm/0" "application/llsd+xml" body
  NC.captureMeshFetchEvent "reply_received" "11111111-2222-4333-8444-555555555555" 7 (length ags) 1 "http" 42

recordSession :: [String] -> String -> FilePath -> [Call] -> Session -> IO ()
recordSession names val path calls s = do
  setAll names val path
  NC.initCaptureFromEnv
  forM_ calls $ \c -> case c of
    CFrame n -> NC.captureFrameMarker n
    CRecv p  -> NC.captureUdpRecv p
    CSend p  -> NC.captureUdpSend p
    CEqg n b -> NC.captureEqgEvent n b
    CHttp url rb st ct body -> do
      rid <- NC.captureHttpReqAlloc "GET" url rb
      NC.captureHttpResp rid st ct body
  extraCalls s
  NC.closeCaptureSingleton

data SessRes = SessRes { rLeaks :: [String], rProblems :: [String] }

runOne :: [String] -> FilePath -> String -> Session -> IO SessRes
runOne names dir val s = do
  let path = dir </> "rel.nrpcap"
      evs  = sEvents s
      real = concatMap (render realView) evs
      priv = releaseExpected evs
  recordSession names val path real s
  bodies <- forM (outputs path) $ \f -> do
    ex <- doesFileExist f
    if ex then Just <$> BS.readFile f else pure Nothing
  let missing = [ f | (f, Nothing) <- zip (outputs path) bodies ]
      allBytes = BS.concat [ b | Just b <- bodies ]
      lk = leaks s allBytes
  capB <- maybe (pure BS.empty) pure (head bodies)
  let problems = [ "output file missing: " ++ f | f <- missing ] ++
        case P.parseCapture capB of
          Left e -> ["capture does not parse: " ++ e]
          Right (hdr, recs) ->
            [ "header byte 24 is not 1 (file not marked filtered)" | BS.length hdr < 25 || BS.index hdr 24 /= 1 ] ++
            (let want = expectedRecs priv
                 got  = map normRec recs
             in [ "records differ from the expected filtered session: " ++ firstDiffN (take (length want) got) want
                | take (length want) got /= want ]
                ++ [ "expected exactly one RenderMaterials request after the session, found "
                     ++ show (length got - length want) | length got /= length want + 1 ])
  mapM_ (\f -> doesFileExist f >>= \e -> when e (removeFile f)) (outputs path)
  pure (SessRes lk problems)

firstDiffN :: [NRec] -> [NRec] -> String
firstDiffN got want =
  case [ (i, g, w) | (i, g, w) <- zip3 [0 :: Int ..] got want, g /= w ] of
    ((i, g, w) : _) -> "record " ++ show i ++ ": got " ++ take 300 (show g) ++ " / want " ++ take 300 (show w)
    [] -> "record count: got " ++ show (length got) ++ ", want " ++ show (length want)

-- ============================================================
-- Release expected model (design r1: DENY_DESIGN_r1.md :48-57)
-- ============================================================

-- | The item-69 filtered session with the release rules on top: the no-layout datagram (ENoise,
-- Medium 250) is dropped; AgentDataUpdate GroupName (TText) becomes its capture token txt#N,
-- numbered by first appearance (the only tokened field these sessions carry); ObjectUpdate hover
-- text (THover) is emptied, NUL kept; the asset (bake) body is written empty.
releaseExpected :: [Ev] -> [Call]
releaseExpected evs = concatMap (render v) kept
  where
    kept = filter (\e -> case e of ENoise {} -> False; _ -> True) evs
    grpCore g = "grp" <> BS8.pack (show (BS.unpack g))
    toks = Map.fromList (zip (nub [ grpCore g | EAgentData _ _ g _ <- kept ]) [1 :: Int ..])
    nulOf f = if BS.last f == 0 then BS.singleton 0 else BS.empty
    tok f = let core = fst (BS.spanEnd (== 0) f)
            in if BS.null core then f
               else maybe f (\k -> BS8.pack ("txt#" ++ show k) <> nulOf f) (Map.lookup core toks)
    blank f = if BS.null f then f else nulOf f
    v = (privView (standIns evs)) { vGroup = tok, vHover = blank, vAsset = const BS.empty }

-- ============================================================
-- Planted names: each part of deny-by-default must discriminate
-- ============================================================

plantLabels :: [String]
plantLabels =
  [ "no-layout datagram (Medium 250)", "application/json HTTP body", "ObjectUpdate hover text"
  , "ObjectProperties Name", "AgentDataUpdate GroupName", "ObjectUpdateCompressed hover text"
  , "unknown EQ string key", "unknown key in an LLSD HTTP body", "asset body (image/x-j2c)"
  , "asset content type, LLSD-looking body (unknown key)", "one name planted twice (unknown EQ keys)" ]

-- | One capture holding every plant (a distinct made-up name each) plus one name planted twice
-- under unknown EQ keys. Returns (label, name survived in any output file) and, when asked, the
-- token-stability problem (Nothing = both copies became the same txt#N token).
runPlants :: [String] -> FilePath -> String -> Bool -> IO ([(String, Bool)], Maybe String)
runPlants names dir val wantStable = do
  sufs <- generate (vectorOf 11 (vectorOf 10 (choose ('A', 'Z'))))
  f <- generate genFrm
  ids <- generate (vectorOf 5 genId)
  fill <- generate (genBytes 64)
  let nm i = BS8.pack ("Plnt" ++ show i ++ (sufs !! i))
      [i1, i2, i3, i4, i5] = ids
      path = dir </> "plants.nrpcap"
      zeros k = bs (BS.replicate k 0)
      llsd k x = LLSDS.serializeXML (LLSDMap (Map.fromList [(k, str x)]))
      httpResp u ct b = do rid <- NC.captureHttpReqAlloc "GET" u ""
                           NC.captureHttpResp rid 200 ct b
      -- ObjectUpdateCompressed blob: FullID, 48 bytes (PCode 0 at 20: not an avatar), flags = bit 2
      -- (Text), OwnerID; Text NUL-string + TextColor; ExtraParams count 0; 27-byte tail, TE length 0.
      blob = BS.concat [ i3, BS.replicate 48 0, BS.pack [4, 0, 0, 0], i4, z (nm 5)
                       , BS.replicate 4 0, BS.singleton 0, BS.replicate 27 0 ]
  setAll names val path
  NC.initCaptureFromEnv
  NC.captureUdpRecv (datagram f (med 250 <> bs "name:" <> bs (z (nm 0))))
  httpResp "https://cap.example.invalid/json/0" "application/json" ("{\"note\":\"" <> nm 1 <> "\"}")
  NC.captureUdpRecv (datagram f (high 12 <> bs (BS.take 8 fill) <> B.word16LE 0 <> B.word8 1
                                 <> objectDataBlock i1 9 "" (z (nm 2)) i2 fill))
  -- ObjectProperties: ObjectID, CreatorID, OwnerID, GroupID, 46 fixed bytes, ItemID, FolderID,
  -- FromTaskID, LastOwnerID, Name, Description, TouchName, SitName, TextureID
  NC.captureUdpRecv (datagram f (med 9 <> B.word8 1 <> bs i1 <> bs i2 <> bs i2 <> zeros 16 <> zeros 46
                                 <> zeros 48 <> bs i2 <> v1 (z (nm 3)) <> v1 "\0" <> v1 "\0" <> v1 "\0" <> v1 ""))
  NC.captureUdpRecv (datagram f (low 387 <> bs i5 <> v1 (z "Ann") <> v1 (z "Bee") <> v1 "\0" <> zeros 24
                                 <> v1 (z (nm 4))))
  NC.captureUdpRecv (datagram f (high 13 <> bs (BS.take 8 fill) <> B.word16LE 0 <> B.word8 1
                                 <> B.word32LE 0 <> v2 blob))
  NC.captureEqgEvent "PlantedEvent" (LLSDMap (Map.fromList [("planted_note", str (nm 6))]))
  httpResp "https://cap.example.invalid/llsd/0" "application/llsd+xml" (llsd "planted_note" (nm 7))
  httpResp "https://asset.example.invalid/tex/0" "image/x-j2c" (BS.pack [0xFF, 0x4F, 0xFF, 0x51] <> nm 8)
  httpResp "https://asset.example.invalid/bin/0" "application/octet-stream" (llsd "planted_note" (nm 9))
  NC.captureEqgEvent "PlantedStableA" (LLSDMap (Map.fromList [("planted_a", str (nm 10))]))
  NC.captureEqgEvent "PlantedStableB" (LLSDMap (Map.fromList [("planted_b", str (nm 10))]))
  NC.closeCaptureSingleton
  bodies <- forM (outputs path) $ \p -> do
    ex <- doesFileExist p
    if ex then BS.readFile p else pure BS.empty
  let allBytes = BS.concat bodies
      surv = [ (lbl, nm i `BS.isInfixOf` allBytes) | (i, lbl) <- zip [0 ..] plantLabels ]
      vals = case P.parseCapture (head bodies) of
        Left _ -> []
        Right (_, recs) -> [ s | P.CREqg _ _ en b <- recs, en `elem` ["PlantedStableA", "PlantedStableB"]
                               , Right (LLSDMap mp) <- [decodeEqg b], LLSDString s <- Map.elems mp ]
      stab = case vals of
        [a, b] | a == b && "txt#" `isPrefixOf` a -> Nothing
        _ -> Just ("token stability: the name planted twice came out as " ++ show vals
                   ++ " (want two equal txt#N tokens)")
  mapM_ (\p -> doesFileExist p >>= \e -> when e (removeFile p)) (outputs path)
  pure (surv, if wantStable then stab else Nothing)

-- ============================================================
-- main
-- ============================================================

values :: [String]
values = ["0", "1", "off", "false", "no", "raw", "debug"]

main :: IO ()
main = do
  args <- getArgs
  let neg  = "--negative-control" `elem` args
      root = case dropWhile (/= "--repo") args of
               (_ : r : _) -> r
               _           -> "."
      n    = case dropWhile (/= "--sessions") args of
               (_ : k : _) -> read k
               _           -> 100
  names <- collectEnvNames root
  let mustHave = ["OPENGIRL_NETCAP_PRIVACY", "OPENGIRL_NETCAPTURE_PATH"]
  unless (all (`elem` names) mustHave && length names >= 20) $ do
    putStrLn $ "env scan looks wrong (found " ++ show (length names) ++ " names under " ++ root
            ++ "; must include " ++ show mustHave ++ "). Pass --repo <checkout>."
    putStrLn "RESULT: FAIL"
    exitFailure
  putStrLn $ "netcap-release-selftest" ++ (if neg then " (NEGATIVE CONTROL, internal recorder)" else "")
          ++ ": setting all " ++ show (length names) ++ " OPENGIRL_ env names found in the checkout"
  hFlush stdout
  tmp <- getTemporaryDirectory
  let dir = tmp </> "netcap-release-selftest"
  createDirectoryIfMissing True dir

  if neg
    then do
      hits <- newIORef (0 :: Int)
      ss <- generate (vectorOf n (resize 30 genSession))
      forM_ ss $ \s -> do
        r <- runOne names dir "0" s
        unless (null (rLeaks r)) (modifyIORef' hits (+ 1))
      h <- readIORef hits
      putStrLn $ "NEGATIVE CONTROL: internal recorder with every switch = \"0\" leaked on "
              ++ show h ++ " of " ++ show n ++ " sessions (must be all)"
      (sv, _) <- runPlants names dir "1" False
      let missing = [ l | (l, False) <- sv ]
      putStrLn $ "NEGATIVE CONTROL: internal filter ON (\"1\"): " ++ show (length sv - length missing) ++ " of "
              ++ show (length sv) ++ " planted names survived (must be all)"
              ++ (if null missing then "" else "; redacted anyway: " ++ show missing)
      if h == n && n > 0 && null missing
        then putStrLn "RESULT: PASS (control leaked, as it must)" >> exitSuccess
        else putStrLn "RESULT: FAIL" >> exitFailure
    else do
      oks <- forM values $ \val -> do
        putStrLn $ "-- every OPENGIRL_ switch = " ++ show val
        hFlush stdout
        let prop = forAll genSession $ \s -> ioProperty $ do
              r <- runOne names dir val s
              pure $ counterexample (show s) $ conjoin
                [ counterexample ("LEAK with every switch = " ++ show val ++ ": " ++ show (rLeaks r)) (null (rLeaks r))
                , counterexample (unlines (rProblems r)) (null (rProblems r)) ]
        res <- quickCheckWithResult stdArgs { maxSuccess = n, chatty = True } prop
        pure (isSuccess res)
      pks <- forM values $ \val -> do
        (sv, stab) <- runPlants names dir val True
        let leaked = [ l | (l, True) <- sv ]
        putStrLn $ "PLANTS, every switch = " ++ show val ++ ": " ++ show (length leaked) ++ " of "
                ++ show (length sv) ++ " planted names survived (must be none)"
                ++ (if null leaked then "" else ": " ++ show leaked) ++ maybe "" ("; " ++) stab
        pure (null leaked && stab == Nothing)
      putStrLn "DOCUMENTED LIMIT (not a pass condition): an LLSD string under a KEPT key (releaseLlsdKeepKeys,"
      putStrLn "  e.g. \"type\") is written as-is; an asset content type with an LLSD-looking body takes the LLSD walk."
      if and oks && and pks then putStrLn "RESULT: PASS" >> exitSuccess else putStrLn "RESULT: FAIL" >> exitFailure
