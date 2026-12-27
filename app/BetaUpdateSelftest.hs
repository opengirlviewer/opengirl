{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | [BETAGATE] beta-update-selftest: the beta updater end to end, without the viewer. It runs the REAL worker
-- sequence (Viewer.BetaDownload.runUpdateWorker: manifest fetch, validation, the signer-pin guard, download,
-- size / sha256 / signature / pin checks, deletion, the log line, the staged_* state) against a MOCK manifest server
-- and MOCK installers on a loopback socket. Nothing is recorded or replayed: every manifest, installer, key and
-- signature is made inside the run.
--
-- What is NOT the viewer's: the HTTP client (a small loopback HTTP/1.1 client here, http-client in the viewer), the
-- file calls (plain ones here, Viewer.SafeFile in the viewer) and the SIGNATURE SCHEME. The viewer asks Windows
-- (WinVerifyTrust, Authenticode); this test signs with Ed25519 keys it generates at start (crypton) and reports
-- through the same SignatureReport, so the pin, the order of the checks and every refusal are the viewer's own code.
-- The Authenticode path itself is not run here.
--
--   POS  P1 a valid signed update downloads, verifies and is staged for the next start (state file + file on disk),
--           and the next start would run it (decideAtStart, re-checked from disk); P2 the same behind a CDN redirect.
--   NEG  R1 truncated, R2 wrong signer, R3 bad signature, R4 wrong size (both ways), R5 wrong hash, R6 unsigned,
--           R7 untrusted key, R8 disk full: each refused, no .part / .exe left, ONE log line naming the reason.
--   GUARD G1-G6: a build with no pinned signer (every source build; any release without its signer file) requests
--           the installer URL ZERO times, also for a required update; a redirected manifest is not followed to the
--           installer; each of the two pin guards holds alone; a source build plans no request at all.
--   REQ  Q1-Q9: the manifest's 'required' flag (offered vs required, the grace days, the launch gate, the state file).
--   ASK  I1-I4: without a yes to installing, no start runs a downloaded installer; the menu's button does.
--        I5-I7: what each saved answer means (a yes from v0.7.3 checks but does not install and is asked again).
--   WITNESS: verified downloads > 0 AND refusals > 0 AND guard installer requests == 0, all in one run.
--
-- Modes (each must FAIL, so a check that cannot fail proves nothing):
--   --mock-accept-all        a verifier that accepts every file as the pinned signer: R2 R3 R6 R7 must fail
--   --neg-no-pin-guard       the arming rule of a build without the pin guard (what released builds ran before the
--                            guard existed): G1 G2 G4 G5 must fail
--   --neg-manifest-redirects the manifest request follows redirects: G3 must fail
--   --neg-required-ignored   the gate without the required flag (the base's): its Q checks must fail
--   --neg-install-unasked    the updater as if everyone had said yes to installing: I1 and I3 must fail
--   --negative-control       all five above in one run; prints NEG=FIRED and exits 1 when each failed exactly as
--                            expected (NEG=WRONG, exit 2, otherwise)
-- Exit 0 = PASS. Runs in about a second.
module Main (main) where

import Control.Concurrent (ThreadId, forkIO, killThread)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forM, forever, unless, void, when)
import qualified Crypto.Hash as CH
import qualified Crypto.PubKey.Ed25519 as Ed
import Crypto.Error (CryptoFailable (..))
import Crypto.Random (getRandomBytes)
import qualified Data.Aeson as A
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isDigit, toLower)
import Data.IORef
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Network.Socket as N
import qualified Network.Socket.ByteString as NB
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getTemporaryDirectory,
                         listDirectory, removeDirectoryRecursive, removeFile, renameFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)
import System.Timeout (timeout)

import Viewer.BetaDownload
import Viewer.BetaGate
import Viewer.BetaManifest (decodeManifest)
import Viewer.BetaVerify (SignatureReport (..), sha256Hex)
import Viewer.Config (CrashConsent (..), NetworkConfig (..), saveUpdateAnswer, updateAnswerShown, updateMayInstall)
import qualified Viewer.Release.Endpoints as Endpoints
import Viewer.UITypes (UICmd (..), UIEvent (..))

-- ---------------------------------------------------------------------------------------------------------------
-- Modes
-- ---------------------------------------------------------------------------------------------------------------

data Mode = Normal | MockAcceptAll | NegNoPinGuard | NegManifestRedirects | NegRequiredIgnored | NegInstallUnasked
  deriving (Show, Eq)

modeArg :: Mode -> String
modeArg m = case m of
  Normal -> ""
  MockAcceptAll -> "--mock-accept-all"
  NegNoPinGuard -> "--neg-no-pin-guard"
  NegManifestRedirects -> "--neg-manifest-redirects"
  NegRequiredIgnored -> "--neg-required-ignored"
  NegInstallUnasked -> "--neg-install-unasked"

-- | The checks (by their group tag) each broken mode must fail, and no others.
expectedFailures :: Mode -> [String]
expectedFailures m = case m of
  Normal -> []
  MockAcceptAll -> ["R2", "R3", "R6", "R7"]
  NegNoPinGuard -> ["G1", "G2", "G4", "G5"]
  NegManifestRedirects -> ["G3"]
  NegRequiredIgnored -> ["Q3", "Q4", "Q7", "Q8"]
  NegInstallUnasked -> ["I1", "I3"]

-- | The arming rule before the pin guard existed: settings and folder only, the pin is not asked.
unguardedArm :: Bool -> Bool -> SignerPin -> Bool
unguardedArm settingsYes folderUsable _ = settingsYes && folderUsable

baseRules :: Mode -> UpdateRules
baseRules m = case m of
  NegNoPinGuard -> productionRules { urArm = unguardedArm, urRefuseUnpinned = False }
  NegManifestRedirects -> productionRules { urManifestRedirects = 5 }
  _ -> productionRules

main :: IO ()
main = N.withSocketsDo $ do
  args <- getArgs
  let negModes = [MockAcceptAll, NegNoPinGuard, NegManifestRedirects, NegRequiredIgnored, NegInstallUnasked]
      pick = [ m | m <- negModes, modeArg m `elem` args ]
  if "--negative-control" `elem` args
    then do
      results <- forM negModes $ \m -> do
        (failedTags, _) <- runAll m
        pure (m, failedTags)
      let okAll = and [ sort fs == sort (expectedFailures m) | (m, fs) <- results ]
          summary = unwords [ modeArg m ++ "=" ++ show fs | (m, fs) <- results ]
      if okAll
        then putStrLn ("NEG=FIRED (" ++ summary ++ ")") >> exitWith (ExitFailure 1)
        else putStrLn ("NEG=WRONG (" ++ summary ++ ")") >> exitWith (ExitFailure 2)
    else case pick of
      [] -> do
        (failedTags, line) <- runAll Normal
        putStrLn line
        unless (null failedTags) (exitWith (ExitFailure 1))
      [m] -> do
        (failedTags, line) <- runAll m
        putStrLn line
        if sort failedTags == sort (expectedFailures m)
          then putStrLn ("NEG=FIRED " ++ modeArg m ++ " failed " ++ show failedTags ++ ", as it must") >> exitWith (ExitFailure 1)
          else putStrLn ("NEG=WRONG " ++ modeArg m ++ " failed " ++ show failedTags ++ ", expected " ++ show (expectedFailures m))
                 >> exitWith (ExitFailure 2)
      _ -> putStrLn "USAGE: one mode at a time (or --negative-control)" >> exitWith (ExitFailure 2)

-- ---------------------------------------------------------------------------------------------------------------
-- The mock server (loopback, test-only)
-- ---------------------------------------------------------------------------------------------------------------

data Route
  = Serve !Int !BS.ByteString            -- ^ status, body (Content-Length = its length)
  | Redirect !String                      -- ^ 302 to this path or URL
  | Truncated !Int !BS.ByteString         -- ^ declares this Content-Length, sends these bytes, closes

data Server = Server
  { svPort   :: !Int
  , svRoutes :: IORef (M.Map String Route)
  , svHits   :: IORef [String]
  , svSock   :: N.Socket
  , svThread :: ThreadId
  }

startServer :: IO Server
startServer = do
  routes <- newIORef M.empty
  hits <- newIORef []
  let hints = N.defaultHints { N.addrFlags = [N.AI_NUMERICHOST, N.AI_NUMERICSERV], N.addrSocketType = N.Stream }
  addr : _ <- N.getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
  sock <- N.socket (N.addrFamily addr) N.Stream N.defaultProtocol
  N.setSocketOption sock N.ReuseAddr 1
  N.bind sock (N.addrAddress addr)
  N.listen sock 64
  port <- N.socketPort sock
  tid <- forkIO $ void (try (forever $ do
    (c, _) <- N.accept sock
    void (forkIO (serveOne routes hits c `finally` N.close c))) :: IO (Either SomeException ()))
  pure (Server (fromIntegral port) routes hits sock tid)

-- | Close the listening socket first (a blocked accept then returns with an error and the loop ends), and never wait
-- on the kill: a thread inside a blocking accept may not take an exception until that call returns.
stopServer :: Server -> IO ()
stopServer sv = do
  _ <- try (N.close (svSock sv)) :: IO (Either SomeException ())
  void (forkIO (killThread (svThread sv)))

serveOne :: IORef (M.Map String Route) -> IORef [String] -> N.Socket -> IO ()
serveOne routes hits c = do
  hdr <- readHead c BS.empty
  case BS8.words (BS8.takeWhile (/= '\r') hdr) of
    ("GET" : pathB : _) -> do
      let path = BS8.unpack pathB
      atomicModifyIORef' hits (\h -> (path : h, ()))
      r <- M.lookup path <$> readIORef routes
      case r of
        Just (Serve st body) -> respond st [] body (BS.length body)
        Just (Redirect loc) -> respond 302 [("Location", loc)] "" 0
        Just (Truncated declared body) -> respond 200 [] body declared
        Nothing -> respond 404 [] "not found" 9
    _ -> respond 400 [] "" 0
  where
    readHead s acc
      | "\r\n\r\n" `BS.isInfixOf` acc || BS.length acc > 16384 = pure acc
      | otherwise = do
          chunk <- NB.recv s 4096
          if BS.null chunk then pure acc else readHead s (acc <> chunk)
    respond :: Int -> [(String, String)] -> BS.ByteString -> Int -> IO ()
    respond st hs body declared = do
      let headLines = ("HTTP/1.1 " ++ show st ++ " X") : ("Content-Length: " ++ show declared) : "Connection: close"
                      : [ k ++ ": " ++ v | (k, v) <- hs ]
      NB.sendAll c (BS8.pack (concatMap (++ "\r\n") headLines ++ "\r\n"))
      unless (BS.null body) (NB.sendAll c body)

setRoute :: Server -> String -> Route -> IO ()
setRoute sv path r = atomicModifyIORef' (svRoutes sv) (\m -> (M.insert path r m, ()))

hitsOf :: Server -> String -> IO Int
hitsOf sv path = length . filter (== path) <$> readIORef (svHits sv)

baseUrl :: Server -> String
baseUrl sv = "http://127.0.0.1:" ++ show (svPort sv)

-- ---------------------------------------------------------------------------------------------------------------
-- The loopback HTTP/1.1 client (test-only transport; it honours the request's redirect count and deadline)
-- ---------------------------------------------------------------------------------------------------------------

loopbackTransport :: Transport
loopbackTransport = Transport $ \gr consume -> do
  let run = go (T.unpack (grUrl gr)) (grMaxRedirects gr)
      go url left = case parseLoopback url of
        Nothing -> pure (Left "test transport: not a loopback http URL")
        Just (port, path) -> bracket (connectTo port) N.close $ \s -> do
          NB.sendAll s (BS8.pack ("GET " ++ path ++ " HTTP/1.1\r\nHost: 127.0.0.1:" ++ show port
                                  ++ "\r\nConnection: close\r\n\r\n"))
          (status, headers, rest) <- readResponseHead s
          let location = lookup "location" headers
          case location of
            Just loc | status `elem` [301, 302, 303, 307, 308], left > 0 ->
              go (if "/" `isPrefixOf` loc then "http://127.0.0.1:" ++ show port ++ loc else loc) (left - 1)
            _ -> do
              pull <- mkPull s rest (lookup "content-length" headers >>= readInt)
              consume status pull
  case grDeadlineMicros gr of
    Nothing -> run
    Just d -> fromMaybe (Left "timed out") <$> timeout d run
  where
    readInt t = if not (null t) && all isDigit t then Just (read t :: Int) else Nothing
    parseLoopback u = case stripPrefix' "http://127.0.0.1:" u of
      Just rest -> let (p, path) = span isDigit rest
                   in if null p then Nothing else Just (read p :: Int, if null path then "/" else path)
      Nothing -> Nothing
    stripPrefix' p u = if p `isPrefixOf` u then Just (drop (length p) u) else Nothing
    connectTo port = do
      let hints = N.defaultHints { N.addrFlags = [N.AI_NUMERICHOST, N.AI_NUMERICSERV], N.addrSocketType = N.Stream }
      addr : _ <- N.getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port))
      s <- N.socket (N.addrFamily addr) N.Stream N.defaultProtocol
      N.connect s (N.addrAddress addr)
      pure s
    readResponseHead s = loop BS.empty
      where
        loop acc = case BS.breakSubstring "\r\n\r\n" acc of
          (h, rest) | not (BS.null rest) -> pure (parseHead h, BS.drop 4 rest) >>= \((st, hs), b) -> pure (st, hs, b)
          _ -> do
            chunk <- NB.recv s 4096
            if BS.null chunk then pure (0, [], BS.empty) else loop (acc <> chunk)
        parseHead h =
          let ls = BS8.lines (BS8.filter (/= '\r') h)
              st = case ls of
                (l : _) | (_ : code : _) <- BS8.words l, Just (n, _) <- BS8.readInt code -> n
                _ -> 0
              hs = [ (map toLower (BS8.unpack k), dropWhile (== ' ') (BS8.unpack (BS.drop 1 v)))
                   | l <- drop 1 ls, let (k, v) = BS8.break (== ':') l, not (BS.null v) ]
          in (st, hs)
    mkPull s rest mlen = do
      remaining <- newIORef mlen
      leftover <- newIORef rest
      pure $ do
        lo <- readIORef leftover
        rem0 <- readIORef remaining
        if rem0 == Just 0 then pure BS.empty else do
          chunk <- if BS.null lo then NB.recv s 65536 else writeIORef leftover BS.empty >> pure lo
          let chunk' = maybe chunk (\n -> BS.take n chunk) rem0
          writeIORef remaining (fmap (\n -> n - BS.length chunk') rem0)
          pure chunk'

-- ---------------------------------------------------------------------------------------------------------------
-- The test signature scheme: Ed25519 keys made at test time, the signature in a trailer at the end of the file
-- ---------------------------------------------------------------------------------------------------------------

data TestKey = TestKey { tkName :: !Text, tkSecret :: !Ed.SecretKey, tkPublic :: !Ed.PublicKey }

newKey :: Text -> IO TestKey
newKey name = do
  sk <- Ed.generateSecretKey
  pure (TestKey name sk (Ed.toPublic sk))

trailerMagic :: BS.ByteString
trailerMagic = "OGTSIG1"

-- | payload ++ signature (64) ++ name (UTF-8) ++ one length byte ++ magic.
signPayload :: TestKey -> BS.ByteString -> BS.ByteString
signPayload k payload =
  let nameB = TE.encodeUtf8 (tkName k)
      sig = BA.convert (Ed.sign (tkSecret k) (tkPublic k) payload) :: BS.ByteString
  in BS.concat [payload, sig, nameB, BS.singleton (fromIntegral (BS.length nameB)), trailerMagic]

testIssuer :: Text
testIssuer = "Test Issuer Root (made by this run)"

-- | Reads the file from disk, as WinVerifyTrust does, and answers in the viewer's own SignatureReport.
testVerifier :: [TestKey] -> SignatureCheck
testVerifier trusted path = do
  bytes <- BS.readFile path
  let report code signer = SignatureReport code 0 signer (if code == VerifyOk then testIssuer else "") False True
  pure $ if not (trailerMagic `BS.isSuffixOf` bytes) then report VerifyUnsigned "" else
    let body = BS.take (BS.length bytes - BS.length trailerMagic) bytes
        nameLen = fromIntegral (BS.last body)
        rest = BS.init body
        nameB = BS.drop (BS.length rest - nameLen) rest
        rest2 = BS.take (BS.length rest - nameLen) rest
        sigB = BS.drop (BS.length rest2 - 64) rest2
        payload = BS.take (BS.length rest2 - 64) rest2
        name = TE.decodeUtf8 nameB
    in case [ k | k <- trusted, tkName k == name ] of
         [] -> report VerifyUntrusted name
         (k : _) -> case Ed.signature sigB of
           CryptoFailed _ -> report VerifyBadDigest name
           CryptoPassed sig
             | Ed.verify (tkPublic k) payload sig -> report VerifyOk name
             | otherwise -> report VerifyBadDigest name

-- | The broken mechanism: says every file is validly signed by the pinned signer.
acceptAllVerifier :: SignatureCheck
acceptAllVerifier _ = pure (SignatureReport VerifyOk 0 pinnedName testIssuer False True)

pinnedName :: Text
pinnedName = "OpenGirl Test Signer"

testPin :: SignerPin
testPin = SignerPin [pinnedName] "Test Issuer"

noPin :: SignerPin
noPin = SignerPin [] "Test Issuer"

-- ---------------------------------------------------------------------------------------------------------------
-- Test file calls
-- ---------------------------------------------------------------------------------------------------------------

plainFileOps :: Maybe Integer -> FileOps
plainFileOps free = FileOps
  { foAppend = \p cs -> mapM_ (BS.appendFile p) cs
  , foRename = renameFile
  , foRemoveIfExists = \p -> doesFileExist p >>= \e -> when e (removeFile p)
  , foFreeBytes = \_ -> pure free
  }

-- ---------------------------------------------------------------------------------------------------------------
-- One scenario
-- ---------------------------------------------------------------------------------------------------------------

ours :: BuildInfo
ours = buildInfoFromEpoch 1796083200   -- 2026-12-01 00:00 UTC

newVersionT :: Text
newVersionT = "2026.12.20.18.05"

today :: Day
today = fromGregorian 2026 12 21

data Setup = Setup
  { suId       :: String          -- ^ also the URL prefix and the folder name
  , suRules    :: UpdateRules
  , suPin      :: SignerPin
  , suVerifier :: SignatureCheck
  , suFree     :: Maybe Integer
  , suManifest :: Maybe String    -- ^ a manifest path other than <id>/manifest.json
  }

data Run = Run
  { rnOutcome  :: WorkerOutcome
  , rnLogs     :: [String]
  , rnState    :: UpdateState      -- ^ read back from the state file on disk
  , rnFiles    :: [FilePath]       -- ^ what is in the updates folder afterwards
  , rnDir      :: FilePath
  }

runScenario :: FilePath -> Server -> Setup -> IO Run
runScenario root sv su = do
  let dir = root </> suId su
  createDirectoryIfMissing True dir
  stRef <- newIORef emptyUpdateState
  logRef <- newIORef []
  let stateFile = dir </> "state.txt"
      env = WorkerEnv
        { weTransport = loopbackTransport
        , weFiles = plainFileOps (suFree su)
        , weSignature = suVerifier su
        , wePin = suPin su
        , wePolicy = HttpsOrLoopback
        , weBuild = ours
        , weToday = today
        , weSettingsYes = True
        , weFolderUsable = True
        , weDir = dir
        , weLog = \l -> modifyIORef' logRef (l :)
        , weProgress = \_ -> pure ()
        , weReadState = readIORef stRef
        , weModifyState = \f -> do
            st <- f <$> readIORef stRef
            writeIORef stRef st
            BS.writeFile stateFile (TE.encodeUtf8 (renderUpdateState st))
        , wePublishManifest = \_ -> pure ()
        }
      murl = baseUrl sv ++ fromMaybe ("/" ++ suId su ++ "/manifest.json") (suManifest su)
  out <- runUpdateWorkerWith (suRules su) env (T.pack murl)
  logs <- reverse <$> readIORef logRef
  haveState <- doesFileExist stateFile
  st <- if haveState then parseUpdateState . TE.decodeUtf8 <$> BS.readFile stateFile else pure emptyUpdateState
  files <- sort <$> listDirectory dir
  pure (Run out logs st files dir)

-- | A manifest's JSON text.
manifestJson :: String -> Text -> Integer -> Bool -> Maybe Text -> BS.ByteString
manifestJson installerUrl sha size required extra = TE.encodeUtf8 $ T.concat
  [ "{\"schema\":1,\"newest\":{\"version\":\"", newVersionT, "\",\"installer_url\":\"", T.pack installerUrl
  , "\",\"sha256\":\"", sha, "\",\"size\":", T.pack (show size), ",\"notes\":\"Test notes.\""
  , if required then ",\"required\":true" else "", fromMaybe "" extra, "}}" ]

-- ---------------------------------------------------------------------------------------------------------------
-- The run
-- ---------------------------------------------------------------------------------------------------------------

-- | One full run in the given mode: (the group tags with a failed check, the summary line).
runAll :: Mode -> IO ([String], String)
runAll mode = do
  stamp <- (round . (* 1000) <$> getPOSIXTime) :: IO Integer
  tmp <- getTemporaryDirectory
  let root = tmp </> ("beta-update-selftest-" ++ show stamp ++ "-" ++ drop 2 (modeArg mode))
  createDirectoryIfMissing True root
  failsRef <- newIORef ([] :: [String])
  countRef <- newIORef (0 :: Int)
  verifiedRef <- newIORef (0 :: Int)
  refusedRef <- newIORef (0 :: Int)
  guardHitsRef <- newIORef (0 :: Int)
  let quiet = mode /= Normal
      check :: String -> String -> Bool -> IO ()
      check tag name ok = do
        modifyIORef' countRef (+ 1)
        unless ok (modifyIORef' failsRef (tag :))
        unless (quiet && ok) (putStrLn ((if ok then "ok   " else "FAIL ") ++ tag ++ " " ++ name))
        hFlush stdout
  sv <- startServer
  result <- try (body root sv check verifiedRef refusedRef guardHitsRef)
  stopServer sv
  ex <- doesDirectoryExist root
  when ex (void (try (removeDirectoryRecursive root) :: IO (Either SomeException ())))
  case result of
    Left (e :: SomeException) -> check "X" ("the run threw: " ++ take 200 (show e)) False
    Right () -> pure ()
  fails <- nub . reverse <$> readIORef failsRef
  n <- readIORef countRef
  verified <- readIORef verifiedRef
  refused <- readIORef refusedRef
  guardHits <- readIORef guardHitsRef
  let witness = verified > 0 && refused > 0 && guardHits == 0
      line
        | null fails && witness =
            "BETA-UPDATE SELFTEST PASS (" ++ show n ++ " checks) verified=" ++ show verified ++ " refused=" ++ show refused
            ++ " guard-installer-requests=" ++ show guardHits ++ " WITNESS=FIRED"
        | otherwise =
            "BETA-UPDATE SELFTEST FAIL (" ++ show (length fails) ++ " groups: " ++ unwords fails ++ "; " ++ show n
            ++ " checks) verified=" ++ show verified ++ " refused=" ++ show refused ++ " guard-installer-requests="
            ++ show guardHits ++ (if witness then " WITNESS=FIRED" else " WITNESS=NOT-FIRED")
      fails' = if witness || mode /= Normal then fails else nub (fails ++ ["WITNESS"])
  pure (fails', line)
  where
    body root sv check verifiedRef refusedRef guardHitsRef = do
      pinnedKey <- newKey pinnedName
      otherKey <- newKey "Other Test Signer"
      strangerKey <- newKey "Stranger Signer"
      let trusted = [pinnedKey, otherKey]           -- the stranger's key is not trusted by the test "root"
          verifier = if mode == MockAcceptAll then acceptAllVerifier else testVerifier trusted
          rules = baseRules mode
          setup sid = Setup sid rules testPin verifier Nothing Nothing
          url sid file = baseUrl sv ++ "/" ++ sid ++ "/" ++ file
          shaOf bs = sha256Hex bs
          serveInstaller sid bytes = setRoute sv ("/" ++ sid ++ "/installer.exe") (Serve 200 bytes)
          serveManifest sid j = setRoute sv ("/" ++ sid ++ "/manifest.json") (Serve 200 j)
          installerHits sid = hitsOf sv ("/" ++ sid ++ "/installer.exe")
          refusedLines r = [ l | l <- rnLogs r, "REFUSED" `isInfixOf` l ]
          noFilesLeft r = not (any (\f -> ".part" `isSuffixOf` f || ".exe" `isSuffixOf` f) (rnFiles r))
          downloaded r = case rnOutcome r of
            Checked _ _ (Just (Downloaded _ _)) -> True
            _ -> False
          refusedWith r = case rnOutcome r of
            Checked _ _ (Just (Refused why)) -> Just why
            _ -> Nothing
          countOutcome r = case rnOutcome r of
            Checked _ _ (Just (Downloaded _ _)) -> modifyIORef' verifiedRef (+ 1)
            Checked _ _ (Just (Refused _)) -> modifyIORef' refusedRef (+ 1)
            _ -> pure ()
          -- A refusal: the outcome, nothing left on disk, nothing staged, exactly one log line naming the reason.
          refusal tag what r keyword = do
            countOutcome r
            let why = fromMaybe "" (refusedWith r)
            check tag (what ++ ": refused") (maybe False (const True) (refusedWith r))
            check tag (what ++ ": the reason names " ++ show keyword ++ " (" ++ T.unpack why ++ ")") (T.pack keyword `T.isInfixOf` why)
            check tag (what ++ ": no .part / .exe left " ++ show (rnFiles r)) (noFilesLeft r)
            check tag (what ++ ": nothing staged") (isNothing (usStaged (rnState r)))
            check tag (what ++ ": exactly one REFUSED log line, naming the reason")
                  (case refusedLines r of
                     [l] -> keyword `isInfixOf` l
                     _ -> False)

      payloadBig <- getRandomBytes (4 * 1048576 + 300000) :: IO BS.ByteString   -- crosses one 4 MiB write
      payloadSmall <- getRandomBytes 200000 :: IO BS.ByteString

      -- ---------------------------------------------------------------- independent hash check (C vs crypton)
      cHex <- shaOf payloadSmall
      check "H1" "the viewer's SHA-256 (C) equals crypton's on the test installer"
            (cHex == T.pack (show (CH.hashWith CH.SHA256 payloadSmall)))

      -- ---------------------------------------------------------------- P1: a valid signed update
      let goodBig = signPayload pinnedKey payloadBig
      goodSha <- shaOf goodBig
      serveInstaller "p1" goodBig
      serveManifest "p1" (manifestJson (url "p1" "installer.exe") goodSha (fromIntegral (BS.length goodBig)) False Nothing)
      p1 <- runScenario root sv (setup "p1")
      countOutcome p1
      check "P1" "a valid signed update is downloaded and verified" (downloaded p1)
      check "P1" "the installer URL was asked once" . (== 1) =<< installerHits "p1"
      check "P1" "staged for the next start: the state file names it" $ case usStaged (rnState p1) of
        Just s -> renderVersion (stVersion s) == newVersionT && stSha256 s == goodSha
                  && stSize s == fromIntegral (BS.length goodBig) && stAttempts s == 0
        Nothing -> False
      check "P1" "the staged file is <version>.exe, and no .part is left" (rnFiles p1 == sort ["state.txt", T.unpack newVersionT ++ ".exe"])
      stagedBytes <- BS.readFile (rnDir p1 </> T.unpack newVersionT ++ ".exe")
      check "P1" "the staged bytes are the served bytes" (stagedBytes == goodBig)
      check "P1" "no REFUSED line, one 'verified' line" (null (refusedLines p1) && length (filter ("verified " `isPrefixOf`) (rnLogs p1)) == 1)
      let st1 = rnState p1
      case usStaged st1 of
        Nothing -> check "P1" "next start: nothing staged to run" False
        Just s -> do
          check "P1" "the next start runs it (no other OpenGirl open, updates on)"
                (decideAtStart (biVersion ours) True False st1 == StartRunInstaller s)
          check "P1" "never while another OpenGirl runs: it waits"
                (decideAtStart (biVersion ours) True True st1 == StartWaitForOthers s)
          check "P1" "updates turned off: it waits, not installed"
                (decideAtStart (biVersion ours) False False st1 == StartNormally)
          recheck <- checkFileWith verifier testPin (rnDir p1 </> stagedFileName (stVersion s)) (stSize s) (stSha256 s)
          check "P1" "the start re-check from disk passes (size, sha256, signature, pin)" (either (const False) (const True) recheck)
          -- a planted change of the staged file between two launches: the start re-check refuses it
          BS.writeFile (rnDir p1 </> stagedFileName (stVersion s)) (BS.take 1000 goodBig <> BS.map (+ 1) (BS.drop 1000 goodBig))
          recheck2 <- checkFileWith verifier testPin (rnDir p1 </> stagedFileName (stVersion s)) (stSize s) (stSha256 s)
          check "P1" "a staged file changed on disk is refused at the next start" (either (const True) (const False) recheck2)

      -- ---------------------------------------------------------------- P2: behind a CDN redirect
      let goodSmall = signPayload pinnedKey payloadSmall
      smallSha <- shaOf goodSmall
      setRoute sv "/p2/installer.exe" (Redirect "/p2/cdn/installer.exe")
      setRoute sv "/p2/cdn/installer.exe" (Serve 200 goodSmall)
      serveManifest "p2" (manifestJson (url "p2" "installer.exe") smallSha (fromIntegral (BS.length goodSmall)) False Nothing)
      p2 <- runScenario root sv (setup "p2")
      countOutcome p2
      check "P2" "an installer behind one redirect (a CDN) is downloaded and verified" (downloaded p2)
      cdnHits <- hitsOf sv "/p2/cdn/installer.exe"
      check "P2" "the redirect target was asked once" (cdnHits == 1)

      -- ---------------------------------------------------------------- refusals
      let sizeOf = fromIntegral . BS.length :: BS.ByteString -> Integer
          refuseCase tag sid bytes sha size keyword what = do
            serveInstaller sid bytes
            serveManifest sid (manifestJson (url sid "installer.exe") sha size False Nothing)
            r <- runScenario root sv (setup sid)
            refusal tag what r keyword
      -- R1 truncated: the server promises every byte and closes halfway
      setRoute sv "/r1/installer.exe" (Truncated (BS.length goodSmall) (BS.take (BS.length goodSmall `div` 2) goodSmall))
      serveManifest "r1" (manifestJson (url "r1" "installer.exe") smallSha (sizeOf goodSmall) False Nothing)
      r1 <- runScenario root sv (setup "r1")
      refusal "R1" "truncated download" r1 "partial download"
      -- R2 wrong signer: validly signed by a trusted key that is not the pinned one
      let otherSigned = signPayload otherKey payloadSmall
      otherSha <- shaOf otherSigned
      refuseCase "R2" "r2" otherSigned otherSha (sizeOf otherSigned) "not a pinned signer" "signed by another (trusted) signer"
      -- R3 bad signature: one payload byte changed after signing; the manifest describes the changed file exactly
      let tampered = BS.take 5000 goodSmall <> BS.singleton (BS.index goodSmall 5000 + 1) <> BS.drop 5001 goodSmall
      tamperedSha <- shaOf tampered
      refuseCase "R3" "r3" tampered tamperedSha (sizeOf tampered) "VerifyBadDigest" "changed after signing (bad signature)"
      -- R4 wrong size, both ways
      refuseCase "R4" "r4a" goodSmall smallSha (sizeOf goodSmall - 1) "more bytes than the manifest's size" "manifest size one byte short"
      refuseCase "R4" "r4b" goodSmall smallSha (sizeOf goodSmall + 1) "partial download" "manifest size one byte long"
      -- R5 wrong hash
      wrongSha <- shaOf (BS.reverse goodSmall)
      refuseCase "R5" "r5" goodSmall wrongSha (sizeOf goodSmall) "is not the manifest's" "sha256 not the manifest's"
      -- R6 unsigned
      unsignedSha <- shaOf payloadSmall
      refuseCase "R6" "r6" payloadSmall unsignedSha (sizeOf payloadSmall) "VerifyUnsigned" "not signed at all"
      -- R7 a key nobody trusts
      let strangerSigned = signPayload strangerKey payloadSmall
      strangerSha <- shaOf strangerSigned
      refuseCase "R7" "r7" strangerSigned strangerSha (sizeOf strangerSigned) "VerifyUntrusted" "signed by an untrusted key"
      -- R8 disk full: refused before a byte is asked for
      serveInstaller "r8" goodSmall
      serveManifest "r8" (manifestJson (url "r8" "installer.exe") smallSha (sizeOf goodSmall) False Nothing)
      r8 <- runScenario root sv (setup "r8") { suFree = Just (10 * 1048576) }
      refusal "R8" "disk full" r8 "disk full"
      check "R8" "disk full: the installer URL was never asked" . (== 0) =<< installerHits "r8"

      -- ---------------------------------------------------------------- the guard
      let guardCase tag sid pin rules' required what = do
            serveInstaller sid goodSmall
            setRoute sv ("/" ++ sid ++ "/cdn.exe") (Serve 200 goodSmall)
            serveManifest sid (manifestJson (url sid "installer.exe") smallSha (sizeOf goodSmall) required Nothing)
            r <- runScenario root sv (setup sid) { suPin = pin, suRules = rules' }
            countOutcome r
            ih <- installerHits sid
            mh <- hitsOf sv ("/" ++ sid ++ "/manifest.json")
            modifyIORef' guardHitsRef (+ ih)
            check tag (what ++ ": the manifest was asked (the server was there)") (mh == 1)
            check tag (what ++ ": the installer URL was asked ZERO times (asked " ++ show ih ++ ")") (ih == 0)
            check tag (what ++ ": nothing on disk but the state file") (noFilesLeft r)
            pure r
      g1 <- guardCase "G1" "g1" noPin rules False "no signer pinned"
      check "G1" "no signer pinned: a newer release is offered only (AutoOff: line + link)"
            (case rnOutcome g1 of Checked _ AutoOff Nothing -> True; _ -> False)
      g2 <- guardCase "G2" "g2" noPin rules True "no signer pinned, a REQUIRED update"
      check "G2" "the requirement is still remembered (the line and then update-only, with the download page)"
            (fmap fst (usRequired (rnState g2)) == parseVersion newVersionT)
      -- G3: a manifest URL that redirects to the installer is not followed (with a pin: the guard is the redirect rule)
      setRoute sv "/g3/manifest.json" (Redirect "/g3/installer.exe")
      serveInstaller "g3" goodSmall
      g3 <- runScenario root sv (setup "g3")
      g3hits <- installerHits "g3"
      modifyIORef' guardHitsRef (+ g3hits)
      check "G3" ("a redirected manifest is not followed: installer asked " ++ show g3hits ++ " times") (g3hits == 0)
      check "G3" "a redirected manifest is no manifest" (case rnOutcome g3 of NoManifest why -> "HTTP 302" `T.isInfixOf` why; _ -> False)
      -- G4 / G5: each pin guard alone
      _ <- guardCase "G4" "g4" noPin rules { urRefuseUnpinned = False } False "the arming guard alone"
      g5 <- guardCase "G5" "g5" noPin rules { urArm = unguardedArm } False "the download guard alone"
      check "G5" "the download guard alone: refused before any request, one REFUSED line"
            (case rnOutcome g5 of
               Checked _ (Fetch _) (Just (Refused why)) -> "no signer is pinned" `T.isInfixOf` why && length (refusedLines g5) == 1
               _ -> False)
      -- G6: a source build plans no request at all and pins nobody (this exe is built from the tracked stub)
      check "G6" "a source build (release-stub endpoints): no signer pinned" (null Endpoints.updateSignerNames)
      check "G6" "a source build: the update plan is NoFetch for every answer"
            (and [ updatePlan Endpoints.releaseBuild yes Nothing Endpoints.updateManifestUrl == NoFetch | yes <- [False, True] ])

      -- ---------------------------------------------------------------- required (pure)
      requiredChecks mode check

-- | The manifest's 'required' flag: Q1-Q9.
requiredChecks :: Mode -> (String -> String -> Bool -> IO ()) -> IO ()
requiredChecks mode check = do
  let v t = fromMaybe (error ("bad version " ++ T.unpack t)) (parseVersion t)
      newV = v newVersionT
      oursV = biVersion ours
      sha = T.replicate 64 "b"
      man extra = BS.concat [ "{\"schema\":1,\"newest\":{\"version\":\"", TE.encodeUtf8 newVersionT
                            , "\",\"installer_url\":\"https://updates.example.invalid/i.exe\",\"sha256\":\""
                            , TE.encodeUtf8 sha, "\",\"size\":1000", extra, "}}" ]
      parse bs = case decodeManifest bs of
        Left _ -> Nothing
        Right raw -> either (const Nothing) (Just . fst) (validateManifest HttpsOnly oursV raw)
      reqOf bs = parse bs >>= mRequired
      negOld = mode == NegRequiredIgnored
      -- the base's launch gate: the baked dates and a remembered extension only
      oldLaunchGate t b st = gate BetaDates t b $ case usExtended st of
        Just (ev, ed) | ev == biVersion b -> Just (Manifest Nothing Nothing (Just ed) defaultDownloadPage Nothing)
        _ -> Nothing
      lg = if negOld then oldLaunchGate else launchGate
  check "Q1" "\"required\": true on a newer release requires it" (reqOf (man ",\"required\":true") == Just newV)
  check "Q1" "\"required\": false requires nothing (offered)" (reqOf (man ",\"required\":false") == Nothing)
  check "Q1" "no flag requires nothing (offered)" (reqOf (man "") == Nothing)
  check "Q1" "a non-boolean flag requires nothing" (reqOf (man ",\"required\":\"yes\"") == Nothing)
  check "Q1" "a required release that is not newer than us requires nothing"
        (fmap mRequired (case decodeManifest (man ",\"required\":true") of
                           Right raw -> either (const Nothing) (Just . fst) (validateManifest HttpsOnly newV raw)
                           Left _ -> Nothing) == Just Nothing)
  check "Q1" "a required flag on a dropped newest (http URL) requires nothing"
        (reqOf (BS.concat [ "{\"schema\":1,\"newest\":{\"version\":\"", TE.encodeUtf8 newVersionT
                          , "\",\"installer_url\":\"http://updates.example.invalid/i.exe\",\"sha256\":\"", TE.encodeUtf8 sha
                          , "\",\"size\":1000,\"required\":true}}" ]) == Nothing)
  let mReq = fromMaybe (error "Q: the required manifest did not validate") (parse (man ",\"required\":true"))
      mOff = fromMaybe (error "Q: the plain manifest did not validate") (parse (man ""))
      d0 = today
      st0 = noteRequirement oursV d0 mReq emptyUpdateState
  -- Q2: the first day
  check "Q2" "first learned today" (usRequired st0 == Just (newV, d0))
  check "Q2" "seen again later: the first day stays"
        (usRequired (noteRequirement oursV (addDays 5 d0) mReq st0) == Just (newV, d0))
  check "Q2" "a clock read before the first day: the first day stays (no earlier start, no early update-only)"
        (usRequired (noteRequirement oursV (addDays (-30) d0) mReq st0) == Just (newV, d0))
  check "Q2" "a valid manifest that requires nothing clears it" (usRequired (noteRequirement oursV d0 mOff st0) == Nothing)
  -- Q3: the steps, counted from the first day (the gate the menu uses); the NEG mode swaps in the base's gate
  let gw = if negOld then (\e t b m _ -> gate e t b m) else gateWith
      g n = gPhase (gw BetaDates (addDays n d0) ours (Just mReq) (usRequired st0))
      lastDay = addDays (graceDays - 1) d0
  check "Q3" "day 0 of a requirement: the quiet line, with its last day" (g 0 == PhaseRequired newV lastDay)
  check "Q3" "the last grace day: still the line" (g (graceDays - 1) == PhaseRequired newV lastDay)
  check "Q3" "past grace: update-only (required)" (g graceDays == PhaseUpdateOnly (RequiredPastGrace newV lastDay))
  check "Q3" "not required: offered only (normal phase, the new-beta line when updates are off)"
        (gPhase (gateWith BetaDates (addDays 30 d0) ours (Just mOff) Nothing) == PhaseNormal)
  -- Q4: a launch that skips the menu (item-42 F1 ruling) reads the remembered requirement
  check "Q4" "launch gate past the requirement's grace: update-only"
        (gPhase (lg (addDays graceDays d0) ours st0) == PhaseUpdateOnly (RequiredPastGrace newV lastDay))
  check "Q4" "launch gate within the grace: allowed"
        (case gPhase (lg (addDays 3 d0) ours st0) of PhaseUpdateOnly _ -> False; _ -> True)
  -- Q5: a remembered requirement we already meet counts for nothing
  let newer = buildInfoFromEpoch 1798761600   -- 2027-01-01
  check "Q5" "a requirement for a version not newer than us is ignored"
        (gPhase (launchGate (addDays 40 d0) newer st0) == PhaseNormal)
  -- Q6: the state file
  check "Q6" "the requirement round-trips through the state file" (parseUpdateState (renderUpdateState st0) == st0)
  check "Q6" "a bad date in the file reads as no requirement"
        (usRequired (parseUpdateState (T.replace (T.pack (show d0)) "2026-02-30" (renderUpdateState st0))) == Nothing)
  -- Q7: what the menu shows
  let mvAt n auto prog = MenuView (gw BetaDates (addDays n d0) ours (Just mReq) (usRequired st0)) auto prog Nothing False defaultDownloadPage False
  check "Q7" "the line names the version and its last day, with Update here"
        (surfaceFor (mvAt 0 True ProgressIdle) == SurfaceLine (LineRequired newV lastDay NotStaged)
         && any (\c -> case c of { Button i _ -> i == idLineLink; _ -> False }) (betaMenuCommands 1280 720 (mvAt 0 True ProgressIdle)))
  check "Q7" "with the update staged: no link, it installs at the next start"
        (surfaceFor (mvAt 0 True (ProgressStaged newV)) == SurfaceLine (LineRequired newV lastDay StagedNextStart))
  check "Q7" "Dismiss hides the line, never update-only"
        (surfaceFor (mvAt 0 True ProgressIdle) { mvDismissed = True } == SurfaceNone
         && surfaceIsModal (surfaceFor (mvAt graceDays True ProgressIdle) { mvDismissed = True }))
  -- Q8: the build's own expiry and a requirement: the one that stops the build first is shown
  let old = buildInfoFromEpoch 1789257600   -- 2026-09-13: expires 2026-12-12, grace ends 2026-12-26 (before the requirement's)
      gOld n = gPhase (gw BetaDates (addDays n d0) old (Just mReq) (usRequired st0))
      dateFirst = gPhase (gateWith BetaDates d0 old (Just mReq) Nothing)
      lateBuild = buildInfoFromEpoch 1796083200
  check "Q8" "the build's grace ends first: the grace line (its own date)" (gOld 0 == PhaseGrace && dateFirst == PhaseGrace)
  check "Q8" "a fresh build: the requirement's line" (gPhase (gw BetaDates d0 lateBuild (Just mReq) (usRequired st0)) == PhaseRequired newV lastDay)
  check "Q8" "the build's own end still comes first when it is earlier" (gOld 5 == PhaseUpdateOnly (PastGrace (fromGregorian 2026 12 25)))
  -- Q9: the update that meets it clears it at the start
  let staged = Staged newV sha 1000 "" Nothing 1 True
      afterUpdate = decideAtStart newV True False st0 { usStaged = Just staged }
  check "Q9" "the start after the update clears the met requirement"
        (case afterUpdate of StartAfterUpdate st' -> isNothing (usRequired st'); _ -> False)
  -- I1-I4 [CONSENT] (12-24): without a yes to installing, a downloaded update waits for the button
  let readyS = staged { stAttempts = 0, stLaunched = False }
      ready = emptyUpdateState { usStaged = Just readyS }
      plain = gateWith BetaDates d0 ours (Just mOff) Nothing
      asked may = may || mode == NegInstallUnasked
      menuOf may = MenuView plain True (ProgressStaged newV) Nothing False defaultDownloadPage (waitsForClick (asked may) ready)
      startOf may othersOpen = startWithPermission (asked may) (decideAtStart oursV True othersOpen ready)
  check "I1" "no yes to installing: the start does not run the installer" (startOf False False == StartHeld readyS)
  check "I1" "no yes, another OpenGirl open: held too, not \"installs at a start with none open\""
        (startOf False True == StartHeld readyS)
  check "I2" "with the yes: the start runs it, or waits for the other OpenGirl"
        (startOf True False == StartRunInstaller readyS && startOf True True == StartWaitForOthers readyS)
  check "I3" "no yes: the menu says the update is ready and the click installs it"
        (surfaceFor (menuOf False) == SurfaceLine (LineReady newV)
         && betaActionsFor (menuOf False) [ButtonClicked idGateInstall] == [ActInstallNow])
  check "I3" "with the yes: no line and no button (it installs at the next start)"
        (surfaceFor (menuOf True) == SurfaceNone && null (betaActionsFor (menuOf True) [ButtonClicked idGateInstall]))
  check "I4" "the start after an update is not held: we already run it"
        (case startWithPermission False (decideAtStart newV True False ready) of StartAfterUpdate _ -> True; _ -> False)
  -- I5-I7: the saved answers, read from the settings file's own text: (asked again?, checks?, installs?)
  let readNet s = fromMaybe (error "I: the settings text did not parse") (A.decodeStrict (BS8.pack s)) :: NetworkConfig
      means env nc = ( updateAnswerShown nc == ConsentUnasked
                     , fromMaybe (ncUpdateConsent nc) env == ConsentAllowed
                     , updateMayInstall env nc )
      oldYes = readNet "{\"updateConsent\":\"allowed\"}"
      oldNo = readNet "{\"updateConsent\":\"declined\"}"
      noAnswer = readNet "{}"
      again c nc = fromMaybe (error "I: a saved answer did not read back") (A.decode (A.encode (saveUpdateAnswer c nc)))
  check "I5" "a yes from v0.7.3: asked again, checks, does not install" (means Nothing oldYes == (True, True, False))
  check "I5" "a no from v0.7.3: not asked, no check, no install" (means Nothing oldNo == (False, False, False))
  check "I5" "no answer yet: asked, no check, no install" (means Nothing noAnswer == (True, False, False))
  check "I6" "the new yes, saved and read back: not asked, checks, installs"
        (all ((== (False, True, True)) . means Nothing . again ConsentAllowed) [oldYes, oldNo, noAnswer])
  check "I6" "the new no, saved and read back: not asked, no check, no install"
        (all ((== (False, False, False)) . means Nothing . again ConsentDeclined) [oldYes, oldNo, noAnswer])
  check "I6" "\"check and download only\": not asked again, checks, does not install"
        (means Nothing oldYes { ncInstallConsent = ConsentDeclined } == (False, True, False))
  check "I6" "a yes to installing without the yes to checking installs nothing"
        (not (any (updateMayInstall Nothing) [ nc { ncInstallConsent = ConsentAllowed } | nc <- [oldNo, noAnswer] ]))
  check "I7" "OPENGIRL_FIRSTRUN_CONSENT=allowed lets it check but gives no permission to install"
        ([ (c, i) | nc <- [oldYes, oldNo, noAnswer], (_, c, i) <- [means (Just ConsentAllowed) nc] ] == replicate 3 (True, False))
  check "I7" "OPENGIRL_FIRSTRUN_CONSENT=declined stops both, over a saved yes"
        ([ (c, i) | (_, c, i) <- [means (Just ConsentDeclined) (again ConsentAllowed oldYes)] ] == [(False, False)])
