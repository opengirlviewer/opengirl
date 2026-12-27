{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | [BETAGATE] Build expiry + auto-update, the IO half (Duet queue item 42, 2026-12-06). Pure rules:
-- "Viewer.BetaGate". Design, failure table and test plan: docs/beta-gate/DESIGN.md and TEST_PLAN.md (first on
-- @duet/build-expiry-update-2026-12-06@).
--
-- Where it runs: ONLY the interactive login-menu process (the one a person starts). Its start step may launch a
-- verified installer that was downloaded on an earlier run (only with the person's yes to installing), and then
-- exits; otherwise it starts one worker that
-- fetches the manifest and, when a newer beta exists, downloads + verifies its installer while the person logs in
-- and plays (the menu process stays alive waiting on the world process). Nothing installs mid-session. Replay,
-- direct-credential, resume and worker launches never call this module.
--
-- Flavors: in the user flavor of OUR RELEASE BUILD it is always on (expiry has no opt-out; automatic
-- download+install has one: Preferences > Network, or @OPENGIRL_AUTOUPDATE=0@). [OUTBOUND] (owner ruling
-- 2026-12-13) a user build from source is inert: no expiry, no manifest fetch, no question (it is armed only by
-- Viewer.Release.Endpoints.releaseBuild, and the manifest URL exists only in the release build's generated
-- endpoints). In the dev flavor (the fleet's) it is inert unless @OPENGIRL_UPDATE_TEST=1@, so fleet boxes never
-- expire and never replace a dev exe with a release installer; armed, it fetches only a test URL
-- (@OPENGIRL_UPDATE_MANIFEST_URL@) or the release build's URL, never a literal of its own. The test knobs
-- (@OPENGIRL_UPDATE_*@) exist in the dev flavor only.
--
-- PIN classes: the worker is FREE (POD in: URL, version, paths; POD out: a forced 'Runtime' snapshot published with
-- one atomic write). The menu's per-frame calls ('betaMenuOverlay', 'betaMenuEvents') run on the menu loop, which is
-- that process's render thread (PIN_RENDER, as the import window's calls are); they read the snapshot and never wait
-- on the network or the disk (the one state-file write they cause is forked).
module Viewer.BetaUpdate
  ( setBuildEpoch
  , betaStartupLine
  , betaAtStart
  , betaLaunchCheck
  , betaMenuOverlay
  , betaMenuModal
  , betaMenuEvents
  , betaSignerPin
  ) where

import qualified Viewer.DevRoot as DevRoot   -- [NAME-SCRUB] per-user folder names
import Viewer.LaunchManifest (maskUserPath)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_, void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.IORef
import Data.List (isSuffixOf)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Time.Calendar (Day, addDays)
#ifdef BG_DEV_TOOLS
import Data.Time.Calendar (fromGregorianValid)
#endif
import Data.Time.Clock (UTCTime (..), getCurrentTime)
import Data.Word (Word32)
import Foreign.C.String (CWString, withCWString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import System.Directory (getHomeDirectory, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT

import Viewer.BetaDownload (FileOps (..), GetRequest (..), Transport (..), UpdateRules (..), WorkerEnv (..), gateSummary,
                            productionRules, runUpdateWorker, startWithPermission, waitsForClick)
import Viewer.BetaGate
import Viewer.BetaVerify (CheckedFile (..), SignatureReport (..), checkSignature, clearLaunchCopies,
                          launchCopiesLeft, withVerifiedInstaller)
import Viewer.Config (NetworkConfig (..), ViewerConfig (..), CrashConsent (..), firstRunConsentEnv, loadConfigJSON,
                      updateMayInstall)
import Viewer.StrictPublish (atomicWriteIORefForced)
import Viewer.GUI.Panels (openURLInBrowser)
import qualified Viewer.ReplayHttpClient as HC
import qualified Viewer.Release.Endpoints as Endpoints
import qualified Viewer.SafeFile as SF
import Viewer.UITypes (UICmd, UIEvent)

-- ---------------------------------------------------------------------------------------------------------------
-- Fixed values (the parts a release changes)
-- ---------------------------------------------------------------------------------------------------------------

-- The one URL the viewer asks (a plain GET, no headers of its own: no id, no version, no cookie) is
-- Viewer.Release.Endpoints.updateManifestUrl: 'Nothing' in every source build ([OUTBOUND], owner ruling 2026-12-13).

-- | Whose installer signature we accept: the signing certificate's common name, exactly, from the build
-- ('Viewer.Release.Endpoints.updateSignerNames'). Every build from source has none, so it accepts nobody and its
-- updater downloads nothing ([PINGUARD] 'autoUpdateArmed'): a newer release shows as a line and a link only. Our
-- release build writes the names from a file kept outside every repo (tools/release_endpoints_gen.ps1, the signer
-- file), because a certificate's name is the name of whoever holds it. To read it from a signed installer:
--   (Get-AuthenticodeSignature .\OpenGirl-Setup.exe).SignerCertificate.Subject   -> the CN= part
--   (Get-AuthenticodeSignature .\OpenGirl-Setup.exe).SignerCertificate.Issuer    -> check the prefix below
-- The prefix is the issuer family of Microsoft's identity-verified code-signing certificates; change it if the
-- certificate comes from another CA. Pin the NAME, not a thumbprint: those certificates are re-issued every few days.
betaSignerPin :: SignerPin
betaSignerPin = SignerPin
  { spSignerNames = Endpoints.updateSignerNames
  , spIssuerPrefix = "Microsoft ID Verified CS"
  }

-- | The one-word file a launched installer leaves for the next start ('settleLaunch').
resultFile :: FilePath -> FilePath
resultFile dir = dir </> "setup_result.txt"

-- | Seconds the manifest fetch may take before the menu stops caring (login never waits on it either way).
manifestTimeoutSeconds :: Int
manifestTimeoutSeconds = 5

-- ---------------------------------------------------------------------------------------------------------------
-- Process-wide state (the login-menu process only)
-- ---------------------------------------------------------------------------------------------------------------

data Runtime = Runtime
  { rtBuild       :: !BuildInfo
  , rtToday       :: !Day
  , rtAuto        :: !Bool         -- ^ armed: settings say yes, the folder is usable AND a signer is pinned
  , rtSettingsYes :: !Bool         -- ^ the person's yes to updates, and OPENGIRL_AUTOUPDATE is not 0
  , rtMayInstall  :: !Bool         -- ^ the person said yes to installing; without it only the menu's button installs
  , rtUsable      :: !Bool         -- ^ the updates folder could be made
  , rtPolicy      :: !UrlPolicy
  , rtDir         :: !FilePath
  , rtPin         :: !SignerPin
  , rtManifest    :: !(Maybe Manifest)
  , rtProgress    :: !Progress
  , rtState       :: !UpdateState
  , rtJustUpdated :: !(Maybe Updated)
  , rtDismissed   :: !Bool
  , rtShownSaved  :: !Bool
  }

{-# NOINLINE runtimeRef #-}
runtimeRef :: IORef (Maybe Runtime)
runtimeRef = unsafePerformIO (newIORef Nothing)

-- | Serialises read-modify-write of the state file (the worker and the menu's "shown" mark).
{-# NOINLINE stateLock #-}
stateLock :: MVar ()
stateLock = unsafePerformIO (newMVar ())

{-# NOINLINE buildEpochRef #-}
buildEpochRef :: IORef (Maybe Integer)
buildEpochRef = unsafePerformIO (newIORef Nothing)

-- | OpenGirl.hs hands over the baked build time (BuildStamp.buildEpoch) once, at start-up.
setBuildEpoch :: Integer -> IO ()
setBuildEpoch e = writeIORef buildEpochRef (Just e)
{-# INLINE setBuildEpoch #-}

logLine :: String -> IO ()
logLine s = putStrLn ("[BETAGATE] " ++ s) >> hFlush stdout

-- | Serialises publishers (the worker, the menu, the state writer); readers never take it. Lock order:
-- stateLock before publishLock, never the other way.
{-# NOINLINE publishLock #-}
publishLock :: MVar ()
publishLock = unsafePerformIO (newMVar ())

-- | Apply a change and publish the result fully forced, in one atomic write.
publish :: (Runtime -> Runtime) -> IO ()
publish f = withMVar publishLock $ \_ -> do
  m <- readIORef runtimeRef
  case m of
    Nothing -> pure ()
    Just rt -> do
      rt' <- evaluate (f rt)
      _ <- evaluate (force (rtProgress rt', rtManifest rt', rtState rt', rtJustUpdated rt'))
      atomicWriteIORefForced runtimeRef (Just rt')

-- ---------------------------------------------------------------------------------------------------------------
-- Knobs
-- ---------------------------------------------------------------------------------------------------------------

data Knobs = Knobs
  { kArmed    :: !Bool
  , kToday    :: !(Maybe Day)
  , kBuildDay :: !(Maybe Day)
  , kVersion  :: !(Maybe Version)
  , kUrl      :: !(Maybe Text)
  , kSigner   :: !(Maybe Text)
  , kDir      :: !(Maybe FilePath)
  }

readKnobs :: IO Knobs
#ifdef BG_DEV_TOOLS
readKnobs = do
  -- Dev flavor: inert unless armed; every OPENGIRL_UPDATE_* knob below exists in this flavor only.
  armed <- (== Just "1") <$> lookupEnv "OPENGIRL_UPDATE_TEST"
  today <- (>>= dayOf) <$> lookupEnv "OPENGIRL_UPDATE_NOW"
  bday <- (>>= dayOf) <$> lookupEnv "OPENGIRL_UPDATE_BUILD_DATE"
  ver <- (>>= parseVersion . T.pack) <$> lookupEnv "OPENGIRL_UPDATE_VERSION"
  url <- fmap T.pack <$> lookupEnv "OPENGIRL_UPDATE_MANIFEST_URL"
  signer <- fmap T.pack <$> lookupEnv "OPENGIRL_UPDATE_TEST_SIGNER"
  dir <- lookupEnv "OPENGIRL_UPDATE_DIR"
  pure (Knobs armed today bday ver url signer (dir >>= \d -> if null d then Nothing else Just d))
  where
    dayOf s = case map (T.unpack) (T.splitOn "-" (T.pack s)) of
      [y, m, d] | all (not . null) [y, m, d] -> case (reads y, reads m, reads d) of
        ([(yy, "")], [(mm, "")], [(dd, "")]) -> fromGregorianValid yy mm dd
        _ -> Nothing
      _ -> Nothing

-- | Names the arming knob, so it lives in the dev flavor only (tools/devtools_absence_scan.ps1 marker).
knobsOffLine :: String
knobsOffLine = "off in this dev build (OPENGIRL_UPDATE_TEST=1 arms it)"
#elif defined(BG_CAPTURE)
-- [CAPTURE] capture-only build (OpenSuite, Envy 2026-12-13): the updater is compiled OFF. The public
-- manifest serves the USER kit, so one auto-update would replace this record build with a user exe.
-- No env is read and no signer is named here: OpenSuite updates this build.
readKnobs = pure (Knobs False Nothing Nothing Nothing Nothing Nothing Nothing)

knobsOffLine :: String
knobsOffLine = "off in this build (updates come through OpenSuite)"
#else
-- [OUTBOUND] armed in our release build only (Q2, Envy 12-13: the expiry too); a build from source stays off.
readKnobs = pure (Knobs Endpoints.releaseBuild Nothing Nothing Nothing Nothing Nothing Nothing)

knobsOffLine :: String
knobsOffLine = "off: built from source (no expiry, never asks our servers)"
#endif

-- | %LOCALAPPDATA%\OpenGirl\updates, or the pre-rename folder's when only that exists (per user, writable without elevation even when the viewer is in Program Files).
updatesDir :: Knobs -> IO FilePath
updatesDir k = case kDir k of
  Just d -> pure d
  Nothing -> do
    la <- lookupEnv "LOCALAPPDATA"
    base <- case la of
      Just p | not (null p) -> pure p
      _ -> getHomeDirectory
    dir <- DevRoot.userFolderIn base   -- [NAME-SCRUB] the pre-rename folder when only that exists
    pure (dir </> "updates")

-- | The one line under [BUILD]: what this build's dates are. Printed by every launch (so --smoke-test shows it too).
betaStartupLine :: IO String
betaStartupLine = do
  me <- readIORef buildEpochRef
  pure $ case me of
    Nothing -> "[BETAGATE] build date unknown"
    Just e ->
      let bi = buildInfoFromEpoch e
      in "[BETAGATE] version=" ++ T.unpack (renderVersion (biVersion bi)) ++ " built=" ++ show (biDay bi)
         ++ " expires=" ++ show (effectiveExpiry bi Nothing) ++ " (baked; a manifest can only extend it)"
{-# INLINE betaStartupLine #-}

-- ---------------------------------------------------------------------------------------------------------------
-- Start: before the login menu exists
-- ---------------------------------------------------------------------------------------------------------------

-- | Called once by runPreSession before the chooser. @Just code@: a verified installer was launched; this process
-- must exit with @code@ now (the installer replaces the viewer). @Nothing@: open the chooser as usual. Never throws.
betaAtStart :: IO (Maybe ExitCode)
betaAtStart = do
  r <- try start
  case r of
    Left (e :: SomeException) -> logLine ("start step failed, chooser opens as usual: " ++ take 160 (show e)) >> pure Nothing
    Right x -> pure x
{-# INLINE betaAtStart #-}

start :: IO (Maybe ExitCode)
start = do
  k <- readKnobs
  me <- readIORef buildEpochRef
  case (kArmed k, me) of
    (False, _) -> logLine knobsOffLine >> pure Nothing
    (_, Nothing) -> logLine "off: no build date was handed over" >> pure Nothing
    (True, Just e) -> do
      cfg <- loadConfigJSON "viewer_config.json"
      envOff <- (== Just "0") <$> lookupEnv "OPENGIRL_AUTOUPDATE"
      -- [TPV-FIX2 item 4] (TPV 1.d) Updates run only on the person's own yes to the first-run question (in-world
      -- card, Viewer.GUI.FirstRunConsent; Preferences > Network). Not asked yet or no: no manifest fetch (the worker
      -- below never starts), no download and no install. The baked expiry still applies.
      envAnswer <- firstRunConsentEnv
      let answer = fromMaybe (ncUpdateConsent (vcNetwork cfg)) envAnswer
          consented = answer == ConsentAllowed
          autoCfg = consented && not envOff
          -- [CONSENT] (Envy 12-24) A yes from v0.7.3 or older was to "check and download" only: it goes on doing
          -- that, and a downloaded update waits for the menu's button until the full question has its yes.
          mayInstall = updateMayInstall envAnswer (vcNetwork cfg)
          bi = knobBuild k e
          policy = if isJust (kUrl k) then HttpsOrLoopback else HttpsOnly
          pin = case kSigner k of
            Just cn -> SignerPin [cn] ""          -- dev test certificate: its CN, any issuer
            Nothing -> betaSignerPin
      today <- maybe (utctDay <$> getCurrentTime) pure (kToday k)
      dir <- updatesDir k
      -- A folder that cannot be made only stops downloads: the expiry still applies this launch.
      made <- try (SF.createDirectoryIfMissing dir)
      usable <- case made of
        Left (err :: SomeException) -> do
          logLine ("updates folder not usable (" ++ take 120 (show err) ++ "); no downloads this launch, expiry applies")
          pure False
        Right () -> pure True
      -- [PINGUARD] no signer name pinned = every installer would be refused after its download: do not download.
      let auto = urArm productionRules autoCfg usable pin   -- = autoUpdateArmed; the worker applies the same rule
      when (autoCfg && usable && not auto) $
        logLine "no signer is pinned in this build: no update is downloaded (a newer beta shows as a line + link only)"
      stRead <- if usable then readState dir else pure emptyUpdateState
      let ours = biVersion bi
      logLine ("version=" ++ T.unpack (renderVersion ours) ++ " today=" ++ show today ++ " auto=" ++ onOff auto
               ++ " install=" ++ onOff mayInstall
               ++ (if envOff then " (OPENGIRL_AUTOUPDATE=0)" else "") ++ " dir=" ++ maskUserPath dir
               ++ " signers=" ++ show (length (spSignerNames pin)))
      let continueWith = continueFrom Nothing
          -- refused = the staged file failed its checks at this start: the menu says so (and nothing else would)
          continueFrom :: Maybe Text -> UpdateState -> Maybe Updated -> IO (Maybe ExitCode)
          continueFrom refused st justUpdated = do
            cleanStray dir st
            -- [ITEM42 F2] the FIRST store is a forced publish too (same steps as 'publish', under publishLock): the
            -- worker forked below and the menu read this ref from other threads, so it never holds a thunk.
            withMVar publishLock $ \_ -> do
              rt0 <- evaluate Runtime
                { rtBuild = bi, rtToday = today, rtAuto = auto, rtSettingsYes = autoCfg, rtUsable = usable
                , rtMayInstall = mayInstall
                , rtPolicy = policy, rtDir = dir, rtPin = pin
                , rtManifest = Nothing
                , rtProgress = maybe (maybe ProgressIdle (ProgressStaged . stVersion) (usStaged st)) ProgressRefused refused
                , rtState = st, rtJustUpdated = justUpdated, rtDismissed = False, rtShownSaved = False }
              _ <- evaluate (force (rtProgress rt0, rtManifest rt0, rtState rt0, rtJustUpdated rt0, rtDir rt0))
              atomicWriteIORefForced runtimeRef (Just rt0)   -- heap-checked: beta-gate-selftest HP1-HP3
            logGate "baked" (gateWith BetaDates today bi Nothing (usRequired st))
            -- [OUTBOUND] one pure plan (Viewer.BetaGate.updatePlan, outbound-gate-selftest): no URL = no worker.
            case updatePlan (kArmed k) consented (kUrl k) Endpoints.updateManifestUrl of
              FetchFrom url -> void (forkIO (worker url))
              NoFetch
                | not consented -> logLine ("manifest: not fetched (update answer=" ++ show answer
                                            ++ maybe "" (const " (env)") envAnswer ++ "); the baked date holds")
                | otherwise -> logLine "manifest: not fetched (this build names no update server); the baked date holds"
            pure Nothing
          pendingLine st = case usUpdated st of
            Just u | not (upShown u) -> Just u
            _ -> Nothing
      others <- c_otherInstances
      when (others < 0) (logLine "could not tell whether another OpenGirl is open; assuming none")
      (st0, skipNow) <- settleLastLaunch dir ours stRead
      case startWithPermission mayInstall (decideAtStart ours auto (others > 0) st0) of
        StartNormally -> continueWith st0 (pendingLine st0)
        StartWaitForOthers s -> do
          logLine ("update " ++ T.unpack (renderVersion (stVersion s)) ++ " waits: " ++ show others
                   ++ " other OpenGirl process(es) open; it installs at a start with none open")
          continueWith st0 (pendingLine st0)
        StartAfterUpdate st1 -> do
          forM_ (usStaged st0) (\s -> removeQuiet (dir </> stagedFileName (stVersion s)))
          clearLaunchCopies dir
          writeState dir st1
          logLine ("updated: now running " ++ T.unpack (renderVersion ours) ++ ", installer deleted")
          continueWith st1 (pendingLine st1)
        StartHeld s -> do
          logLine ("update " ++ T.unpack (renderVersion (stVersion s))
                   ++ (if stagedHeld st0 then " is held (cancelled, or it failed twice)" else " is ready (no yes to installing by itself)")
                   ++ ": it installs only from the menu's button")
          continueWith st0 (pendingLine st0)
        StartRunInstaller s | skipNow -> do
          logLine ("update " ++ T.unpack (renderVersion (stVersion s)) ++ " is not started this time; the next start tries again")
          continueWith st0 (pendingLine st0)
        StartRunInstaller s -> do
          let path = dir </> stagedFileName (stVersion s)
              st1 = st0 { usStaged = Just s { stLaunched = True } }
          -- [ITEM42 F3] checked and started from ONE held private copy: the bytes launched are the bytes checked.
          r <- withVerifiedInstaller pin False dir path (stSize s) (stSha256 s) $ \cf copy -> do
                 when (srRevocationUnknown (cfSignature cf)) $
                   logLine "staged installer: revocation unreachable (cached answers only), accepted on the signer pin"
                 -- The mark must be on disk before the launch: without it every start would launch again and exit.
                 marked <- writeStateOk dir st1
                 if marked then launchInstaller dir copy else pure False
          case r of
            Left why -> do
              logLine ("staged installer REFUSED at start (" ++ T.unpack why ++ "); deleted")
              removeQuiet path
              let st2 = st0 { usStaged = Nothing }
              writeState dir st2
              continueFrom (Just why) st2 (pendingLine st2)
            Right launched
              | launched -> do
                  logLine ("installing " ++ T.unpack (renderVersion (stVersion s)) ++ " (failed launches before: "
                           ++ show (stAttempts s) ++ " of " ++ show maxInstallAttempts ++ "); viewer exits")
                  pure (Just ExitSuccess)
              | otherwise -> do   -- Windows did not start it: a failure, known right away
                  let st2 = st0 { usStaged = Just s { stAttempts = stAttempts s + 1 } }
                  writeState dir st2
                  continueWith st2 (pendingLine st2)

-- | 'settleLaunch' with its files: read the word the launched Setup left, count it, write the state, drop the file.
-- Whether that Setup still runs shows in its private copy: Windows does not let a running program be deleted.
settleLastLaunch :: FilePath -> Version -> UpdateState -> IO (UpdateState, Bool)
settleLastLaunch dir ours st = case usStaged st of
  Just s | stLaunched s && ours < stVersion s -> do
    clearLaunchCopies dir
    setupRuns <- launchCopiesLeft dir
    r <- try (BS.readFile (resultFile dir))
    let word = case r of
          Left (_ :: SomeException) -> Nothing
          Right bs -> Just (TE.decodeUtf8With TEE.lenientDecode (BS.take 64 bs))
        (st1, skipNow) = settleLaunch ours setupRuns word st
    logLine ("last launch of " ++ T.unpack (renderVersion (stVersion s)) ++ " ended: "
             ++ (if setupRuns then "Setup still runs" else maybe "no result" (show . T.strip) word)
             ++ "; failed launches: " ++ maybe "-" (show . stAttempts) (usStaged st1) ++ " of " ++ show maxInstallAttempts)
    when (st1 /= st) $ do
      writeState dir st1
      removeQuiet (resultFile dir)
    pure (st1, skipNow)
  _ -> pure (st, False)

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- | The build the gate judges: the baked epoch, with the dev knobs' build-day / version overrides (dev flavor only;
-- the user flavor's knobs are all Nothing). One definition for the menu ('start') and 'betaLaunchCheck'.
knobBuild :: Knobs -> Integer -> BuildInfo
knobBuild k e =
  let baked = buildInfoFromEpoch e
  in baked { biDay = fromMaybe (biDay baked) (kBuildDay k), biVersion = fromMaybe (biVersion baked) (kVersion k) }

-- ---------------------------------------------------------------------------------------------------------------
-- [ITEM42 F1] Launch check: every login that does not open the menu
-- ---------------------------------------------------------------------------------------------------------------

-- | The expiry check for a launch that skips the login menu (the menu gates itself, in 'start'). OpenGirl.hs runs
-- it for every login disposition except the menu: a credential file, a profile, the last-used profile, the legacy
-- card, a TP resume. Not gated: replay (no grid, no login) and the worker / smoke exits. @Just msg@ = this build is
-- past its grace: the launch is refused with @msg@. It reads the state file and never writes it or makes the
-- folder; a folder or file that cannot be read means the baked dates (stricter, never looser). Same tier as the
-- clock (BetaGate 'gate'): it stops the returning tester who never sees the menu, not a determined user.
betaLaunchCheck :: String -> IO (Maybe String)
betaLaunchCheck disp = do
  k <- readKnobs
  me <- readIORef buildEpochRef
  case (kArmed k, me) of
    (False, _) -> pure Nothing
    (_, Nothing) -> logLine ("launch check off: no build date was handed over (disposition=" ++ disp ++ ")") >> pure Nothing
    (True, Just e) -> do
      let bi = knobBuild k e
      today <- maybe (utctDay <$> getCurrentTime) pure (kToday k)
      r <- try (updatesDir k >>= readState)
      st <- case r of
        Left (err :: SomeException) -> do
          logLine ("launch check: updates folder not readable (" ++ take 120 (show err) ++ "); baked dates only")
          pure emptyUpdateState
        Right s -> pure s
      let g = launchGate today bi st
          ours = renderVersion (biVersion bi)
      logGate ("launch disposition=" ++ disp ++ " today=" ++ show today) g
      case gPhase g of
        PhaseUpdateOnly (RequiredPastGrace rv lastDay) -> do
          logLine ("REFUSED disposition=" ++ disp ++ " version=" ++ T.unpack ours ++ ": required update "
                   ++ T.unpack (renderVersion rv) ++ " not taken within its grace, launch refused")
          pure $ Just $ "This OpenGirl version (" ++ T.unpack ours ++ ") needs a required update ("
            ++ T.unpack (renderVersion rv) ++ "). It stopped after " ++ T.unpack (renderDate lastDay)
            ++ ".\n\nDownload the current version from " ++ T.unpack defaultDownloadPage ++ " and install it."
        PhaseUpdateOnly _ -> do
          logLine ("REFUSED disposition=" ++ disp ++ " version=" ++ T.unpack ours ++ ": past grace, launch refused")
          pure $ Just $ "This OpenGirl beta (version " ++ T.unpack ours ++ ") expired on "
            ++ T.unpack (renderDate (gExpiry g)) ++ ", and its " ++ show graceDays ++ "-day grace ended on "
            ++ T.unpack (renderDate (addDays (-1) (gEndDay g))) ++ ".\n\nDownload the current beta from "
            ++ T.unpack defaultDownloadPage ++ " and install it."
        _ -> pure Nothing
{-# INLINE betaLaunchCheck #-}

logGate :: String -> Gate -> IO ()
logGate what g = logLine (gateSummary what g)

-- | Other running processes with this exe's name (-1 = unknown). cbits/bg_installer.c.
foreign import ccall safe "bg_other_instances" c_otherInstances :: IO CInt

-- | ShellExecuteExW "open" (cbits/bg_installer.c): an installer that needs administrator rights gets the normal
-- elevation prompt (CreateProcess cannot show it). 0 = started, 1 = not started (+ Windows error), 7 = not Windows.
foreign import ccall safe "bg_launch_installer"
  c_launchInstaller :: CWString -> CWString -> CWString -> Ptr Word32 -> IO CInt

-- | The installer runs on its own and this process exits right after. Callers start the held private copy
-- ('withVerifiedInstaller', [ITEM42 F3]): the hold only denies writers / renamers / deleters, so the image load
-- (read + execute, read sharing) and an installer that reads its own exe still open it; it closes when this returns.
-- @updates@ is the updates folder: an old result there is deleted first, so the next start reads this launch's.
launchInstaller :: FilePath -> FilePath -> IO Bool
launchInstaller updates path = do
  removeQuiet (resultFile updates)
  r <- try $ withCWString path $ \p -> withCWString (installerCommandLine (resultFile updates)) $ \a ->
         withCWString (takeDirectory path) $ \d ->
         alloca $ \errP -> do
           rc <- c_launchInstaller p a d errP
           err <- peek errP
           pure (rc, err)
  case r of
    Left (e :: SomeException) -> logLine ("installer did not start: " ++ take 160 (show e)) >> pure False
    Right (0, _) -> pure True
    Right (rc, err) -> do
      logLine ("installer did not start (code " ++ show rc ++ ", Windows error " ++ show err
               ++ (if err == 1223 then ": the elevation prompt was declined" else "") ++ ")")
      pure False

-- ---------------------------------------------------------------------------------------------------------------
-- State file
-- ---------------------------------------------------------------------------------------------------------------

stateFile :: FilePath -> FilePath
stateFile dir = dir </> "state.txt"

readState :: FilePath -> IO UpdateState
readState dir = do
  r <- try (BS.readFile (stateFile dir))
  pure $ case r of
    Left (_ :: SomeException) -> emptyUpdateState
    Right bs | BS.length bs > 16384 -> emptyUpdateState
             | otherwise -> parseUpdateState (TE.decodeUtf8With TEE.lenientDecode bs)

-- | Write the whole file through a temp + rename, so a crash mid-write leaves the old file.
writeState :: FilePath -> UpdateState -> IO ()
writeState dir st = void (writeStateOk dir st)

-- | The same, saying whether it reached the disk.
writeStateOk :: FilePath -> UpdateState -> IO Bool
writeStateOk dir st = do
  r <- try $ do
    let tmp = stateFile dir ++ ".tmp"
    SF.writeStrict "BetaUpdate.writeState" tmp (TE.encodeUtf8 (renderUpdateState st))
    SF.renameReplace tmp (stateFile dir)
  case r of
    Left (e :: SomeException) -> logLine ("state file not written: " ++ take 160 (show e)) >> pure False
    Right () -> pure True

-- | Change the state under the lock, publish it, write it.
modifyState :: (UpdateState -> UpdateState) -> IO ()
modifyState f = withMVar stateLock $ \_ -> do
  m <- readIORef runtimeRef
  forM_ m $ \rt -> do
    let st' = f (rtState rt)
    publish (\x -> x { rtState = st' })
    writeState (rtDir rt) st'

-- | Delete what no state line owns: any *.part, any installer that is not the staged one, a stray temp file.
cleanStray :: FilePath -> UpdateState -> IO ()
cleanStray dir st = do
  -- After an update Setup opens this viewer while it is still finishing, so its private copy goes at a later start.
  clearLaunchCopies dir
  r <- try (listDirectory dir)
  case r of
    Left (_ :: SomeException) -> pure ()
    Right names -> forM_ names $ \n -> do
      let keep = n == "state.txt" || maybe False (\s -> n == stagedFileName (stVersion s)) (usStaged st)
          ours = ".part" `isSuffixOf` n || ".exe" `isSuffixOf` n || n == "state.txt.tmp"
      when (ours && not keep) $ do
        removeQuiet (dir </> n)
        logLine ("removed leftover " ++ n)

-- | Delete if there; never throws (a file held open by someone else just stays until a later start).
removeQuiet :: FilePath -> IO ()
removeQuiet p = do
  r <- try (SF.removeIfExists p)
  case r of
    Left (e :: SomeException) -> logLine ("could not delete " ++ p ++ ": " ++ take 120 (show e))
    Right () -> pure ()

-- ---------------------------------------------------------------------------------------------------------------
-- Worker: manifest, then (maybe) the installer. The sequence and every decision are in Viewer.BetaDownload
-- (beta-update-selftest runs the same code against a mock server); here are only the viewer's three outside parts:
-- http-client, Viewer.SafeFile and WinVerifyTrust.
-- ---------------------------------------------------------------------------------------------------------------

-- | PIN_SOLE_FORCER(beta-update-worker): see Viewer.BetaDownload's header. Everything this thread builds reaches
-- the menu only through 'publish' / 'modifyState' (forced to normal form, one atomic write).
worker :: Text -> IO ()
worker url = do
  r <- try (workerBody url)
  case r of
    Left (e :: SomeException) -> do
      logLine ("worker stopped: " ++ take 160 (show e))
      publish (\rt -> case rtProgress rt of
                        ProgressFetching _ _ -> rt { rtProgress = ProgressFailed "worker stopped" }
                        _ -> rt)
    Right () -> pure ()

workerBody :: Text -> IO ()
workerBody url = do
  mrt <- readIORef runtimeRef
  forM_ mrt $ \rt0 -> do
    mgr <- HC.newManager (TLS.tlsManagerSettings
      { HC.managerResponseTimeout = HC.responseTimeoutMicro (manifestTimeoutSeconds * 1000000) })
    let env = WorkerEnv
          { weTransport = httpTransport mgr
          , weFiles = safeFileOps
          , weSignature = checkSignature True          -- full chain, revocation checked online (DESIGN sec 4)
          , wePin = rtPin rt0
          , wePolicy = rtPolicy rt0
          , weBuild = rtBuild rt0
          , weToday = rtToday rt0
          , weSettingsYes = rtSettingsYes rt0
          , weFolderUsable = rtUsable rt0
          , weDir = rtDir rt0
          , weLog = logLine
          , weProgress = \p -> publish (\x -> x { rtProgress = p })
          , weReadState = maybe emptyUpdateState rtState <$> readIORef runtimeRef
          , weModifyState = modifyState
          , wePublishManifest = \m -> publish (\x -> x { rtManifest = Just m })
          }
    void (runUpdateWorker env url)

-- | http-client as the worker's transport: no headers of our own, the request's own redirect count, its response
-- timeout, and (for the manifest) a hard deadline over the whole request.
httpTransport :: HC.Manager -> Transport
httpTransport mgr = Transport $ \gr consume -> do
  let one = do
        req0 <- HC.parseRequest (T.unpack (grUrl gr))
        let req = req0 { HC.redirectCount = grMaxRedirects gr, HC.requestHeaders = []
                       , HC.responseTimeout = HC.responseTimeoutMicro (grTimeoutMicros gr) }
        HC.withResponse req mgr $ \resp ->
          consume (HT.statusCode (HC.responseStatus resp)) (HC.brRead (HC.responseBody resp))
  case grDeadlineMicros gr of
    Nothing -> one
    Just d -> fromMaybe (Left "timed out") <$> timeout d one

-- | Viewer.SafeFile's safe calls (no GHC Handle, no unsafe FFI on a slow volume).
safeFileOps :: FileOps
safeFileOps = FileOps
  { foAppend = \path chunks -> SF.appendLazy "BetaUpdate.download" path (LBS.fromChunks chunks)
  , foRename = SF.renameReplace
  , foRemoveIfExists = removeQuiet
  , foFreeBytes = SF.driveFreeBytes
  }

-- ---------------------------------------------------------------------------------------------------------------
-- The login menu's per-frame calls
-- ---------------------------------------------------------------------------------------------------------------

menuView :: Runtime -> MenuView
menuView rt = MenuView
  { mvGate = gateWith BetaDates (rtToday rt) (rtBuild rt) (rtManifest rt) (usRequired (rtState rt))
  , mvAutoUpdate = rtAuto rt
  , mvProgress = rtProgress rt
  , mvJustUpdated = rtJustUpdated rt
  , mvDismissed = rtDismissed rt
  , mvPage = maybe defaultDownloadPage mDownloadPage (rtManifest rt)
  , mvHeld = waitsForClick (rtMayInstall rt) (rtState rt)
  }

-- | This frame's commands (none when the feature is off for this launch).
betaMenuOverlay :: Float -> Float -> IO [UICmd]
betaMenuOverlay vw vh = do
  m <- readIORef runtimeRef
  case m of
    Nothing -> pure []
    Just rt -> do
      let mv = menuView rt
      -- The "updated to" line counts as shown the first frame it is drawn (it then stays up for this launch).
      case surfaceFor mv of
        SurfaceLine (LineUpdated _ _ _) | not (rtShownSaved rt) -> do
          publish (\x -> x { rtShownSaved = True })
          void (forkIO (modifyState (\st -> st { usUpdated = fmap (\u -> u { upShown = True }) (usUpdated st) })))
        _ -> pure ()
      pure (betaMenuCommands vw vh mv)
{-# INLINE betaMenuOverlay #-}

-- | True while the update-only window is up: the chooser behind it gets no clicks.
betaMenuModal :: IO Bool
betaMenuModal = do
  m <- readIORef runtimeRef
  pure (maybe False (surfaceIsModal . surfaceFor . menuView) m)
{-# INLINE betaMenuModal #-}

-- | This frame's clicks. @True@ = leave the login menu now (Quit, or the installer was launched).
betaMenuEvents :: [UIEvent] -> IO Bool
betaMenuEvents evs = do
  m <- readIORef runtimeRef
  case m of
    Nothing -> pure False
    Just rt -> do
      let acts = betaActionsFor (menuView rt) evs
      leave <- mapM (run rt) acts
      pure (or leave)
  where
    run rt act = case act of
      ActDismiss -> publish (\x -> x { rtDismissed = True }) >> logLine "line dismissed" >> pure False
      ActOpenUrl u -> do
        openLinkLogLine openURLInBrowser u >>= logLine
        pure False
      ActQuit -> logLine "update-only: quit" >> pure True
      ActInstallNow -> case usStaged (rtState rt) of
        Nothing -> pure False
        Just s -> do
          let path = rtDir rt </> stagedFileName (stVersion s)
          -- [ITEM42 F3] same as the start path: one held private copy is checked and started.
          r <- withVerifiedInstaller (rtPin rt) False (rtDir rt) path (stSize s) (stSha256 s) $ \_ copy -> do
                 modifyState (\st -> st { usStaged = Just s { stLaunched = True } })
                 launchInstaller (rtDir rt) copy
          case r of
            Left why -> do
              logLine ("staged installer REFUSED (" ++ T.unpack why ++ "); deleted")
              removeQuiet path
              modifyState (\st -> st { usStaged = Nothing })
              publish (\x -> x { rtProgress = ProgressRefused why })
              pure False
            Right launched -> do
              if launched
                then logLine ("installing " ++ T.unpack (renderVersion (stVersion s)) ++ " now; viewer exits")
                else modifyState (\st -> st { usStaged = Just s { stAttempts = stAttempts s + 1 } })
              pure launched
{-# INLINE betaMenuEvents #-}
