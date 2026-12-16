{-# LANGUAGE OverloadedStrings #-}
-- | Viewer.GUI.CrashConsent - BETA row 6 (lane-DEVTOOLS 2026-12-03): the crash-report consent, asked once in its own
-- window and changeable in Preferences > Privacy, plus the one-shot start of the crash bundler (Viewer.CrashBundle).
-- [UICmd] only. The feature ships ON; only the user's answer starts at "not asked" (opt-in: nothing is bundled
-- before a yes).
module Viewer.GUI.CrashConsent
  ( crashLaunchRecord
  , crashConsentInit
  , crashConsentCmds
  , crashConsentOnEvents
  , crashConsentAllowed
  , crashConsentPending
  , consentWindow
  , consentDecision
  , consentIdAllow
  , consentIdDecline
  , consentIdPref
  ) where

import Control.Concurrent (forkIO)
import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (void, when)
import Data.IORef
import Data.Time.Clock (UTCTime, getCurrentTime)
import Foreign.Ptr (Ptr, nullPtr)
import System.IO.Unsafe (unsafePerformIO)
import Viewer.Config (ViewerConfig(..), PrivacyConfig(..), CrashConsent(..))
import Viewer.ConfigOwner (getConfigOwner, configCurrent, configUpdate)
import System.Environment (lookupEnv)
import Viewer.CrashBundle (runCrashBundler, defaultBundlerEnv, dumpDirMirror, handleFinalPath, stdoutHandle,
                           readStateSnapshot, parseConsentEnv, consentIdAllow, consentIdDecline,
                           consentIdPref, consentDecisionB)
import Viewer.UITypes (UICmd(..), UIEvent(..))
import qualified Viewer.GUI.PanelSpec as PanelSpec

-- | The startup hook (OpenGirl, right after [BUILD-ID]; PIN_RENDER caller, a few syscalls): this run's start time,
-- its stdout file (LOGQ's original stdout handle, else the process stdout) and the crash_state.txt snapshot. Never
-- throws, never waits on the bundler, reads no config.
crashLaunchRecord :: String -> Ptr () -> IO ()
crashLaunchRecord bid origOut = do
  r <- try $ do
    t0 <- getCurrentTime
    h <- if origOut == nullPtr then stdoutHandle else pure origOut
    curLog <- handleFinalPath h
    snap <- readStateSnapshot "crash_state.txt"
    crashConsentInit bid t0 curLog snap
  either (\e -> putStrLn ("[CRASHBUNDLE] launch record failed: " ++ show (e :: SomeException))) pure r

-- | What the bundler needs from this launch (fully evaluated before any other thread sees it).
type Launch = (String, UTCTime, Maybe FilePath, Maybe String)

-- | Nothing = the config is not read yet. The config owner is installed after login (initViewerStateA), so the
-- first in-world frame reads the answer once; until then nothing is shown and nothing is bundled.
{-# NOINLINE consentRef #-}
consentRef :: IORef (Maybe CrashConsent)
consentRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE launchRef #-}
launchRef :: IORef (Maybe Launch)
launchRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE startedRef #-}
startedRef :: IORef Bool
startedRef = unsafePerformIO (newIORef False)

-- | Startup, once the build id is published (before login): build id, this run's start, this run's stdout file,
-- and the crash_state.txt text as left by the PREVIOUS run (read before this run reopens it). Reads no config.
crashConsentInit :: String -> UTCTime -> Maybe FilePath -> Maybe String -> IO ()
crashConsentInit bid t0 curLog st = do
  l <- evaluate (force (bid, t0, curLog, st))
  writeIORef launchRef (Just l)
  putStrLn ("[CRASHBUNDLE] launch recorded state=" ++ maybe "none" (const "snapshot") st)
{-# INLINE crashConsentInit #-}

-- | FREE node (PIN taxonomy): the bundler runs on its own thread over POD file I/O and the fully forced launch
-- tuple; it reads no viewer state. At most once per run.
startBundlerOnce :: IO ()
startBundlerOnce = do
  ml <- readIORef launchRef
  case ml of
    Nothing -> pure ()
    Just (bid, t0, curLog, st) -> do
      already <- atomicModifyIORef' startedRef (\s -> (True, s))
      when (not already) $ do
        dd <- dumpDirMirror
        void (forkIO (runCrashBundler (defaultBundlerEnv dd bid t0 curLog st)))

-- | This frame's consent window (empty unless the user has not been asked yet). PIN_RENDER caller. The first call
-- reads OPENGIRL_CRASH_CONSENT (one env read; a valid value wins for this process and is never persisted), else the
-- saved answer (one MVar read), and starts the bundler on a yes. vw / vh = the viewport (client) size in pixels.
crashConsentCmds :: Float -> Float -> IO [UICmd]
crashConsentCmds vw vh = do
  mc <- readIORef consentRef
  c <- case mc of
    Just saved -> pure saved
    Nothing -> do
      envC <- parseConsentEnv <$> lookupEnv "OPENGIRL_CRASH_CONSENT"
      fresh <- case envC of
        Just yes -> do
          let ec = if yes then ConsentAllowed else ConsentDeclined
          putStrLn ("[CRASHBUNDLE] consent=" ++ show ec ++ " (env)")
          pure ec
        Nothing -> do
          saved <- pcCrashReports . vcPrivacy <$> (getConfigOwner >>= configCurrent)
          putStrLn ("[CRASHBUNDLE] consent=" ++ show saved)
          pure saved
      writeIORef consentRef (Just fresh)
      when (fresh == ConsentAllowed) startBundlerOnce
      pure fresh
  pure (consentWindow vw vh c)
{-# INLINE crashConsentCmds #-}

crashConsentAllowed :: IO Bool
crashConsentAllowed = (== Just ConsentAllowed) <$> readIORef consentRef
{-# INLINE crashConsentAllowed #-}

-- | [TPV-FIX2 item 4] True while this window is (or may be) on screen: the answer is not read yet or not given.
-- The first-run card (Viewer.GUI.FirstRunConsent) waits for it, so the two centred windows never overlap.
crashConsentPending :: IO Bool
crashConsentPending = (`notElem` [Just ConsentAllowed, Just ConsentDeclined]) <$> readIORef consentRef
{-# INLINE crashConsentPending #-}

-- | The consent window: centred in the viewport and sized to its content (Envy 12-03, after the cb6A shot showed it
-- at ImGui's default top-left spot, over the side panel, stretched to the full work-band height). A centred FIT
-- window: the engine measures it every frame at the pinned width, so the wrapped text gives one stable height, and
-- places its centre at the viewport centre, clamped on-screen. Fit windows save no layout, so every launch is the same.
consentWindow :: Float -> Float -> CrashConsent -> [UICmd]
consentWindow vw vh ConsentUnasked =
  [ FitWindowCentredAt (vw / 2) (vh / 2) vw vh
  , SetWindowSizeAlways (min 560 (max 240 (vw - 32))) 0   -- pins the width; the height fits the content
  , PanelSpec.panelWindowCommand "CrashConsent"   -- the "Crash reports" window, through its PanelSpec entry (m31 gate)
  , UIText "If OpenGirl crashes, it can make a crash report on this PC:"
  , UIText "the crash dump with its text and folder names blanked out, diagnostic log lines and the build id."
  , UIText "Chat, IMs and passwords are never included. Reports stay on this PC for now (sending is not live yet)."
  , Button consentIdAllow "Allow crash reports"
  , SameLine
  , Button consentIdDecline "No thanks"
  , UIText "You can change this any time in Preferences > Privacy."
  , EndWindow
  ]
consentWindow _ _ _ = []
{-# INLINE consentWindow #-}

-- | The last consent decision in this frame's events, if any (the pure rule is Viewer.CrashBundle.consentDecisionB,
-- checked by crashbundle-selftest; this maps allow / decline onto the saved type).
consentDecision :: [UIEvent] -> Maybe CrashConsent
consentDecision evs = fmap (\yes -> if yes then ConsentAllowed else ConsentDeclined) (consentDecisionB evs)
{-# INLINE consentDecision #-}

-- | Apply a decision: remember it, persist it (viewer_config.json via the config owner), start the bundler on a yes.
crashConsentOnEvents :: [UIEvent] -> IO ()
crashConsentOnEvents evs = case consentDecision evs of
  Nothing -> pure ()
  Just c  -> do
    writeIORef consentRef (Just c)
    o <- getConfigOwner
    configUpdate o (\cfg -> cfg { vcPrivacy = (vcPrivacy cfg) { pcCrashReports = c } })
    putStrLn ("[CRASHBUNDLE] consent=" ++ show c ++ " (user)")
    when (c == ConsentAllowed) startBundlerOnce
{-# INLINE crashConsentOnEvents #-}
