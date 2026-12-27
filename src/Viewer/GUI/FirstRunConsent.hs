{-# LANGUAGE OverloadedStrings #-}
-- | Viewer.GUI.FirstRunConsent - [TPV-FIX2 item 4] (lane-DEVTOOLS 2026-12-09, Envy [7a9f2e]): the first-run questions
-- card. Two features ask before they run, each with an explicit Yes and No and no answer picked in advance:
--
--   * updates (TPV 1.d): "Check opengirlviewer.com for updates, download and install them?" Until a yes, the start
--     step (Viewer.BetaUpdate) fetches no manifest, downloads nothing and installs nothing. Applies from the next start.
--     [CONSENT] A yes from v0.7.3 or older covered checking and downloading only, so it is asked once more; the card
--     then says why, and offers to leave it at that.
--     [OUTBOUND] asked only in our release build ('firstRunAsksUpdates'); a build from source never contacts our
--     servers, so its card asks the RLV question alone.
--   * RLV (TPV 2.j): RLV's @version reply sends our software's name to other people's scripts. Until a yes, RLV is
--     off (Viewer.Frame.ViewerStateInit sets it from the saved answer before any RLV message is processed); a yes
--     turns it on at once.
--
-- The features ship ON in the sense the project rule means: both are offered on the very first start, and a
-- yes keeps them on for good. Answers are saved in viewer_config.json (network.updateConsent, privacy.rlv); the
-- Preferences > Network checkbox and the RLV Status panel's "RLV Enabled" toggle show and change the same answers.
-- The card is drawn in-world (the config owner exists from login on), after the crash-report window is answered,
-- so the two centred windows never overlap. @OPENGIRL_FIRSTRUN_CONSENT=allowed|declined@ answers both for this
-- process only (automated runs), and then the card never shows. [UICmd] only.
module Viewer.GUI.FirstRunConsent
  ( firstRunCmds
  , firstRunOnEvents
  , firstRunWindow
  , firstRunAsksUpdates
  , firstRunUpdateQuestion
  , firstRunRlvQuestion
  , firstRunIdUpdateYes
  , firstRunIdUpdateNo
  , firstRunIdUpdateOnlyGet
  , firstRunIdRlvYes
  , firstRunIdRlvNo
  ) where

import Control.Monad (forM_, when)
import Data.IORef
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Word (Word32)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Config (ViewerConfig(..), PrivacyConfig(..), NetworkConfig(..), CrashConsent(..), firstRunConsentEnv,
                      saveUpdateAnswer, updateAnswerShown)
import Viewer.ConfigOwner (getConfigOwner, configCurrent, configUpdate)
import Viewer.GUI.CrashConsent (crashConsentPending)
import qualified Viewer.GUI.PanelSpec as PanelSpec
import qualified Viewer.Release.Endpoints as Endpoints
import Viewer.RLVState (RLVStateData(rlvEnabled))
import Viewer.UITypes (UICmd(..), UIEvent(..))

-- | The card's buttons: next to the update checkbox (19770); 19771-19774 had no other user at 0c9d00837.
firstRunIdUpdateYes, firstRunIdUpdateNo, firstRunIdRlvYes, firstRunIdRlvNo, firstRunIdUpdateOnlyGet :: Word32
firstRunIdUpdateYes = 19771
firstRunIdUpdateNo  = 19772
firstRunIdRlvYes    = 19773
firstRunIdRlvNo     = 19774
firstRunIdUpdateOnlyGet = 19775
{-# INLINE firstRunIdUpdateYes #-}
{-# INLINE firstRunIdUpdateNo #-}
{-# INLINE firstRunIdRlvYes #-}
{-# INLINE firstRunIdRlvNo #-}
{-# INLINE firstRunIdUpdateOnlyGet #-}

-- | The two questions, word for word (the website's description of this card quotes them).
firstRunUpdateQuestion, firstRunRlvQuestion :: Text
firstRunUpdateQuestion = "Check opengirlviewer.com for updates, download and install them?"
firstRunRlvQuestion =
  "Turn on RLV? Scripted items (collars, HUDs) can then restrict your viewer, and RLV tells them it is running."
{-# INLINE firstRunUpdateQuestion #-}
{-# INLINE firstRunRlvQuestion #-}

-- | [CONSENT] Why the card asks about updates.
data UpdateAsk
  = AskAll          -- ^ no answer yet: check, download and install
  | AskInstall      -- ^ this run began with a yes to checking and downloading: asked once more, because of installing
  | LeftAtDownload  -- ^ answered, just now or in an earlier run: check and download only
  deriving (Eq)

-- | Set with 'answersRef', and by a click on "Check and download only".
{-# NOINLINE updateAskRef #-}
updateAskRef :: IORef UpdateAsk
updateAskRef = unsafePerformIO (newIORef AskAll)

-- | (update answer, RLV answer) as this run knows them. Nothing = not read yet (the first in-world frame reads them).
{-# NOINLINE answersRef #-}
answersRef :: IORef (Maybe (CrashConsent, CrashConsent))
answersRef = unsafePerformIO (newIORef Nothing)

-- | This frame's card (empty once both questions are answered, and while the crash-report window is up). PIN_RENDER
-- caller. The first call reads OPENGIRL_FIRSTRUN_CONSENT (a valid value answers both for this process, never saved),
-- else the saved answers (one MVar read). vw / vh = the viewport (client) size in pixels.
firstRunCmds :: Float -> Float -> IO [UICmd]
firstRunCmds vw vh = do
  m <- readIORef answersRef
  answers <- case m of
    Just a -> pure a
    Nothing -> do
      envA <- firstRunConsentEnv
      a <- case envA of
        Just c -> pure (c, c)
        Nothing -> do
          cfg <- getConfigOwner >>= configCurrent
          let nc = vcNetwork cfg
          when (ncUpdateConsent nc == ConsentAllowed) $ case ncInstallConsent nc of
            ConsentUnasked  -> writeIORef updateAskRef AskInstall
            ConsentDeclined -> writeIORef updateAskRef LeftAtDownload
            ConsentAllowed  -> pure ()
          pure (updateAnswerShown nc, pcRlv (vcPrivacy cfg))
      putStrLn ("[FIRSTRUN] updates=" ++ show (fst a) ++ " rlv=" ++ show (snd a)
                ++ maybe "" (const " (env)") envA)
      hFlush stdout
      writeIORef answersRef (Just a)
      pure a
  crashUp <- crashConsentPending
  why <- readIORef updateAskRef
  pure (if crashUp then [] else firstRunWindow firstRunAsksUpdates why vw vh answers)
{-# INLINE firstRunCmds #-}

-- | [OUTBOUND] Whether this build asks the update question at all (owner ruling 2026-12-13): only our release build
-- names an update server (Viewer.Release.Endpoints). A build from source never contacts it, so it never asks.
firstRunAsksUpdates :: Bool
firstRunAsksUpdates = isJust Endpoints.updateManifestUrl
{-# INLINE firstRunAsksUpdates #-}

-- | The card: centred in the viewport, width pinned, height fitted to the content (the crash-report window's rule).
-- An answered question shows its answer in place of its buttons; the card goes when every question it asks is
-- answered. @ask@ = 'firstRunAsksUpdates' (False: the RLV question alone; the update answer is ignored).
-- @why@ = 'updateAskRef'.
firstRunWindow :: Bool -> UpdateAsk -> Float -> Float -> (CrashConsent, CrashConsent) -> [UICmd]
firstRunWindow ask why vw vh (upd, rlv)
  | (not ask || upd /= ConsentUnasked) && rlv /= ConsentUnasked = []
  | otherwise =
      [ FitWindowCentredAt (vw / 2) (vh / 2) vw vh
      , SetWindowSizeAlways (min 560 (max 240 (vw - 32))) 0
      , PanelSpec.panelWindowCommand "FirstRunConsent"   -- "Before you start", through its PanelSpec entry (m31 gate)
      , UIText opening
      , Separator
      ]
      ++ (if ask
            then UIText firstRunUpdateQuestion
                 : (if why == LeftAtDownload
                      then [ ColorText "  Your answer: check and download only" 0.5 0.5 0.5 ]
                      else row upd firstRunIdUpdateYes "Yes, check and install" firstRunIdUpdateNo "No, don't check")
                 -- on its own line, so a narrow window or large text cannot cut it off
                 ++ [ Button firstRunIdUpdateOnlyGet "Check and download only" | why == AskInstall, upd == ConsentUnasked ]
                 ++ [Separator]
            else [])
      ++ [ UIText firstRunRlvQuestion ]
      ++ row rlv firstRunIdRlvYes "Yes, turn on RLV" firstRunIdRlvNo "No, keep RLV off"
      ++ [ Separator
         , UIText (if ask then "You can change these any time: updates in Preferences > Network, RLV in the RLV Status panel."
                          else "You can change this any time in the RLV Status panel.")
         , EndWindow
         ]
  where
    opening
      | ask && why /= AskAll && upd /= ConsentUnasked = "One question left. RLV stays off until you say yes."
      | ask && why == AskInstall = "OpenGirl already checks for updates and downloads them, as you allowed. It can now install them too."
      | ask = "Two questions before you start. Nothing here is turned on until you say yes."
      | otherwise = "One question before you start. Nothing here is turned on until you say yes."
    row ConsentUnasked yesId yesLabel noId noLabel = [ Button yesId yesLabel, SameLine, Button noId noLabel ]
    row ConsentAllowed _ _ _ _  = [ ColorText "  Your answer: yes" 0.5 0.5 0.5 ]
    row ConsentDeclined _ _ _ _ = [ ColorText "  Your answer: no" 0.5 0.5 0.5 ]
{-# INLINE firstRunWindow #-}

-- | Apply this frame's answers (PIN_RENDER, beside the crash-consent handler): remember, save through the config
-- owner (one enqueue each), and switch RLV at once. The update answer applies from the next start.
firstRunOnEvents :: RLVStateData -> [UIEvent] -> IO ()
firstRunOnEvents st evs = forM_ [ i | ButtonClicked i <- evs ] $ \i -> do
  when (i == firstRunIdUpdateYes || i == firstRunIdUpdateNo) $ do
    let c = if i == firstRunIdUpdateYes then ConsentAllowed else ConsentDeclined
    modifyIORef' answersRef (fmap (\(_, r) -> (c, r)))
    o <- getConfigOwner
    configUpdate o (\cfg -> cfg { vcNetwork = saveUpdateAnswer c (vcNetwork cfg) })
    putStrLn ("[FIRSTRUN] updates=" ++ show c ++ " (user; applies at the next start)")
    hFlush stdout
  when (i == firstRunIdUpdateOnlyGet) $ do   -- installing: no. Checking and downloading keep their yes.
    modifyIORef' answersRef (fmap (\(_, r) -> (ConsentDeclined, r)))
    writeIORef updateAskRef LeftAtDownload
    o <- getConfigOwner
    configUpdate o (\cfg -> cfg { vcNetwork = (vcNetwork cfg) { ncUpdateConsent = ConsentAllowed, ncInstallConsent = ConsentDeclined } })
    putStrLn "[FIRSTRUN] updates=ConsentAllowed install=ConsentDeclined (user; applies at the next start)"
    hFlush stdout
  when (i == firstRunIdRlvYes || i == firstRunIdRlvNo) $ do
    let c = if i == firstRunIdRlvYes then ConsentAllowed else ConsentDeclined
    modifyIORef' answersRef (fmap (\(u, _) -> (u, c)))
    writeIORef (rlvEnabled st) (c == ConsentAllowed)
    o <- getConfigOwner
    configUpdate o (\cfg -> cfg { vcPrivacy = (vcPrivacy cfg) { pcRlv = c } })
    putStrLn ("[FIRSTRUN] rlv=" ++ show c ++ " (user; RLV " ++ (if c == ConsentAllowed then "on" else "off") ++ " now)")
    hFlush stdout
{-# INLINE firstRunOnEvents #-}
