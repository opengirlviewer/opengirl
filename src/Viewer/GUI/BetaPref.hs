{-# LANGUAGE OverloadedStrings #-}
-- | [BETAGATE] The update setting in Preferences > Network (item 42, 2026-12-06).
-- [TPV-FIX2 item 4] (TPV 1.d) The checkbox shows the person's answer to the first-run question (Viewer.GUI.
-- FirstRunConsent): ticked only after a yes. Unticked = not asked yet, or no: no manifest fetch, no download, no
-- install (the expiry still applies). A toggle IS an answer: it saves yes / no to viewer_config.json
-- (network.updateConsent + updateInstallConsent), which the next launch's start step reads. [CONSENT] A yes from v0.7.3
-- or older stays ticked (it checks and downloads), and the line under it says that installing waits for a click.
-- @OPENGIRL_AUTOUPDATE=0@ still turns off the download (not the check) from the environment.
module Viewer.GUI.BetaPref
  ( autoUpdateId
  , autoUpdateRows
  , autoUpdateOnEvents
  ) where

import Control.Monad (forM_)
import Data.Maybe (isNothing)
import System.IO (hFlush, stdout)
import Data.Word (Word32)

import Viewer.Config (CrashConsent (..), NetworkConfig (..), ViewerConfig (..), saveUpdateAnswer, updateMayInstall)
import Viewer.ConfigOwner (configCurrent, configUpdate, getConfigOwner)
import qualified Viewer.Release.Endpoints as Endpoints
import Viewer.UITypes (UICmd (..), UIEvent (..))

-- | Next to the crash-report checkbox (19760-19762); no other surface uses 19770.
autoUpdateId :: Word32
autoUpdateId = 19770
{-# INLINE autoUpdateId #-}

-- | The Network tab's rows. PIN_RENDER caller (the Preferences render); reads the config owner, writes nothing.
-- [OUTBOUND] (owner ruling 2026-12-13) a build from source names no update server (Viewer.Release.Endpoints): one
-- line in place of the checkbox, so no toggle can arm a request.
autoUpdateRows :: IO [UICmd]
autoUpdateRows
  | isNothing Endpoints.updateManifestUrl =
      pure [ ColorText ("This OpenGirl was built from source: it never contacts opengirlviewer.com. "
                        <> "Updates come with the official installer.") 0.5 0.5 0.5 ]
  | otherwise = do
      o <- getConfigOwner
      cfg <- configCurrent o
      let nc = vcNetwork cfg
          ticked = ncUpdateConsent nc == ConsentAllowed
          line | not ticked = "  Off: look at opengirlviewer.com yourself"
               | updateMayInstall Nothing nc =
                   "  Downloads a new version in the background, checks its signature, installs at the next start"
               | otherwise = "  New versions are downloaded and checked; the login screen then shows Install update now"
          -- [CONSENT] a tick never stands beside "install" unless the person said yes to that
          label | ticked && not (updateMayInstall Nothing nc) = "Check opengirlviewer.com for updates and download them"
                | otherwise = "Check opengirlviewer.com for updates, download and install them"
      pure [ Checkbox autoUpdateId label ticked
           , ColorText line 0.5 0.5 0.5 ]
{-# INLINE autoUpdateRows #-}

-- | PIN_RENDER, beside the crash-consent handler: a toggle saves the answer through the config owner (one enqueue).
autoUpdateOnEvents :: [UIEvent] -> IO ()
autoUpdateOnEvents evs = forM_ [ b | CheckboxToggled i b <- evs, i == autoUpdateId ] $ \b -> do
  o <- getConfigOwner
  let answer = if b then ConsentAllowed else ConsentDeclined
  configUpdate o (\cfg -> cfg { vcNetwork = saveUpdateAnswer answer (vcNetwork cfg) })
  putStrLn ("[BETAGATE] update answer=" ++ show answer ++ " (user, Preferences > Network; applies at the next start)")
  hFlush stdout
{-# INLINE autoUpdateOnEvents #-}
