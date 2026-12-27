{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | [BETAGATE] The update worker's whole sequence, with its three outside parts handed in (2026-12-21): the HTTP
-- transport, the file calls and the signature check. "Viewer.BetaUpdate" hands in http-client, "Viewer.SafeFile" and
-- WinVerifyTrust ("Viewer.BetaVerify.checkSignature"); @beta-update-selftest@ hands in a loopback HTTP client against a
-- mock server, plain file calls and a signature scheme whose keys it makes at test time. Everything that DECIDES is
-- here, once: whether this build may download at all (the signer pin), which requests may follow a redirect, when a
-- download is refused, what is deleted, what is logged, and when an installer counts as staged for the next start.
--
-- The sequence ('runUpdateWorker'): one manifest GET (no redirect followed, 64 KB cap, a hard deadline); validate it
-- ("Viewer.BetaGate.validateManifest"); remember its extension and required update in the state file BEFORE anything
-- shows it; decide ("Viewer.BetaGate.decideDownload", armed by "Viewer.BetaGate.autoUpdateArmed"); then, only for
-- 'Fetch', 'downloadVerified': stream to @<version>.exe.part@ hashing as it goes, stop at the first byte over the
-- manifest's size, check the exact size and sha256, rename to @<version>.exe@, check it again FROM DISK (size, sha256,
-- signature, signer pin), and only then write the @staged_*@ lines that let a later start run it. Any refusal deletes
-- the @.part@ and the @.exe@ and logs ONE line: @download of <v> REFUSED: <reason>@.
--
-- [PINGUARD] Two guards keep a build without a pinned signer (every build from source, and any release built
-- without its signer file) from fetching an installer: the arming rule ('autoUpdateArmed': no signer name = no
-- download, the "new beta" line and link only) and, in 'downloadVerified' itself, a refusal before any request. Either
-- one alone keeps the installer URL unasked; the selftest proves each alone.
--
-- PIN class: PIN_SOLE_FORCER(beta-update-worker). The worker is one forkIO'd Haskell thread in the LOGIN-MENU process
-- (never the world process). It is the sole forcer of everything it builds: the fetched bytes, the decoded and
-- validated manifest, the download progress and the new state. It hands them to other threads ONLY through the
-- caller's hooks ('weProgress', 'weModifyState', 'wePublishManifest'), which in the viewer publish a value forced to
-- normal form ("Viewer.BetaUpdate.publish": @evaluate . force@, then one atomic write under its publish lock), so a
-- reader on the menu's render thread never meets a thunk built here and never forces one. It touches no renderer, no
-- GPU object and no scene state.
module Viewer.BetaDownload
  ( -- * The outside parts
    GetRequest (..)
  , Transport (..)
  , FileOps (..)
  , SignatureCheck
    -- * The rules
  , UpdateRules (..)
  , productionRules
  , manifestRequest
  , installerRequest
  , manifestDeadlineMicros
  , startWithPermission
  , waitsForClick
    -- * The worker
  , WorkerEnv (..)
  , WorkerOutcome (..)
  , DownloadOutcome (..)
  , runUpdateWorker
  , runUpdateWorkerWith
  , fetchManifestWith
  , downloadVerified
  , freeSpaceMargin
  , checkFileWith
  , gateSummary
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (Day)
import System.FilePath ((</>))

import Viewer.BetaGate
import Viewer.BetaManifest (decodeManifest)
import Viewer.BetaVerify (CheckedFile (..), SignatureReport (..), checkInstallerFileWith, newSha256, sha256FinalHex,
                          sha256Update)

-- ---------------------------------------------------------------------------------------------------------------
-- The outside parts
-- ---------------------------------------------------------------------------------------------------------------

-- | One GET. No headers of our own (no cookie, no user agent, no id, no version). The redirect count is the
-- caller's RULE, not the transport's choice: the transport follows at most this many.
data GetRequest = GetRequest
  { grUrl           :: !Text
  , grMaxRedirects  :: !Int
  , grTimeoutMicros :: !Int         -- ^ for the response to start
  , grDeadlineMicros :: !(Maybe Int) -- ^ for the whole request, body included ('Nothing' = no deadline)
  } deriving (Show, Eq)

-- | The HTTP transport. @trGet req consume@ makes the request and calls @consume status pull@ while the response is
-- open; @pull@ returns the next body chunk, empty at the end. A redirect the request may not follow reaches
-- @consume@ as its 3xx status. A deadline that passes is @Left "timed out"@. It may throw; the worker catches.
newtype Transport = Transport
  { trGet :: forall a. GetRequest -> (Int -> IO BS.ByteString -> IO (Either Text a)) -> IO (Either Text a) }

-- | The file calls the worker makes (the viewer: "Viewer.SafeFile"'s safe calls).
data FileOps = FileOps
  { foAppend         :: FilePath -> [BS.ByteString] -> IO ()   -- ^ append these chunks, in order
  , foRename         :: FilePath -> FilePath -> IO ()          -- ^ rename, replacing the target
  , foRemoveIfExists :: FilePath -> IO ()
  , foFreeBytes      :: FilePath -> IO (Maybe Integer)         -- ^ free bytes on that drive, if known
  }

-- | Ask the signature scheme about a file on disk (the viewer: WinVerifyTrust through cbits/bg_authenticode.c).
type SignatureCheck = FilePath -> IO SignatureReport

-- ---------------------------------------------------------------------------------------------------------------
-- The rules
-- ---------------------------------------------------------------------------------------------------------------

-- | What the worker may do. The viewer only ever runs 'productionRules' ('runUpdateWorker'); the selftest swaps one
-- field at a time to prove its checks catch a broken rule (an arming rule without the pin, a manifest that follows
-- redirects, a download without its own pin guard).
data UpdateRules = UpdateRules
  { urArm               :: Bool -> Bool -> SignerPin -> Bool
    -- ^ settings say yes -> folder usable -> pin -> may download ('autoUpdateArmed')
  , urManifestRedirects :: !Int    -- ^ 0: a redirected manifest is no manifest
  , urInstallerRedirects :: !Int   -- ^ a CDN may redirect the installer; its sha256 and signature still decide
  , urRefuseUnpinned    :: !Bool   -- ^ 'downloadVerified' refuses before any request when no signer is pinned
  }

productionRules :: UpdateRules
productionRules = UpdateRules
  { urArm = autoUpdateArmed
  , urManifestRedirects = 0
  , urInstallerRedirects = 5
  , urRefuseUnpinned = True
  }

-- | [CONSENT] (Envy 2026-12-24) Without the person's yes to installing, no start runs a downloaded installer: every
-- start that would (now, or once the other OpenGirl is closed) keeps it for the menu's "Install update now" button.
startWithPermission :: Bool -> StartDecision -> StartDecision
startWithPermission mayInstall d = case d of
  StartRunInstaller s | not mayInstall -> StartHeld s
  StartWaitForOthers s | not mayInstall -> StartHeld s
  _ -> d
{-# INLINE startWithPermission #-}

-- | The menu's half of the same rule ('mvHeld'): the button shows when the update was cancelled or failed twice
-- ('stagedHeld'), or when there is no yes to installing.
waitsForClick :: Bool -> UpdateState -> Bool
waitsForClick mayInstall st = stagedHeld st || not mayInstall
{-# INLINE waitsForClick #-}

-- | The manifest's whole-request deadline: 6 s (its response timeout is 5 s). Login never waits on it either way.
manifestDeadlineMicros :: Int
manifestDeadlineMicros = 6 * 1000000

manifestRequest :: UpdateRules -> Text -> GetRequest
manifestRequest rules url = GetRequest url (urManifestRedirects rules) (5 * 1000000) (Just manifestDeadlineMicros)

installerRequest :: UpdateRules -> Text -> GetRequest
installerRequest rules url = GetRequest url (urInstallerRedirects rules) (60 * 1000000) Nothing

-- | Free space the download leaves on the drive beyond the installer itself.
freeSpaceMargin :: Integer
freeSpaceMargin = 64 * 1048576

-- ---------------------------------------------------------------------------------------------------------------
-- The worker
-- ---------------------------------------------------------------------------------------------------------------

data WorkerEnv = WorkerEnv
  { weTransport      :: Transport
  , weFiles          :: FileOps
  , weSignature      :: SignatureCheck
  , wePin            :: !SignerPin
  , wePolicy         :: !UrlPolicy
  , weBuild          :: !BuildInfo  -- ^ this build (its version and build day)
  , weToday          :: !Day
  , weSettingsYes    :: !Bool       -- ^ the person's yes to updates, and OPENGIRL_AUTOUPDATE is not 0
  , weFolderUsable   :: !Bool
  , weDir            :: !FilePath   -- ^ the updates folder
  , weLog            :: String -> IO ()   -- ^ one line, without the [BETAGATE] prefix
  , weProgress       :: Progress -> IO ()
  , weReadState      :: IO UpdateState
  , weModifyState    :: (UpdateState -> UpdateState) -> IO ()   -- ^ change, publish and write the state file
  , wePublishManifest :: Manifest -> IO ()
  }

data DownloadOutcome
  = Downloaded !Staged !CheckedFile   -- ^ every check passed; the staged_* lines are written
  | Refused !Text                     -- ^ the reason (also the one log line); the .part and .exe are deleted
  deriving (Show)

data WorkerOutcome
  = NoManifest !Text                          -- ^ fetch failed or not a manifest: the baked date holds
  | ManifestIgnored !Text                     -- ^ a manifest that validation threw away whole
  | Checked !Manifest !DownloadDecision !(Maybe DownloadOutcome)
  deriving (Show)

-- | The worker as the viewer runs it.
runUpdateWorker :: WorkerEnv -> Text -> IO WorkerOutcome
runUpdateWorker = runUpdateWorkerWith productionRules
{-# INLINE runUpdateWorker #-}

runUpdateWorkerWith :: UpdateRules -> WorkerEnv -> Text -> IO WorkerOutcome
runUpdateWorkerWith rules env url = do
  let ours = biVersion (weBuild env)
      logL = weLog env
  fetched <- fetchManifestWith rules (weTransport env) (wePolicy env) url
  case fetched >>= decodeManifest of
    Left why -> do
      logL ("manifest: none (" ++ T.unpack why ++ "); the baked date holds")
      pure (NoManifest why)
    Right raw -> case validateManifest (wePolicy env) ours raw of
      Left why -> do
        logL ("manifest ignored (" ++ T.unpack why ++ "); the baked date holds")
        pure (ManifestIgnored why)
      Right (m, notes) -> do
        forM_ notes (\n -> logL ("manifest: " ++ T.unpack n))
        -- The extension and the required update are remembered BEFORE anything can act on the manifest: a launch
        -- away from the menu knows only the baked dates + these state lines (DESIGN sec 3, the launch check).
        before <- weReadState env
        let ext = fmap (\d -> (ours, d)) (mExtendUntil m)
            remember s = (noteRequirement ours (weToday env) m s) { usExtended = ext }
            after = remember before
        when (after /= before) $ do
          weModifyState env remember
          when (usExtended after /= usExtended before) $
            logL ("extension remembered: " ++ maybe "none" (show . snd) ext)
          when (usRequired after /= usRequired before) $
            logL ("required update remembered: "
                  ++ maybe "none" (\(rv, d) -> T.unpack (renderVersion rv) ++ " since " ++ show d) (usRequired after))
        wePublishManifest env m
        st <- weReadState env
        logL (gateSummary "manifest" (gateWith BetaDates (weToday env) (weBuild env) (Just m) (usRequired st)))
        let auto = urArm rules (weSettingsYes env) (weFolderUsable env) (wePin env)
            decision = decideDownload ours auto st (mNewest m)
        case decision of
          NoNewer -> logL "up to date"
          AutoOff
            | weSettingsYes env && weFolderUsable env ->
                logL "a newer beta exists; no signer is pinned in this build, so nothing is downloaded (line + link only)"
            | otherwise -> logL "a newer beta exists; automatic updates are off (line + link only)"
          SkippedVersion -> do
            logL "a newer beta exists, but it failed to install twice; not fetched again"
            weProgress env (ProgressFailed "failed to install twice")
          AlreadyStaged -> logL "the newer beta is already downloaded and verified"
          Fetch _ -> pure ()
        out <- case decision of
          Fetch nr -> Just <$> downloadVerified rules env nr
          _ -> pure Nothing
        pure (Checked m decision out)

-- | The one log line for a gate: @gate(<what>) phase=... expires=... update-only-from=... [newer=...]@.
gateSummary :: String -> Gate -> String
gateSummary what g =
  "gate(" ++ what ++ ") phase=" ++ phaseName (gPhase g) ++ " expires=" ++ show (gExpiry g)
  ++ " update-only-from=" ++ show (gEndDay g)
  ++ maybe "" (\nr -> " newer=" ++ T.unpack (renderVersion (nrVersion nr)) ++ (if nrRequired nr then " (required)" else ""))
           (gNewer g)
  where
    phaseName p = case p of
      PhaseNormal -> "normal"
      PhaseNotice -> "notice"
      PhaseGrace -> "grace"
      PhaseRequired v d -> "required(" ++ T.unpack (renderVersion v) ++ ", last day " ++ show d ++ ")"
      PhaseUpdateOnly (PastGrace _) -> "update-only(past-grace)"
      PhaseUpdateOnly (BelowOldestAllowed v) -> "update-only(oldest-allowed=" ++ T.unpack (renderVersion v) ++ ")"
      PhaseUpdateOnly (RequiredPastGrace v _) -> "update-only(required=" ++ T.unpack (renderVersion v) ++ ")"

-- | One plain GET, the rules' redirect count (0 in the viewer), at most 64 KB, a hard deadline.
fetchManifestWith :: UpdateRules -> Transport -> UrlPolicy -> Text -> IO (Either Text BS.ByteString)
fetchManifestWith rules tr policy url
  | not (isAllowedUrl policy url) = pure (Left "manifest URL refused by policy")
  | otherwise = do
      r <- try $ trGet tr (manifestRequest rules url) $ \status pull ->
        if status /= 200
          then pure (Left ("HTTP " <> T.pack (show status)))
          else readCapped pull
      pure $ case r of
        Left (e :: SomeException) -> Left ("fetch failed: " <> T.pack (take 120 (show e)))
        Right x -> x
  where
    readCapped pull = go 0 []
      where go n acc = do
              c <- pull
              if BS.null c then pure (Right (BS.concat (reverse acc)))
              else if n + BS.length c > maxManifestBytes then pure (Left "manifest is over 64 KB")
              else go (n + BS.length c) (c : acc)

-- | Every check of a file already on disk, with the given signature scheme ('checkInstallerFileWith'): size,
-- sha256, then the signature and the pin.
checkFileWith :: SignatureCheck -> SignerPin -> FilePath -> Integer -> Text -> IO (Either Text CheckedFile)
checkFileWith = checkInstallerFileWith
{-# INLINE checkFileWith #-}

-- | Download, verify and stage one installer. See the module header for the order. Never throws.
downloadVerified :: UpdateRules -> WorkerEnv -> NewestRelease -> IO DownloadOutcome
downloadVerified rules env nr = do
  r <- try body
  case r of
    Left (e :: SomeException) -> failWith ("download failed: " <> T.pack (take 120 (show e)))
    Right o -> pure o
  where
    fo = weFiles env
    dir = weDir env
    ver = nrVersion nr
    final = dir </> stagedFileName ver
    part = final ++ ".part"
    total = nrSize nr
    failWith = failAs ProgressFailed
    failAs progress why = do
      _ <- try (foRemoveIfExists fo part) :: IO (Either SomeException ())
      _ <- try (foRemoveIfExists fo final) :: IO (Either SomeException ())
      weLog env ("download of " ++ T.unpack (renderVersion ver) ++ " REFUSED: " ++ T.unpack why)
      weProgress env (progress why)
      pure (Refused why)
    body
      | urRefuseUnpinned rules && null (spSignerNames (wePin env)) =
          failWith "no signer is pinned in this build (nothing was requested)"
      | otherwise = do
          free <- foFreeBytes fo dir
          case free of
            Just f | f < total + freeSpaceMargin ->
              failWith ("disk full: " <> T.pack (show (f `div` 1048576)) <> " MB free, need "
                        <> T.pack (show ((total + freeSpaceMargin) `div` 1048576)) <> " MB")
            _ -> do
              foRemoveIfExists fo part
              weProgress env (ProgressFetching 0 total)
              weLog env ("downloading " ++ T.unpack (renderVersion ver) ++ " (" ++ show total ++ " bytes)")
              streamed <- trGet (weTransport env) (installerRequest rules (nrInstallerUrl nr)) $ \status pull ->
                if status /= 200 then pure (Left ("HTTP " <> T.pack (show status))) else stream pull
              case streamed of
                Left why -> failWith why
                Right (got, hex)
                  | got /= total -> failWith ("partial download: " <> T.pack (show got) <> " of " <> T.pack (show total) <> " bytes")
                  | hex /= nrSha256 nr -> failAs ProgressRefused ("sha256 " <> hex <> " is not the manifest's")
                  | otherwise -> do
                      foRename fo part final
                      -- Again from disk (what will run is the file, not the stream), then the signature and the pin.
                      checked <- checkInstallerFileWith (weSignature env) (wePin env) final total (nrSha256 nr)
                      case checked of
                        Left why -> failAs ProgressRefused why
                        Right cf -> do
                          let staged = Staged ver (nrSha256 nr) total (nrNotes nr) (nrNotesUrl nr) 0 False
                          old <- usStaged <$> weReadState env
                          weModifyState env (\st -> st { usStaged = Just staged })
                          -- an older staged installer, if any, is no longer owned by the state file
                          forM_ old $ \o -> when (stVersion o /= ver) (foRemoveIfExists fo (dir </> stagedFileName (stVersion o)))
                          weProgress env (ProgressStaged ver)
                          let sig = cfSignature cf
                          weLog env ("verified " ++ T.unpack (renderVersion ver) ++ " (signer '" ++ T.unpack (srSigner sig)
                                     ++ "', timestamped=" ++ onOff (srTimestamped sig) ++ ", revocation "
                                     ++ (if srRevocationUnknown sig then "unreachable, accepted on the signer pin" else "checked")
                                     ++ "); ready to install")
                          pure (Downloaded staged cf)
    -- Stream to the .part, 4 MiB per write, hashing every byte; stop at the first byte over the manifest's size.
    stream pull = do
      ctx <- newSha256
      let flushEvery = 4 * 1048576
          loop got pending pendingLen lastShown = do
            c <- pull
            if BS.null c
              then do
                unless (null pending) (foAppend fo part (reverse pending))
                hex <- sha256FinalHex ctx
                pure (Right (got, hex))
              else do
                let got' = got + fromIntegral (BS.length c)
                if got' > total then pure (Left "server sent more bytes than the manifest's size") else do
                  sha256Update ctx c
                  let pending' = c : pending
                      pendingLen' = pendingLen + BS.length c
                  (p2, l2) <- if pendingLen' >= flushEvery
                    then foAppend fo part (reverse pending') >> pure ([], 0)
                    else pure (pending', pendingLen')
                  shown <- if got' - lastShown >= 1048576 || got' == total
                    then weProgress env (ProgressFetching got' total) >> pure got'
                    else pure lastShown
                  loop got' p2 l2 shown
      loop 0 [] (0 :: Int) 0

onOff :: Bool -> String
onOff b = if b then "on" else "off"
