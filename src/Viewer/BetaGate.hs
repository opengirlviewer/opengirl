{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}

-- | [BETAGATE] Build expiry + auto-update, the PURE half (Duet queue item 42, 2026-12-06).
--
-- Rulings (owner + Envy, 12-06): every build runs 90 days from its build date; nothing shows until 14 days before
-- expiry; then one small dismissible line at login; 14 days of grace after expiry with the same quiet line; then
-- update-only. A manifest on opengirlviewer.com names the newest beta, its installer and sha256, and an
-- oldest-allowed version that can require an update or retire a build; it can also extend one build. Site down:
-- the baked date holds. Low security on purpose (a clock rollback beats it).
--
-- Everything here is pure and total: the dates, the manifest checks, which line or window the login menu shows,
-- what a click means, and the small state file. The IO (fetch, download, verify, spawn) is in
-- "Viewer.BetaUpdate"; the JSON shape is read in "Viewer.BetaManifest"; the selftest is @beta-gate-selftest@.
-- Design and failure table: docs/beta-gate/DESIGN.md (first on @duet/build-expiry-update-2026-12-06@).
module Viewer.BetaGate
  ( -- * Versions and the baked build date
    Version (..)
  , parseVersion
  , renderVersion
  , versionFromEpoch
  , BuildInfo (..)
  , buildInfoFromEpoch
  , lifetimeDays
  , noticeDays
  , graceDays
    -- * Manifest
  , RawManifest (..)
  , RawNewest (..)
  , RawExtension (..)
  , emptyRawManifest
  , UrlPolicy (..)
  , NewestRelease (..)
  , Manifest (..)
  , validateManifest
  , isAllowedUrl
  , maxManifestBytes
  , maxInstallerBytes
  , maxNotesBytes
  , maxExtensions
  , defaultDownloadPage
  , clipUtf8
    -- * Whether this launch asks a server at all ([OUTBOUND])
  , UpdatePlan (..)
  , updatePlan
    -- * The gate
  , Entitlement (..)
  , UpdateOnlyReason (..)
  , Phase (..)
  , Gate (..)
  , gate
  , gateWith
  , launchGate
  , noteRequirement
  , effectiveExpiry
    -- * What the login menu shows
  , Progress (..)
  , MenuView (..)
  , Surface (..)
  , LineKind (..)
  , StagedHow (..)
  , surfaceFor
  , surfaceIsModal
  , betaMenuCommands
  , renderDate
  , betaLineWindowTitle
  , betaGateWindowTitle
    -- * Clicks
  , BetaAction (..)
  , betaActionsFor
  , openLinkLogLine
  , idLineLink
  , idLineDismiss
  , idGateInstall
  , idGatePage
  , idGateQuit
  , idGateUrlText
  , betaIdMin
  , betaIdMax
    -- * The state file, downloads and the install at the next start
  , Staged (..)
  , Updated (..)
  , UpdateState (..)
  , emptyUpdateState
  , renderUpdateState
  , parseUpdateState
  , stagedFileName
  , DownloadDecision (..)
  , decideDownload
  , StartDecision (..)
  , decideAtStart
  , maxInstallAttempts
  , stagedHeld
  , settleLaunch
  , installerCommandLine
  , SignerPin (..)
  , SignerVerdict (..)
  , judgeSigner
  , autoUpdateArmed
  , VerifyCode (..)
  , verifyCodeFromInt
  , isHex64
  ) where

import Control.DeepSeq (NFData (..))
import Data.Char (isAscii, isDigit, isHexDigit, toLower)
import Data.List (intercalate)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import Data.Time.Calendar (Day, addDays, diffDays, fromGregorianValid, toGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word32)
import GHC.Generics (Generic)
import Text.Read (readMaybe)

import Viewer.Release (releaseStage)
import Viewer.UITypes (UICmd (..), UIEvent (..))

-- ---------------------------------------------------------------------------------------------------------------
-- Versions
-- ---------------------------------------------------------------------------------------------------------------

-- | A dotted numeric version. Compared numerically, part by part, with missing parts read as 0, so
-- @2026.12.07.09.30@ == @2026.12.7.9.30@ and @1.0@ == @1.0.0@. Our own builds are @YYYY.MM.DD.HH.MM@ (UTC) of the
-- baked build time ('versionFromEpoch').
newtype Version = Version [Int]
  deriving (Show)

instance NFData Version where
  rnf (Version xs) = rnf xs

instance Eq Version where
  a == b = compare a b == EQ

instance Ord Version where
  compare (Version a) (Version b) = compare (pad a) (pad b)
    where n = max (length a) (length b)
          pad xs = xs ++ replicate (n - length xs) 0

-- | 1 to 6 parts, each 1 to 9 ASCII digits. Anything else is not a version.
parseVersion :: Text -> Maybe Version
parseVersion t
  | T.null t || T.length t > 64 = Nothing
  | otherwise =
      let parts = T.splitOn "." t
      in if length parts < 1 || length parts > 6 || not (all okPart parts)
           then Nothing
           else Version <$> mapM (readMaybe . T.unpack) parts
  where okPart p = not (T.null p) && T.length p <= 9 && T.all (\c -> isAscii c && isDigit c) p
{-# INLINE parseVersion #-}

-- | First part as is, the rest at least two digits: @2026.12.07.09.30@.
renderVersion :: Version -> Text
renderVersion (Version []) = "0"
renderVersion (Version (x : xs)) = T.pack (intercalate "." (show x : map pad2 xs))
  where pad2 n = if n >= 0 && n < 10 then '0' : show n else show n
{-# INLINE renderVersion #-}

-- | The version of a build made at this POSIX time: @YYYY.MM.DD.HH.MM@ in UTC.
versionFromEpoch :: Integer -> Version
versionFromEpoch e =
  let t = posixSecondsToUTCTime (fromInteger e)
      (y, m, d) = toGregorian (utctDay t)
      secs = floor (toRational (utctDayTime t)) :: Integer
  in Version [fromInteger y, m, d, fromInteger (secs `div` 3600), fromInteger ((secs `mod` 3600) `div` 60)]
{-# INLINE versionFromEpoch #-}

-- | What was baked into this exe: the build time (POSIX seconds), its UTC day, and the version made from it.
data BuildInfo = BuildInfo
  { biEpoch   :: !Integer
  , biDay     :: !Day
  , biVersion :: !Version
  } deriving (Show, Eq, Generic, NFData)

buildInfoFromEpoch :: Integer -> BuildInfo
buildInfoFromEpoch e = BuildInfo e (utctDay (posixSecondsToUTCTime (fromInteger e))) (versionFromEpoch e)
{-# INLINE buildInfoFromEpoch #-}

-- | The three rulings, in days.
lifetimeDays, noticeDays, graceDays :: Integer
lifetimeDays = 90
noticeDays = 14
graceDays = 14

-- ---------------------------------------------------------------------------------------------------------------
-- Manifest
-- ---------------------------------------------------------------------------------------------------------------

-- | The manifest as read from JSON, every field optional, nothing checked yet ("Viewer.BetaManifest" fills it).
data RawManifest = RawManifest
  { rmSchema        :: !(Maybe Int)
  , rmNewest        :: !(Maybe RawNewest)
  , rmOldestAllowed :: !(Maybe Text)
  , rmExtend        :: ![RawExtension]
  , rmDownloadPage  :: !(Maybe Text)
  } deriving (Show, Eq)

data RawNewest = RawNewest
  { rnVersion      :: !(Maybe Text)
  , rnInstallerUrl :: !(Maybe Text)
  , rnSha256       :: !(Maybe Text)
  , rnSize         :: !(Maybe Integer)
  , rnNotes        :: !(Maybe Text)
  , rnNotesUrl     :: !(Maybe Text)
  , rnRequired     :: !(Maybe Bool)   -- ^ @"required": true@ (any other value or none = not required)
  } deriving (Show, Eq)

data RawExtension = RawExtension
  { reVersion :: !(Maybe Text)
  , reUntil   :: !(Maybe Text)
  } deriving (Show, Eq)

emptyRawManifest :: RawManifest
emptyRawManifest = RawManifest Nothing Nothing Nothing [] Nothing

-- | The production policy is https only. The dev-flavor test knob may allow a loopback http server.
data UrlPolicy = HttpsOnly | HttpsOrLoopback
  deriving (Show, Eq)

data NewestRelease = NewestRelease
  { nrVersion      :: !Version
  , nrInstallerUrl :: !Text
  , nrSha256       :: !Text      -- ^ 64 lower-case hex digits
  , nrSize         :: !Integer   -- ^ exact byte count of the installer
  , nrNotes        :: !Text      -- ^ one line, at most 'maxNotesBytes' UTF-8 bytes
  , nrNotesUrl     :: !(Maybe Text)
  , nrRequired     :: !Bool      -- ^ the release is a required update (see 'gateWith')
  } deriving (Show, Eq, Generic, NFData)

-- | A checked manifest, already narrowed to what concerns THIS build.
data Manifest = Manifest
  { mNewest        :: !(Maybe NewestRelease)
  , mOldestAllowed :: !(Maybe Version)
  , mExtendUntil   :: !(Maybe Day)     -- ^ the latest @until@ of the entries naming our exact version
  , mDownloadPage  :: !Text
  , mRequired      :: !(Maybe Version)
    -- ^ the newest release's version when it is marked required AND newer than us: an update this build must take.
    -- A required flag on a newest that was dropped, or that is not newer than us, requires nothing.
  } deriving (Show, Eq, Generic, NFData)

maxManifestBytes, maxNotesBytes, maxExtensions :: Int
maxManifestBytes = 65536
maxNotesBytes = 80
maxExtensions = 64

-- | 2 GiB. A size over this is a typo or an attack, not an installer.
maxInstallerBytes :: Integer
maxInstallerBytes = 2147483648

-- | Where "update here" goes when the manifest names no download page (or there is no manifest).
defaultDownloadPage :: Text
defaultDownloadPage = "https://opengirlviewer.com/"

-- | A URL we are willing to fetch or hand to the browser: https (or loopback http in the test policy), printable
-- ASCII with no spaces or backslashes, a host, at most 2048 bytes.
isAllowedUrl :: UrlPolicy -> Text -> Bool
isAllowedUrl policy u =
  T.length u <= 2048 && T.all printable u && hasHost
  where
    printable c = c > ' ' && c <= '~' && c /= '\\' && c /= '"'
    lower = T.toLower u
    https = "https://" `T.isPrefixOf` lower
    loopback = any (`T.isPrefixOf` lower) ["http://127.0.0.1:", "http://127.0.0.1/", "http://localhost:", "http://localhost/"]
    rest = if https then T.drop 8 u else T.drop 7 u
    hasHost = (https || (policy == HttpsOrLoopback && loopback))
              && not (T.null (T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#') rest))
{-# INLINE isAllowedUrl #-}

-- | [OUTBOUND] What the start step's update worker does this launch (owner ruling 2026-12-13: a build from the
-- public source never contacts our servers). 'NoFetch' = no worker starts, no request is made.
data UpdatePlan = NoFetch | FetchFrom Text
  deriving (Eq, Show)

-- | The whole decision, factored out of Viewer.BetaUpdate's start step so outbound-gate-selftest can check it
-- without the network. Arguments: armed (user flavour: our release build only; dev flavour: OPENGIRL_UPDATE_TEST=1),
-- the person's yes to the update question, the dev flavour's test URL, and the release build's manifest URL
-- (Viewer.Release.Endpoints.updateManifestUrl: 'Nothing' in every source build). A test URL wins over the release
-- URL; with neither there is nothing to ask, so a source build plans 'NoFetch' whatever the answers are.
-- OPENGIRL_AUTOUPDATE=0 is not an argument: it stops downloads, never the manifest check (unchanged).
updatePlan :: Bool -> Bool -> Maybe Text -> Maybe Text -> UpdatePlan
updatePlan armed consented testUrl releaseUrl
  | not armed || not consented = NoFetch
  | otherwise = maybe NoFetch FetchFrom (maybe releaseUrl Just testUrl)
{-# INLINE updatePlan #-}

-- | Cut text to at most n UTF-8 bytes on a whole character, and to its first line.
clipUtf8 :: Int -> Text -> Text
clipUtf8 n t0 = go (T.takeWhile (\c -> c /= '\n' && c /= '\r') t0)
  where go t = if BS.length (TE.encodeUtf8 t) <= n then t else go (T.dropEnd 1 t)
{-# INLINE clipUtf8 #-}

isHex64 :: Text -> Bool
isHex64 t = T.length t == 64 && T.all (\c -> isAscii c && isHexDigit c) t
{-# INLINE isHex64 #-}

-- | Check a raw manifest against THIS build's version. @Left reason@ = ignore the whole manifest (as if the site
-- were down: the baked date holds). @Right (manifest, notes)@ = use it; each note names a part that was dropped.
-- A bad part never poisons a good one: a broken @newest@ still lets @oldest_allowed@ and @extend@ count.
validateManifest :: UrlPolicy -> Version -> RawManifest -> Either Text (Manifest, [Text])
validateManifest policy ours raw = case rmSchema raw of
  Nothing -> Left "no schema"
  Just s | s /= 1 -> Left ("schema " <> T.pack (show s) <> " is not 1")
  Just _ ->
    let (newest, nNotes) = case rmNewest raw of
          Nothing -> (Nothing, [])
          Just rn -> case checkNewest rn of
            Left why -> (Nothing, ["newest dropped: " <> why])
            Right (nr, more) -> (Just nr, more)
        (oldest, oNotes) = case rmOldestAllowed raw of
          Nothing -> (Nothing, [])
          Just ot -> case parseVersion ot of
            Nothing -> (Nothing, ["oldest_allowed dropped: not a version"])
            Just ov -> case newest of
              Just nr | ov > nrVersion nr ->
                (Nothing, ["oldest_allowed dropped: above newest " <> renderVersion (nrVersion nr)])
              _ -> (Just ov, [])
        exts = rmExtend raw
        (extTooMany, extList) = (length exts > maxExtensions, take maxExtensions exts)
        parsedExt = map checkExt extList
        mine = [d | Right (v, d) <- parsedExt, v == ours]
        badExt = length [() | Left _ <- parsedExt]
        eNotes = [ "extend: " <> T.pack (show badExt) <> " malformed entries dropped" | badExt > 0 ]
              ++ [ "extend: entries past " <> T.pack (show maxExtensions) <> " ignored" | extTooMany ]
        (page, pNotes) = case rmDownloadPage raw of
          Nothing -> (defaultDownloadPage, [])
          Just p | isAllowedUrl HttpsOnly p -> (p, [])
                 | otherwise -> (defaultDownloadPage, ["download_page dropped: not https"])
        required = case newest of
          Just nr | nrRequired nr && nrVersion nr > ours -> Just (nrVersion nr)
          _ -> Nothing
    in Right ( Manifest newest oldest (if null mine then Nothing else Just (maximum mine)) page required
             , nNotes ++ oNotes ++ eNotes ++ pNotes )
  where
    checkNewest rn = do
      vt <- need "version" (rnVersion rn)
      v <- maybe (Left "version is not a version") Right (parseVersion vt)
      url <- need "installer_url" (rnInstallerUrl rn)
      if isAllowedUrl policy url then Right () else Left "installer_url is not https"
      shaT <- need "sha256" (rnSha256 rn)
      let sha = T.map toLower shaT
      if isHex64 sha then Right () else Left "sha256 is not 64 hex digits"
      size <- need "size" (rnSize rn)
      if size > 0 && size <= maxInstallerBytes then Right () else Left "size out of range"
      let notesRaw = maybe "" id (rnNotes rn)
          notes = clipUtf8 maxNotesBytes notesRaw
          (nurl, uNotes) = case rnNotesUrl rn of
            Nothing -> (Nothing, [])
            Just nu | isAllowedUrl HttpsOnly nu -> (Just nu, [])
                    | otherwise -> (Nothing, ["notes_url dropped: not https"])
          clipNote = [ "notes clipped to " <> T.pack (show maxNotesBytes) <> " bytes" | notes /= notesRaw ]
      Right (NewestRelease v url sha size notes nurl (rnRequired rn == Just True), clipNote ++ uNotes)
    need name = maybe (Left (name <> " missing")) Right
    checkExt re = case (reVersion re >>= parseVersion, reUntil re >>= parseDay) of
      (Just v, Just d) -> Right (v, d)
      _ -> Left ()
{-# INLINE validateManifest #-}

-- | @YYYY-MM-DD@ and nothing else.
parseDay :: Text -> Maybe Day
parseDay t = case T.splitOn "-" t of
  [y, m, d] | T.length y == 4, T.length m == 2, T.length d == 2, T.all isDigit (y <> m <> d) ->
    fromGregorianValid (read (T.unpack y)) (read (T.unpack m)) (read (T.unpack d))
  _ -> Nothing

-- ---------------------------------------------------------------------------------------------------------------
-- The gate
-- ---------------------------------------------------------------------------------------------------------------

-- | Who decides whether this build may run. During the beta it is the build date alone. After the beta the same
-- check becomes a licence check tied to payment: that is a second constructor here and a second arm in 'gate',
-- fed by the same manifest fetch. NOT BUILT (ruling 12-06); this type is the seam.
data Entitlement = BetaDates
  deriving (Show, Eq)

data UpdateOnlyReason
  = PastGrace !Day                 -- ^ the last day of grace was before today
  | BelowOldestAllowed !Version    -- ^ the manifest requires at least this version (a required update or retirement)
  | RequiredPastGrace !Version !Day
    -- ^ a release marked @required@ (this version, newer than us) has been known for longer than the grace days; the
    -- day is the last one this build ran under that requirement
  deriving (Show, Eq, Generic, NFData)

data Phase
  = PhaseNormal                    -- ^ more than 14 days to expiry: nothing shows
  | PhaseNotice                    -- ^ the last 14 days: one dismissible line
  | PhaseGrace                     -- ^ expired, 14 days of grace: the same line
  | PhaseRequired !Version !Day    -- ^ a required update exists: the same quiet line until its last day (the 'Day')
  | PhaseUpdateOnly !UpdateOnlyReason
  deriving (Show, Eq, Generic, NFData)

data Gate = Gate
  { gPhase   :: !Phase
  , gExpiry  :: !Day      -- ^ first day the build counts as expired
  , gEndDay  :: !Day      -- ^ first update-only day (expiry + grace)
  , gNewer   :: !(Maybe NewestRelease)  -- ^ the manifest's newest, when it is newer than us
  } deriving (Show, Eq, Generic, NFData)

-- | Baked expiry (build day + 90), lengthened (never shortened) by a manifest extension for our exact version.
effectiveExpiry :: BuildInfo -> Maybe Manifest -> Day
effectiveExpiry bi mm =
  let baked = addDays lifetimeDays (biDay bi)
  in case mm >>= mExtendUntil of
       Just d | d > baked -> d
       _ -> baked
{-# INLINE effectiveExpiry #-}

-- | Today's phase. An oldest-allowed above us is update-only whatever the date; otherwise the date decides. A clock
-- set before the build day reads as Normal (low security on purpose). No required update: 'gateWith' with none.
gate :: Entitlement -> Day -> BuildInfo -> Maybe Manifest -> Gate
gate e today bi mm = gateWith e today bi mm Nothing
{-# INLINE gate #-}

-- | 'gate' plus a REQUIRED update: the release a manifest marked @required@ ('mRequired') and the first day this
-- build learned of it, as the state file remembers it ('usRequired', written by 'noteRequirement'). The same steps as
-- a build's own expiry (docs/beta-gate/DESIGN.md sec 3), counted from that first day: one quiet dismissible line
-- ('PhaseRequired') for the grace days, then update-only ('RequiredPastGrace'), at the menu AND at every launch that
-- skips it ('launchGate'). A requirement for a version not newer than us counts for nothing. When the build's own
-- dates are also counting down, the line shows whichever of the two stops the build first. A release NOT marked
-- required is only offered (the download, or the "new beta" line and link).
gateWith :: Entitlement -> Day -> BuildInfo -> Maybe Manifest -> Maybe (Version, Day) -> Gate
gateWith BetaDates today bi mm required =
  let expiry = effectiveExpiry bi mm
      endDay = addDays graceDays expiry
      ours = biVersion bi
      newer = case mm >>= mNewest of
        Just nr | nrVersion nr > ours -> Just nr
        _ -> Nothing
      req = case required of
        Just (rv, since) | rv > ours -> Just (rv, addDays graceDays since)   -- the requirement's first update-only day
        _ -> Nothing
      dateCounting = diffDays expiry today <= noticeDays                     -- notice or grace by the build's dates
      phase = case mm >>= mOldestAllowed of
        Just ov | ours < ov -> PhaseUpdateOnly (BelowOldestAllowed ov)
        _ | today >= endDay -> PhaseUpdateOnly (PastGrace (addDays (-1) endDay))
          | Just (rv, rEnd) <- req, today >= rEnd -> PhaseUpdateOnly (RequiredPastGrace rv (addDays (-1) rEnd))
          | Just (rv, rEnd) <- req, not dateCounting || rEnd < endDay -> PhaseRequired rv (addDays (-1) rEnd)
          | today >= expiry -> PhaseGrace
          | dateCounting -> PhaseNotice
          | otherwise -> PhaseNormal
  in Gate phase expiry endDay newer
{-# INLINE gateWith #-}

-- | Remember a valid manifest's required update in the state file, before the menu acts on it (so a launch that
-- skips the menu is held to the same requirement, DESIGN sec 3). The first day stays the day this build FIRST learned
-- of a requirement it has not met yet (a later, newer required release does not restart the count, and a clock read
-- before that day does not move it earlier, which would end the grace days early); a valid manifest that requires
-- nothing (any more) clears it, as it clears an extension.
noteRequirement :: Version -> Day -> Manifest -> UpdateState -> UpdateState
noteRequirement ours today m st = st { usRequired = merged }
  where
    open = case usRequired st of
      Just (rv, since) | rv > ours -> Just (rv, since)
      _ -> Nothing
    merged = case mRequired m of
      Nothing -> Nothing
      Just rv -> Just $ case open of
        Just (ov, since) -> (max ov rv, since)
        Nothing -> (rv, today)
{-# INLINE noteRequirement #-}

-- | [ITEM42 F1] The gate for a launch that does not open the login menu (a credential file, a profile, the legacy
-- card, @--skip-login@, a TP resume). Such a launch fetches no manifest, so it gates on the baked dates, lengthened
-- only by the extension a manifest granted to THIS exact version (remembered by the menu's worker, 'usExtended'),
-- and on a required update the menu's worker remembered ('usRequired'). Nothing else is carried over. Same low-security tier as the clock: the state file is the user's own.
launchGate :: Day -> BuildInfo -> UpdateState -> Gate
launchGate today bi st = gateWith BetaDates today bi remembered (usRequired st)
  where
    remembered = case usExtended st of
      Just (ev, ed) | ev == biVersion bi -> Just (Manifest Nothing Nothing (Just ed) defaultDownloadPage Nothing)
      _ -> Nothing
{-# INLINE launchGate #-}

-- ---------------------------------------------------------------------------------------------------------------
-- What the login menu shows
-- ---------------------------------------------------------------------------------------------------------------

-- | Where the background download stands.
data Progress
  = ProgressIdle                         -- ^ nothing to download (or not yet known)
  | ProgressFetching !Integer !Integer   -- ^ bytes so far, bytes expected
  | ProgressFailed !Text                 -- ^ this launch's download or check failed, or this version failed to install
                                         --   twice (the reason is logged)
  | ProgressRefused !Text                -- ^ an update file was here and failed its checks (size, hash, signature,
                                         --   signer): deleted, never started (the reason is logged)
  | ProgressStaged !Version              -- ^ a verified installer is waiting for the next start
  deriving (Show, Eq, Generic, NFData)

data MenuView = MenuView
  { mvGate        :: !Gate
  , mvAutoUpdate  :: !Bool
  , mvProgress    :: !Progress
  , mvJustUpdated :: !(Maybe Updated)    -- ^ this launch follows an update and the line was not shown yet
  , mvDismissed   :: !Bool               -- ^ the person closed the line this launch
  , mvPage        :: !Text               -- ^ the download page
  , mvHeld        :: !Bool               -- ^ the staged update no longer installs by itself ('stagedHeld')
  } deriving (Show, Eq, Generic, NFData)

-- | What a line says about a downloaded update.
data StagedHow
  = NotStaged          -- ^ none waiting (or automatic updates are off): the line links to the download page
  | StagedNextStart    -- ^ it installs at the next start
  | StagedHeld         -- ^ it was cancelled, or failed twice: only the person's click installs it
  deriving (Show, Eq)

data LineKind
  = LineNotice !Day !StagedHow          -- ^ expires on
  | LineGrace !Day !Day !StagedHow      -- ^ expired on, last day
  | LineRequired !Version !Day !StagedHow  -- ^ the required version, this build's last day under it
  | LineReady !Version             -- ^ a held update, no date to show: the button that installs it
  | LineUpdated !Version !Text !(Maybe Text)
  | LineNewBeta !Version
  | LineRefused                    -- ^ an update file failed its checks and was deleted
  deriving (Show, Eq)

data Surface
  = SurfaceNone
  | SurfaceLine !LineKind
  | SurfaceUpdateOnly !UpdateOnlyReason
  deriving (Show, Eq)

-- | One surface at a time, most urgent first: update-only (a window the chooser cannot be used behind) > grace or
-- required (whichever stops the build first, 'gateWith') > notice > "updated to" > "the update is ready" (a held one)
-- > "new beta available". A dismissed line stays away for the rest of this launch only.
-- "New beta available" shows when automatic updates are off (the opt-out keeps the notice and the link), or when
-- they are on but this launch's download or check failed. A file that failed its checks has its own line (12-23, Envy).
surfaceFor :: MenuView -> Surface
surfaceFor mv = case gPhase g of
  PhaseUpdateOnly r -> SurfaceUpdateOnly r
  _ | mvDismissed mv -> SurfaceNone
  PhaseGrace -> SurfaceLine (LineGrace (gExpiry g) (addDays (-1) (gEndDay g)) staged)
  PhaseRequired rv lastDay -> SurfaceLine (LineRequired rv lastDay staged)
  PhaseNotice -> SurfaceLine (LineNotice (gExpiry g) staged)
  PhaseNormal -> case mvJustUpdated mv of
    Just u -> SurfaceLine (LineUpdated (upVersion u) (upNotes u) (upNotesUrl u))
    Nothing -> case (mvProgress mv, gNewer g) of
      (ProgressStaged v, _) | staged == StagedHeld -> SurfaceLine (LineReady v)
      (ProgressRefused _, _) -> SurfaceLine LineRefused   -- also with no newer version known (the file is gone, say so)
      (_, Just nr) | not (mvAutoUpdate mv) || failed -> SurfaceLine (LineNewBeta (nrVersion nr))
      _ -> SurfaceNone
  where
    g = mvGate mv
    staged = case mvProgress mv of
      ProgressStaged _ | mvAutoUpdate mv -> if mvHeld mv then StagedHeld else StagedNextStart
      _ -> NotStaged
    failed = case mvProgress mv of
      ProgressFailed _ -> True
      _ -> False
{-# INLINE surfaceFor #-}

surfaceIsModal :: Surface -> Bool
surfaceIsModal (SurfaceUpdateOnly _) = True
surfaceIsModal _ = False
{-# INLINE surfaceIsModal #-}

-- | @6 March 2027@.
renderDate :: Day -> Text
renderDate d =
  let (y, m, dd) = toGregorian d
      months = [ "January", "February", "March", "April", "May", "June", "July", "August", "September"
               , "October", "November", "December" ]
  in T.pack (show dd ++ " " ++ (months !! (max 1 (min 12 m) - 1)) ++ " " ++ show y)
{-# INLINE renderDate #-}

-- | Both windows are pre-session (login-menu process only), titled with @##@ so the engine draws them without a
-- title bar; listed in the gate's topLevelWindowExemptions like the import window.
betaLineWindowTitle, betaGateWindowTitle :: Text
betaLineWindowTitle = "##hs_betaline"
betaGateWindowTitle = "##hs_betagate"

-- | Widget ids: 62000-62019, a band no other surface uses (login menu 60000-60999, import window 61000-61999).
idLineLink, idLineDismiss, idGateInstall, idGatePage, idGateQuit, idGateUrlText, betaIdMin, betaIdMax :: Word32
idLineLink = 62000
idLineDismiss = 62001
idGateInstall = 62010
idGatePage = 62011
idGateQuit = 62012
idGateUrlText = 62013   -- the download page as read-only, copyable text (no click meaning)
betaIdMin = 62000
betaIdMax = 62019

-- | The commands for one frame, drawn after the chooser. Only existing UICmd constructors; no state of its own.
betaMenuCommands :: Float -> Float -> MenuView -> [UICmd]
betaMenuCommands vw vh mv = case surfaceFor mv of
  SurfaceNone -> []
  SurfaceLine kind ->
    [ FitWindowCentredAt (vw / 2) (vh - 40) vw vh
    , SetWindowSizeAlways (min 760 (max 240 (vw - 32))) 0
    , BeginWindow "##hs_betaline"
    ] ++ lineBody kind ++
    [ SameLine
    , Button idLineDismiss "Dismiss"
    , EndWindow ]
  SurfaceUpdateOnly reason ->
    [ FitWindowCentredAt (vw / 2) (vh / 2) vw vh
    , SetWindowSizeAlways (min 560 (max 240 (vw - 32))) 0
    , BeginWindow "##hs_betagate"
    , UIText (heading reason)
    , ColorText (detail reason) 0.75 0.75 0.75
    , Separator
    ] ++ progressPart ++ buttons ++ pageAsText ++ [ EndWindow ]
  where
    -- 2026-12-20: real buttons, not text links (a text link did not read as clickable).
    link label = Button idLineLink label
    installNow = Button idGateInstall "Install update now"
    -- What follows a line's text: the link when nothing is downloaded, the install button for a held update.
    lineButton how = case how of
      NotStaged -> [SameLine, link "Update here"]
      StagedNextStart -> []
      StagedHeld -> [SameLine, installNow]
    lineBody kind = case kind of
      LineReady v ->
        [ ColorText ("The update to " <> renderVersion v <> " is ready.") 0.8 0.85 0.95, SameLine, installNow ]
      LineNotice d ready ->
        [ ColorText ("This " <> stage <> " expires on " <> renderDate d <> "." <> stagedTail ready) 0.9 0.85 0.6 ]
        ++ lineButton ready
      LineGrace d lastDay ready ->
        [ ColorText ("This " <> stage <> " expired on " <> renderDate d <> " and stops after " <> renderDate lastDay <> "."
                      <> stagedTail ready) 1.0 0.7 0.45 ]
        ++ lineButton ready
      LineRequired rv lastDay ready ->
        [ ColorText ("Update " <> renderVersion rv <> " is required. This version stops after " <> renderDate lastDay <> "."
                      <> stagedTail ready) 1.0 0.7 0.45 ]
        ++ lineButton ready
      LineUpdated v notes nurl ->
        [ ColorText ("Updated to " <> renderVersion v <> (if T.null notes then "." else ": " <> notes)) 0.7 0.9 0.7 ]
        ++ [ c | Just _ <- [nurl], c <- [SameLine, link "What changed"] ]
      LineNewBeta v ->
        [ ColorText ("A new " <> stage <> " is available: " <> renderVersion v <> ".") 0.8 0.85 0.95, SameLine, link "Get it" ]
      LineRefused ->
        [ ColorText "The update did not pass its safety check and was deleted. Nothing was installed." 1.0 0.7 0.45, SameLine, link "Update here" ]
    -- The stage word comes from ONE place (Viewer.Release.releaseStage): a beta build flips that value, not this text.
    stage = releaseStage
    stagedTail how = case how of
      NotStaged -> ""
      StagedNextStart -> " The update installs next time you start OpenGirl."
      StagedHeld -> " The update is ready."
    heading (PastGrace _) = "This " <> stage <> " has ended."
    heading (BelowOldestAllowed _) = "This version of OpenGirl needs an update."
    heading (RequiredPastGrace _ _) = "This version of OpenGirl needs an update."
    detail (PastGrace lastDay) = "It stopped after " <> renderDate lastDay <> ". Install the new " <> stage <> " to keep using OpenGirl."
    detail (BelowOldestAllowed v) = "Version " <> renderVersion v <> " or newer is required. Install the update to keep using OpenGirl."
    detail (RequiredPastGrace v lastDay) = "Update " <> renderVersion v <> " is required; this version stopped after "
                                           <> renderDate lastDay <> ". Install the update to keep using OpenGirl."
    staged = case mvProgress mv of
      ProgressStaged _ -> mvAutoUpdate mv
      _ -> False
    progressPart = case mvProgress mv of
      ProgressFetching got total | mvAutoUpdate mv && total > 0 ->
        [ UIText "Downloading the update..."
        , ProgressBar (realToFrac (fromIntegral (min got total) / fromIntegral total :: Double)) "" ]
      ProgressStaged v | mvAutoUpdate mv -> [ UIText ("The update to " <> renderVersion v <> " is ready.") ]
      ProgressRefused _ -> [ ColorText "The update did not pass its safety check and was deleted. Use the download page." 1.0 0.7 0.45 ]
      ProgressFailed _ | mvAutoUpdate mv -> [ ColorText "The automatic update did not work. Use the download page." 1.0 0.7 0.45 ]
      _ -> []
    buttons =
      [ c | staged, c <- [installNow, SameLine] ]
      ++ [ Button idGatePage "Open the download page", SameLine, Button idGateQuit "Quit" ]
    -- 2026-12-20: the page's address as text under the buttons, so a browser that never opens strands nobody.
    -- Read-only and copyable (Ctrl+C) when it fits the engine's 127-byte copy box; a longer address is shown
    -- whole as plain text instead of cut short in the box.
    page = mvPage mv
    pageAsText =
      [ ColorText "If the button does not open your browser, copy this address into it:" 0.75 0.75 0.75
      , if BS.length (TE.encodeUtf8 page) <= 127
          then SelectableText idGateUrlText page 0 30
          else ColorText page 0.55 0.75 1.0 ]
{-# INLINE betaMenuCommands #-}

-- ---------------------------------------------------------------------------------------------------------------
-- Clicks
-- ---------------------------------------------------------------------------------------------------------------

data BetaAction
  = ActDismiss
  | ActOpenUrl !Text
  | ActInstallNow
  | ActQuit
  deriving (Show, Eq)

-- | What this frame's clicks mean, given what was on screen. A click on an id the current surface did not draw
-- (a stale event after the surface changed) means nothing.
betaActionsFor :: MenuView -> [UIEvent] -> [BetaAction]
betaActionsFor mv = mapMaybe act
  where
    surface = surfaceFor mv
    staged = case mvProgress mv of
      ProgressStaged _ -> mvAutoUpdate mv
      _ -> False
    act (ButtonClicked i) = case surface of
      SurfaceLine kind
        | i == idLineDismiss -> Just ActDismiss
        | i == idGateInstall && lineStaged kind == StagedHeld -> Just ActInstallNow
        | i == idLineLink -> case kind of
            LineUpdated _ _ nurl -> ActOpenUrl <$> nurl
            _ | lineStaged kind == NotStaged -> Just (ActOpenUrl (mvPage mv))
              | otherwise -> Nothing
      SurfaceUpdateOnly _
        | i == idGateInstall && staged -> Just ActInstallNow
        | i == idGatePage -> Just (ActOpenUrl (mvPage mv))
        | i == idGateQuit -> Just ActQuit
      _ -> Nothing
    act _ = Nothing
    lineStaged kind = case kind of
      LineNotice _ how -> how
      LineGrace _ _ how -> how
      LineRequired _ _ how -> how
      LineReady _ -> StagedHeld
      LineUpdated _ _ _ -> NotStaged
      LineNewBeta _ -> NotStaged
      LineRefused -> NotStaged
{-# INLINE betaActionsFor #-}

-- | One 'ActOpenUrl': open it with the given launcher and return the line to log, which says "opened" ONLY when
-- the launcher reported success. The launcher is a parameter so the selftest can hand in one that fails
-- (2026-12-20: the caller logged "opened <url>" after a launch that started nothing, so the log hid the bug).
openLinkLogLine :: Monad m => (String -> m (Either String ())) -> Text -> m String
openLinkLogLine launch u
  | not (isAllowedUrl HttpsOnly u) = pure "link not opened: not https"
  | otherwise = do
      r <- launch (T.unpack u)
      pure $ case r of
        Right () -> "opened " ++ T.unpack u
        Left why -> "link not opened: " ++ why ++ " (" ++ T.unpack u ++ ")"
{-# INLINE openLinkLogLine #-}

-- ---------------------------------------------------------------------------------------------------------------
-- State file, downloads, install at the next start
-- ---------------------------------------------------------------------------------------------------------------

-- | A downloaded installer that passed size + sha256 + signature checks. Its file is always 'stagedFileName' of
-- its version inside the updates folder: no path is ever read from the state file.
data Staged = Staged
  { stVersion  :: !Version
  , stSha256   :: !Text
  , stSize     :: !Integer
  , stNotes    :: !Text
  , stNotesUrl :: !(Maybe Text)
  , stAttempts :: !Int       -- ^ how often it was launched and did not install ('settleLaunch'); at
                             --   'maxInstallAttempts' it is held: only the person's click installs it
  , stLaunched :: !Bool      -- ^ it was launched and how that ended has not been read yet
  } deriving (Show, Eq, Generic, NFData)

-- | Written when a start finds we now run the staged version (or newer): the "updated to" line, shown once.
data Updated = Updated
  { upVersion  :: !Version
  , upNotes    :: !Text
  , upNotesUrl :: !(Maybe Text)
  , upShown    :: !Bool
  } deriving (Show, Eq, Generic, NFData)

data UpdateState = UpdateState
  { usStaged  :: !(Maybe Staged)
  , usUpdated :: !(Maybe Updated)
  , usSkipped :: !(Maybe Version)   -- ^ written by 0.7.3 and older when an installer failed twice: not downloaded
                                    --   again. This build only reads it (a failed update is held instead).
  , usExtended :: !(Maybe (Version, Day))
    -- ^ [ITEM42 F1] the last valid manifest's extension, with the version it named. The menu's worker writes it
    -- before it publishes the manifest; a launch away from the menu ('launchGate') reads it, so the menu's child
    -- is not refused what the menu allowed. Cleared when a valid manifest no longer extends that version.
  , usRequired :: !(Maybe (Version, Day))
    -- ^ a required update this build has not taken yet and the first day it learned of it ('noteRequirement'). The
    -- menu and every launch that skips it count the grace days from that day ('gateWith', 'launchGate').
  } deriving (Show, Eq, Generic, NFData)

emptyUpdateState :: UpdateState
emptyUpdateState = UpdateState Nothing Nothing Nothing Nothing Nothing

stagedFileName :: Version -> FilePath
stagedFileName v = T.unpack (renderVersion v) ++ ".exe"
{-# INLINE stagedFileName #-}

-- | @key=value@ lines. Values are one line by construction (notes are clipped to their first line on the way in).
renderUpdateState :: UpdateState -> Text
renderUpdateState us = T.unlines (concat [staged, updated, skipped, extended, required])
  where
    required = case usRequired us of
      Nothing -> []
      Just (rv, since) -> [ "required_version=" <> renderVersion rv, "required_since=" <> T.pack (show since) ]
    extended = case usExtended us of
      Nothing -> []
      Just (ev, ed) -> [ "extended_version=" <> renderVersion ev, "extended_until=" <> T.pack (show ed) ]
    staged = case usStaged us of
      Nothing -> []
      Just s -> [ "staged_version=" <> renderVersion (stVersion s)
                , "staged_sha256=" <> stSha256 s
                , "staged_size=" <> T.pack (show (stSize s))
                , "staged_notes=" <> oneLine (stNotes s)
                , "staged_attempts=" <> T.pack (show (stAttempts s)) ]
                ++ [ "staged_launched=1" | stLaunched s ]
                ++ [ "staged_notes_url=" <> u | Just u <- [stNotesUrl s] ]
    updated = case usUpdated us of
      Nothing -> []
      Just u -> [ "updated_version=" <> renderVersion (upVersion u)
                , "updated_notes=" <> oneLine (upNotes u)
                , "updated_shown=" <> (if upShown u then "1" else "0") ]
                ++ [ "updated_notes_url=" <> nu | Just nu <- [upNotesUrl u] ]
    skipped = [ "skipped_version=" <> renderVersion v | Just v <- [usSkipped us] ]
    oneLine = T.filter (\c -> c /= '\n' && c /= '\r')
{-# INLINE renderUpdateState #-}

-- | Tolerant: unknown keys are ignored, and a block with any bad field is dropped whole (the IO side then deletes
-- the leftover file). A missing or garbled file is 'emptyUpdateState'.
parseUpdateState :: Text -> UpdateState
parseUpdateState txt = UpdateState staged updated skipped extended required
  where
    required = do
      rv <- get "required_version" >>= parseVersion
      since <- get "required_since" >>= parseDay
      Just (rv, since)
    extended = do
      ev <- get "extended_version" >>= parseVersion
      ed <- get "extended_until" >>= parseDay
      Just (ev, ed)
    kvs = [ (k, T.drop 1 v) | l <- T.lines txt, let (k, v) = T.breakOn "=" (T.strip l), not (T.null v) ]
    get k = lookup k kvs
    staged = do
      v <- get "staged_version" >>= parseVersion
      sha <- get "staged_sha256"
      if isHex64 sha then Just () else Nothing
      size <- get "staged_size" >>= readMaybe . T.unpack
      if size > 0 && size <= maxInstallerBytes then Just () else Nothing
      attempts <- get "staged_attempts" >>= readMaybe . T.unpack
      let nurl = get "staged_notes_url" >>= \u -> if isAllowedUrl HttpsOnly u then Just u else Nothing
      Just (Staged v sha size (clipUtf8 maxNotesBytes (maybe "" id (get "staged_notes"))) nurl (max 0 attempts)
                   (get "staged_launched" == Just "1"))
    updated = do
      v <- get "updated_version" >>= parseVersion
      let nurl = get "updated_notes_url" >>= \u -> if isAllowedUrl HttpsOnly u then Just u else Nothing
      Just (Updated v (clipUtf8 maxNotesBytes (maybe "" id (get "updated_notes"))) nurl (get "updated_shown" == Just "1"))
    skipped = get "skipped_version" >>= parseVersion
{-# INLINE parseUpdateState #-}

data DownloadDecision
  = NoNewer                 -- ^ no manifest newest, or it is not newer than us
  | AutoOff                 -- ^ newer exists, automatic updates are off: notice + link only
  | SkippedVersion          -- ^ this version failed to install twice
  | AlreadyStaged           -- ^ the same installer is already verified and waiting
  | Fetch !NewestRelease
  deriving (Show, Eq)

decideDownload :: Version -> Bool -> UpdateState -> Maybe NewestRelease -> DownloadDecision
decideDownload ours auto us mnr = case mnr of
  Nothing -> NoNewer
  Just nr
    | nrVersion nr <= ours -> NoNewer
    | not auto -> AutoOff
    | usSkipped us == Just (nrVersion nr) -> SkippedVersion
    | Just s <- usStaged us, stVersion s == nrVersion nr, stSha256 s == nrSha256 nr, stSize s == nrSize nr -> AlreadyStaged
    | otherwise -> Fetch nr
{-# INLINE decideDownload #-}

maxInstallAttempts :: Int
maxInstallAttempts = 2

-- | An update that no longer installs by itself (cancelled, or it failed 'maxInstallAttempts' times). It stays
-- downloaded, and the login menu keeps the button that installs it. A newer version replaces it ('decideDownload').
stagedHeld :: UpdateState -> Bool
stagedHeld us = maybe False (\s -> stAttempts s >= maxInstallAttempts) (usStaged us)
{-# INLINE stagedHeld #-}

-- | The installer's command line (Inno Setup): a small progress window, errors shown, no questions, and the file it
-- leaves its one-word result in. Never read from the manifest. A Windows path cannot hold a quote.
installerCommandLine :: FilePath -> String
installerCommandLine resultFile = "/SILENT /NORESTART /UPDATERESULT=\"" ++ resultFile ++ "\""
{-# INLINE installerCommandLine #-}

-- | The first thing a start does with an update an earlier start launched: count how that launch ended. The viewer
-- exits right after it starts Setup, so Setup leaves one word in a file (tools/friend_kit/opengirl_setup.iss,
-- WriteUpdateWord). Arguments: our version, whether that Setup still runs, the file's text (Nothing = no file).
-- The Bool: this start must not launch the installer, whatever 'decideAtStart' says.
--
--   * we already run the staged version: nothing to count ("done" is believed only this way)
--   * Setup still runs: read it at a later start
--   * @cancelled@: held at once, the person said no
--   * @blocked@ (an OpenGirl was open or stuck, nothing was changed): not counted; this start opens normally and the
--     next one tries again, so a Setup that is always blocked can never keep OpenGirl from opening
--   * anything else (failed, died midway, "done" while we are still older, an unknown word, no word at all): counted.
--     Without "no word" here, a Setup that never gets going would be launched at every start, and since each launch
--     ends the viewer, OpenGirl could not be opened at all
settleLaunch :: Version -> Bool -> Maybe Text -> UpdateState -> (UpdateState, Bool)
settleLaunch ours setupRuns word us = case usStaged us of
  Just s
    | stLaunched s && ours < stVersion s ->
        let settled n = us { usStaged = Just s { stAttempts = n, stLaunched = False } }
        in if setupRuns
             then (us, True)
             else case T.strip <$> word of
               Just "cancelled" -> (settled maxInstallAttempts, False)
               Just "blocked" -> (settled (stAttempts s), True)
               _ -> (settled (stAttempts s + 1), False)
  _ -> (us, False)
{-# INLINE settleLaunch #-}

data StartDecision
  = StartNormally
  | StartRunInstaller !Staged       -- ^ re-verify from disk, note the launch, launch it, exit this process
  | StartAfterUpdate !UpdateState   -- ^ we now run the staged version or newer: delete the installer, show the line
  | StartHeld !Staged               -- ^ cancelled, or failed twice: it stays downloaded, the menu opens with the button
  | StartWaitForOthers !Staged      -- ^ another OpenGirl is running (a live session, an alt): the installer waits for
                                    --   a start with none open, and this start does not count as an attempt
  deriving (Show, Eq)

-- | At the start of an interactive launch, before the login menu exists. Never mid-session: the world process never
-- calls this, and a start while another OpenGirl is open does not install either. With automatic updates off a
-- staged installer just waits (turning them back on installs it).
decideAtStart :: Version -> Bool -> Bool -> UpdateState -> StartDecision
decideAtStart ours auto othersRunning us = case usStaged us of
  Nothing -> StartNormally
  Just s
    | ours >= stVersion s ->
        StartAfterUpdate us { usStaged = Nothing
                            , usUpdated = Just (Updated (stVersion s) (stNotes s) (stNotesUrl s) False)
                            , usRequired = case usRequired us of
                                Just (rv, _) | rv <= ours -> Nothing   -- the update we now run met it
                                other -> other }
    | not auto -> StartNormally
    | stagedHeld us -> StartHeld s
    | othersRunning -> StartWaitForOthers s
    | otherwise -> StartRunInstaller s
{-# INLINE decideAtStart #-}

-- | Result codes of @bg_authenticode_check@ (cbits/bg_authenticode.c).
data VerifyCode
  = VerifyOk | VerifyUnsigned | VerifyBadDigest | VerifyUntrusted | VerifyExpired | VerifyRevoked
  | VerifyOther | VerifyUnsupported | VerifyNoSigner
  deriving (Show, Eq)

verifyCodeFromInt :: Int -> VerifyCode
verifyCodeFromInt n = case n of
  0 -> VerifyOk
  1 -> VerifyUnsigned
  2 -> VerifyBadDigest
  3 -> VerifyUntrusted
  4 -> VerifyExpired
  5 -> VerifyRevoked
  7 -> VerifyUnsupported
  8 -> VerifyNoSigner
  _ -> VerifyOther
{-# INLINE verifyCodeFromInt #-}

-- | Whose signature we accept: the signer certificate's common name, exactly, AND the issuer's common name starting
-- with this prefix. An empty name list accepts nobody (fail closed) — the shipped default until Envy fills in the
-- certificate's name (docs/beta-gate/DESIGN.md sec 5).
data SignerPin = SignerPin
  { spSignerNames  :: ![Text]
  , spIssuerPrefix :: !Text
  } deriving (Show, Eq)

data SignerVerdict
  = SignerAccepted
  | SignerAcceptedRevocationUnreachable
    -- ^ [ITEM42 F4] the chain verified and the pin matched, but the revocation server could not be reached (the C
    -- side then re-checked without revocation). Reachable ONLY past every pin check below; the caller logs it.
  | SignerRefused !Text
  deriving (Show, Eq)

-- | Pure judgement of one checked file: the OS verdict, then the pin. @revocationUnknown@ = the revocation server
-- could not be reached: that soft-fails ONLY when the pin matches (pinned name AND pinned issuer prefix); an empty
-- pin (the shipped default) refuses everything, so auto-update stays inert. A certificate that IS revoked comes in
-- as 'VerifyRevoked' and always refuses.
judgeSigner :: SignerPin -> Bool -> VerifyCode -> Text -> Text -> SignerVerdict
judgeSigner pin revocationUnknown code signer issuer = case code of
  VerifyOk
    | null (spSignerNames pin) -> SignerRefused "no signer is pinned in this build"
    | signer `notElem` spSignerNames pin -> SignerRefused ("signed by " <> quote signer <> ", not a pinned signer")
    | not (spIssuerPrefix pin `T.isPrefixOf` issuer) -> SignerRefused ("issuer " <> quote issuer <> " is not the pinned issuer")
    | revocationUnknown -> SignerAcceptedRevocationUnreachable
    | otherwise -> SignerAccepted
  other -> SignerRefused ("signature check: " <> T.pack (show other))
  where quote t = "'" <> T.take 64 t <> "'"
{-# INLINE judgeSigner #-}

-- | [PINGUARD] Whether this launch may download and install an update by itself (Envy 2026-12-15). Arguments: the
-- person's settings say yes (consent, and OPENGIRL_AUTOUPDATE is not 0), the updates folder is usable, and the pin.
-- A pin with no signer name refuses every installer ('judgeSigner'), so a download under it can only be thrown
-- away, and nothing remembers that: the whole installer would be fetched again at every start. With no name pinned
-- this is False, 'decideDownload' answers 'AutoOff', and the person gets the "new beta available" line + link only.
autoUpdateArmed :: Bool -> Bool -> SignerPin -> Bool
autoUpdateArmed settingsYes folderUsable pin = settingsYes && folderUsable && not (null (spSignerNames pin))
{-# INLINE autoUpdateArmed #-}
