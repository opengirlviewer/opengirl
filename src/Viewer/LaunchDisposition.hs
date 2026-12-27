{-# LANGUAGE OverloadedStrings #-}

-- | The single launch-classification authority for the pre-session login menu.
--
-- Direct source selectors and unattended launch markers keep the chooser
-- unavailable.  A human launch falls back to the chooser when its implicit
-- legacy credential search has no readable card.
module Viewer.LaunchDisposition
  ( ExistingExit(..)
  , LegacyCredentialAvailability(..)
  , LaunchDisposition(..)
  , LaunchError(..)
  , LoginFailureResponse(..)
  , LoginConsent(..)
  , loginConsentFlag
  , loginConsentsFromArgs
  , loginConsentArgs
  , loginMenuHandoffFlag
  , loginRetryExitStatus
  , loginFailureResponse
  , resolveLaunchDisposition
  , launchAllowsInteractiveErrors
  , launchIsAttended
  , launchShowsStartErrors
  , validLoginProfileSelector
  , renderLaunchError
  , launchErrorExitStatus
  , launchDispositionName
  , launchNeedsExpiryCheck
  , launchHasMenu
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit, toUpper)
import Data.List (isPrefixOf)


data ExistingExit
  = AudioWorkerExit
  | TextureWorkerExit
  | SmokeTestExit
  deriving (Eq, Ord, Show)

-- | Result of probing the configured legacy-card search before choosing the
-- human fallback.  The classifier needs only the non-secret success bit; the
-- credential fields remain owned by 'Viewer.LoginProfiles'.
data LegacyCredentialAvailability
  = LegacyCredentialsReadable
  | LegacyCredentialsUnavailable
  deriving (Eq, Ord, Show)

data LaunchDisposition
  = ExistingEarlyExit !ExistingExit
  | ReplayNoCredentials
  | ResumeNoCredentials
  | DirectCredentialFile !FilePath
  | DirectProfile !String
  | DirectLastUsed
  | DirectLegacy
  | InteractiveMenu
  deriving (Eq, Ord, Show)

-- | Classifier errors are terminal and never open the chooser.  Interactive
-- callers surface them in a native error dialog; unattended callers retain a
-- password-free refusal line and nonzero exit.
data LaunchError
  = MissingLoginProfileArgument
  | InvalidLoginProfileEnvironment
  | AutomatedLegacyCredentialsUnavailable
  deriving (Eq, Ord, Show)

-- | Resolve launch intent before any renderer, profile-store access, or network
-- subsystem is touched.  The caller supplies the non-secret result of the
-- legacy-card probe only for launch shapes that can use the implicit source.
--
-- Environment names are normalized because Windows treats them
-- case-insensitively.  Presence, not truthiness, is authoritative: an empty
-- OPENGIRL_CREDS or OPENGIRL_AUTO_TP=0 is still an explicit directive.
resolveLaunchDisposition
  :: LegacyCredentialAvailability
  -> [String]
  -> [(String, String)]
  -> Either LaunchError LaunchDisposition
resolveLaunchDisposition legacyAvailability args rawEnvironment
  | "--audio-worker" `elem` args = Right (ExistingEarlyExit AudioWorkerExit)
  | "--texture-worker" `elem` args = Right (ExistingEarlyExit TextureWorkerExit)
  | "--smoke-test" `elem` args = Right (ExistingEarlyExit SmokeTestExit)
  | any (`elem` args) ["--replay-mode", "--replay-test-mode"] =
      Right ReplayNoCredentials
  | "--tp-resume" `elem` args = Right ResumeNoCredentials
  | Just path <- envValue "OPENGIRL_CREDS" = Right (DirectCredentialFile path)
  | otherwise = case profileArg args of
      ProfileArgValue profileId -> Right (DirectProfile profileId)
      ProfileArgMissing -> Left MissingLoginProfileArgument
      NoProfileArg
        | Just profileId <- envValue "OPENGIRL_LOGIN_PROFILE" ->
            if validLoginProfileSelector profileId
              then Right (DirectProfile profileId)
              else Left InvalidLoginProfileEnvironment
        | "--legacy-login" `elem` args -> legacyOrTerminal
        | "--skip-login" `elem` args -> Right DirectLastUsed
        | not (null args) || any isDirectiveEnvironment environment ->
            if legacyReadable
              then Right DirectLegacy
              else if automatedLaunch
                then Left AutomatedLegacyCredentialsUnavailable
                else Right InteractiveMenu
        | legacyReadable -> Right DirectLegacy
        | otherwise -> Right InteractiveMenu
  where
    environment = [(map toUpper name, value) | (name, value) <- rawEnvironment]
    envValue wanted = lookup wanted environment
    legacyReadable = legacyAvailability == LegacyCredentialsReadable
    automatedLaunch = not (null args) || any isAutomationEnvironment environment
    legacyOrTerminal
      | legacyReadable = Right DirectLegacy
      | otherwise = Left AutomatedLegacyCredentialsUnavailable

-- | The non-secret marker the pre-session chooser adds to the argv it spawns
-- the viewer with.  It is deliberately inert for classification -- the source
-- selector standing beside it still decides the disposition -- and it is the
-- ONLY thing that turns a rejected login into a second chance instead of the
-- end of the process.  No launcher, replay harness or smoke run carries it, so
-- unattended launches keep today's terminal failure byte for byte.
loginMenuHandoffFlag :: String
loginMenuHandoffFlag = "--from-login-menu"

-- | A consent the grid can require before it lets an account in: the Terms of
-- Service, or a critical message the person must read.  Only a person can
-- give either one.  The login request sends both as False unless the person
-- clicked Agree in the chooser for this exact retry.
data LoginConsent
  = ConsentTermsOfService
  | ConsentCriticalMessage
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The argv marker the chooser adds after the person clicked Agree.
loginConsentFlag :: LoginConsent -> String
loginConsentFlag ConsentTermsOfService = "--agree-tos"
loginConsentFlag ConsentCriticalMessage = "--read-critical"

-- | The consents a launch carries.  A consent marker counts ONLY next to
-- the chooser's handoff marker.  The chooser adds it after a click, and no
-- launcher, replay harness or fleet script can grant consent by passing the
-- flag on its own.  Returned in 'Enum' order, without duplicates.
loginConsentsFromArgs :: [String] -> [LoginConsent]
loginConsentsFromArgs args
  | loginMenuHandoffFlag `notElem` args = []
  | otherwise = [ consent | consent <- [minBound .. maxBound]
                          , loginConsentFlag consent `elem` args ]

-- | The argv markers for a set of consents, in 'Enum' order, no duplicates.
loginConsentArgs :: [LoginConsent] -> [String]
loginConsentArgs consents =
  [ loginConsentFlag consent | consent <- [minBound .. maxBound]
                             , consent `elem` consents ]

-- | Exit status the viewer hands the waiting chooser when a human-launched
-- login was refused.  Distinct from the generic viewer failure (1) and from
-- the fleet's directive refusal (2), so no unattended caller can mistake a
-- rejected password for either.
loginRetryExitStatus :: Int
loginRetryExitStatus = 7

-- | What a failed login attempt is allowed to do to the process.
data LoginFailureResponse
  = ReturnToLoginMenu
  | TerminalLoginFailure
  deriving (Eq, Ord, Show)

-- | A refused password is a user error, not a crash -- but only where a person
-- is sitting in front of the chooser that can ask again.  Both halves must
-- hold: the chooser's handoff marker, AND a disposition whose credentials the
-- chooser itself chose.  An explicit @OPENGIRL_CREDS@ file, replay, resume and
-- every worker/smoke shape stay terminal.
loginFailureResponse :: LaunchDisposition -> [String] -> LoginFailureResponse
loginFailureResponse disposition args
  | loginMenuHandoffFlag `notElem` args = TerminalLoginFailure
  | otherwise = case disposition of
      DirectProfile _ -> ReturnToLoginMenu
      DirectLegacy -> ReturnToLoginMenu
      DirectLastUsed -> ReturnToLoginMenu
      _ -> TerminalLoginFailure

data ProfileArg
  = NoProfileArg
  | ProfileArgMissing
  | ProfileArgValue !String

profileArg :: [String] -> ProfileArg
profileArg [] = NoProfileArg
profileArg (arg:rest)
  | arg == "--login-profile" = case rest of
      [] -> ProfileArgMissing
      value:_
        | "--" `isPrefixOf` value -> ProfileArgMissing
        | otherwise -> ProfileArgValue value
  | otherwise = profileArg rest

-- | Stable profile selectors are deliberately a small, shell-safe alphabet.
-- Keep this shared with the profile-store validator so an environment
-- directive cannot survive classification only to fail after startup work.
validLoginProfileSelector :: String -> Bool
validLoginProfileSelector selector =
  not (null selector) && all allowed selector
  where
    allowed character = isAsciiLower character || isAsciiUpper character
      || isDigit character || character `elem` ("._-" :: String)

isDirectiveEnvironment :: (String, String) -> Bool
isDirectiveEnvironment (name, value)
  | "OPENGIRL_" `isPrefixOf` name =
      not (name == "OPENGIRL_PERF_LOG" && value == "1")
  | name `elem` ["START_LOC", "DRAW_DIST", "GHCRTS"] = True
  | "TESTCAM_" `isPrefixOf` name = True
  | otherwise = False

-- | Signals that make a missing implicit legacy source an unattended
-- configuration failure rather than a reason to open the human chooser.
-- Maintained live launchers carry OPENGIRL_NONINTERACTIVE explicitly; the
-- older automation signals remain recognized for compatibility.  Ordinary
-- viewer feature flags (for example a globally inherited render toggle) are
-- still directives when credentials exist, but cannot strand a human launch
-- on a missing legacy file.
-- [RECKIT] The network recorder's path is NOT an automation signal: a recording
-- is made by a person at the login menu (the record kit), and every maintained
-- unattended recorder passes OPENGIRL_CREDS, which decides above this test.
isAutomationEnvironment :: (String, String) -> Bool
isAutomationEnvironment (name, _)
  | name == "OPENGIRL_NONINTERACTIVE" = True
  | "OPENGIRL_AUTO_TP" `isPrefixOf` name = True
  | name == "OPENGIRL_SCOUT" = True
  | otherwise = False

-- | Whether a pre-session terminal error belongs to a launch where a person
-- can acknowledge a native error dialog.  Presence is authoritative for the
-- fleet marker, matching the classifier's environment rules.
launchAllowsInteractiveErrors :: [String] -> [(String, String)] -> Bool
launchAllowsInteractiveErrors args rawEnvironment =
  not (any (`elem` args)
    [ "--audio-worker", "--texture-worker", "--smoke-test"
    , "--replay-mode", "--replay-test-mode", "--replay-headless"
    ])
  && all (not . suppressesDialog . map toUpper . fst) rawEnvironment
  where
    suppressesDialog name = name `elem`
      ["OPENGIRL_NONINTERACTIVE", "OPENGIRL_REPLAY_HIDE_WINDOW"]

-- | [CAMGUIDE] Whether a person started this process, for help that opens by itself (the camera
-- guide, Viewer.GUI.CameraGuide). An ALLOW list: a launch not known to be a person's = False.
-- False: a shape with no dialog ('launchAllowsInteractiveErrors': replay, worker, smoke, a hidden
-- or non-interactive marker), an automation variable, a TP-resume respawn. True: the login
-- chooser's child (the handoff marker). Every user launch reaches the viewer through the chooser,
-- and START HERE.cmd sets OPENGIRL_* variables, so the environment alone cannot tell a person from
-- a leg. Else True only for a bare launch with no directive. Names upper-cased, as the classifier.
{-# INLINE launchIsAttended #-}
launchIsAttended :: [String] -> [(String, String)] -> Bool
launchIsAttended args rawEnvironment
  | not (launchAllowsInteractiveErrors args rawEnvironment) = False
  | any isAutomationEnvironment environment = False
  | "--tp-resume" `elem` args = False
  | loginMenuHandoffFlag `elem` args = True
  | otherwise = null args && not (any isDirectiveEnvironment environment)
  where
    environment = [(map toUpper name, value) | (name, value) <- rawEnvironment]

-- | [START-WORDS] Whether the engine may open a message box when the graphics cannot start: only when a person is there
-- to read it. The login menu is a person's by its nature, and so is the OpenSuite window, which asks as InteractiveMenu
-- (its starter sets OPENGIRL_IMGUI_INI); everything else goes by 'launchIsAttended'. A leg with a credential file, a
-- replay or a worker must end by itself.
launchShowsStartErrors :: LaunchDisposition -> [String] -> [(String, String)] -> Bool
launchShowsStartErrors disposition args rawEnvironment = case disposition of
  InteractiveMenu -> launchAllowsInteractiveErrors args rawEnvironment
  _ -> launchIsAttended args rawEnvironment

launchDispositionName :: LaunchDisposition -> String
launchDispositionName disposition = case disposition of
  ExistingEarlyExit AudioWorkerExit -> "ExistingEarlyExit.AudioWorker"
  ExistingEarlyExit TextureWorkerExit -> "ExistingEarlyExit.TextureWorker"
  ExistingEarlyExit SmokeTestExit -> "ExistingEarlyExit.SmokeTest"
  ReplayNoCredentials -> "ReplayNoCredentials"
  ResumeNoCredentials -> "ResumeNoCredentials"
  DirectCredentialFile _ -> "DirectCredentialFile"
  DirectProfile _ -> "DirectProfile"
  DirectLastUsed -> "DirectLastUsed"
  DirectLegacy -> "DirectLegacy"
  InteractiveMenu -> "InteractiveMenu"

-- | [ITEM42 F1] Which launches the beta expiry gates outside the menu (BetaUpdate.betaLaunchCheck). Every login
-- source is gated, the menu's own child included (its handoff marker is forgeable, so it buys no skip). The menu
-- gates itself; replay reaches no grid and logs no one in; the early exits never get here. No wildcard: a new
-- disposition must be placed here on purpose.
launchNeedsExpiryCheck :: LaunchDisposition -> Bool
launchNeedsExpiryCheck disposition = case disposition of
  ExistingEarlyExit _ -> False
  ReplayNoCredentials -> False
  InteractiveMenu -> False
  ResumeNoCredentials -> True
  DirectCredentialFile _ -> True
  DirectProfile _ -> True
  DirectLastUsed -> True
  DirectLegacy -> True
{-# INLINE launchNeedsExpiryCheck #-}

launchHasMenu :: Either LaunchError LaunchDisposition -> Bool
launchHasMenu (Right InteractiveMenu) = True
launchHasMenu _ = False

-- | Directive failures use the fleet's loud-refusal status rather than the
-- generic viewer failure status (1).  This lets unattended launchers identify
-- configuration refusal without accidentally retrying it as a viewer crash.
launchErrorExitStatus :: LaunchError -> Int
launchErrorExitStatus MissingLoginProfileArgument = 2
launchErrorExitStatus InvalidLoginProfileEnvironment = 2
launchErrorExitStatus AutomatedLegacyCredentialsUnavailable = 2

-- | Password-free terminal witness emitted before renderer, file, or network
-- initialization.  The LOGINMENU prefix makes the new startup line filterable.
renderLaunchError :: LaunchError -> String
renderLaunchError launchError = "[LOGINMENU] REFUSE: " ++ case launchError of
  MissingLoginProfileArgument ->
    "--login-profile requires a stable profile ID; disposition=TerminalDirectiveError menu=OFF"
  InvalidLoginProfileEnvironment ->
    "OPENGIRL_LOGIN_PROFILE must be a non-empty stable profile ID; disposition=TerminalDirectiveError menu=OFF"
  AutomatedLegacyCredentialsUnavailable ->
    "automated legacy login found no readable credential file; disposition=TerminalCredentialError menu=OFF"
