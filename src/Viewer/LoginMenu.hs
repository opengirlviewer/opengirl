{-# LANGUAGE OverloadedStrings #-}

-- | Pure declarative model/render/action layer for the short-lived login menu.
-- The renderer receives a fresh @[UICmd]@ list every frame; the model retains
-- semantic screen/error state only.  Text-entry state remains in the existing
-- keyed ImGui input buffers.
module Viewer.LoginMenu
  ( LoginMenuScreen(..)
  , EditorIntent(..)
  , LoginMenuModel(..)
  , LoginMenuAction(..)
  , ConsentPrompt(..)
  , MfaPrompt(..)
  , withLoginMfa
  , cancelLoginMfa
  , mfaRetryGrants
  , loginMfaLoginButtonId
  , loginMfaCancelButtonId
  , loginMenuMfaCodeInputId
  , initialLoginMenuModel
  , withLoginFailure
  , withVersionLabel
  , withLaunchNote
  , withLoginConsent
  , declineLoginConsent
  , consentGrantsAfterAgree
  , loginConsentAgreeButtonId
  , loginConsentDeclineButtonId
  , beginProfileLogin
  , beginLegacyLogin
  , chooserStore
  , refusedStorePath
  , renderLoginMenu
  , renderPreSession
  , loginMenuActionForEvent
  , loginMenuIdMin
  , loginMenuIdMax
  , loginMenuAccountInputId
  , loginMenuPasswordInputId
  , isLoginMenuWidgetId
  , loginMenuWidgetIds
  , loginMenuWindowCount
  ) where

import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64)

import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.LaunchDisposition
  ( LaunchDisposition(..), LaunchError, LoginConsent(..) )
import Viewer.Login (passwordRefusedAdvice)
import Viewer.LoginProfiles
  ( CredentialError(..)
  , LastUsed(..)
  , LoginProfile(..)
  , LoginProfileStore(..)
  , RejectedLoginSource
  , ResolvedCredentials
  , StoreError(..)
  , emptyProfileStore
  , formatLoginAccountName
  , isRenameRefusedLine
  , refusedStoreLine
  , renderCredentialError
  , renderStoreError
  )
import Viewer.LoginProviderTiles
  ( OAuthProviderId
  , OAuthRuntimeStatus
  , OAuthProviderState
  , oauthProviderForWidgetId
  , oauthProviderReady
  , renderOAuthProviderTiles
  )
import Viewer.UITypes (UICmd(..), UICmdRaw(..), UIEvent(..), cmdToRaw)


data EditorIntent
  = AddAccount
  | ImportLegacyAccount
  | EditAccount !Text
  deriving (Eq, Show)

data LoginMenuScreen
  = ChooseYourHat
  | ManageAccounts
  | AccountEditor !EditorIntent
  | ConfirmRemove !Text
  | LoginStarting !Text !Text -- display label, password-free source witness
  deriving (Eq, Show)

data LoginMenuModel = LoginMenuModel
  { lmWidth :: !Float
  , lmHeight :: !Float
    -- | System DPI / 96; 1 on a 96-dpi screen. lmWidth/lmHeight are physical px.
  , lmDpiScale :: !Float
  , lmLogoTexture :: !Word64
  , lmStore :: !(Either StoreError LoginProfileStore)
  , lmLegacy :: !(Either CredentialError ResolvedCredentials)
  , lmOAuthRuntime :: ![OAuthProviderState]
  , lmScreen :: !LoginMenuScreen
  , lmError :: !(Maybe Text)
    -- | The grid's own refusal from the attempt that just ended, carried back
    -- by the viewer process.  Distinct from 'lmError', which is about this
    -- machine's files: a rejected password is not a broken profile store, and
    -- the two must not wear each other's wording.
  , lmLoginFailure :: !(Maybe Text)
    -- | The grid refused the login until the person agrees to something (the
    -- Terms of Service or a critical message).  While this is set, the menu
    -- shows only that text with Agree / Decline.
  , lmConsent :: !(Maybe ConsentPrompt)
    -- | The grid wants this account's two-step sign-in code.  While set, the
    -- menu shows only the "Sign-in code" screen (one code box, Log in, Cancel).
  , lmMfa :: !(Maybe MfaPrompt)
    -- | [RELEASE] TPV-FIX item 7: "OpenGirl Alpha 5 0.5.0.<n> (<sha>)", drawn under the card on every screen.
    -- Empty = nothing drawn (every fixture and gate row built by 'initialLoginMenuModel' renders as before).
  , lmVersionLabel :: !Text
    -- | [SUITE] MENU_SPEC_r1 "Launch": `--suite` without a readable suite_menu.json shows one muted line
    -- ("Start the Suite with Suite.bat") on the normal launch screen, beside the release line. Empty = nothing drawn.
  , lmLaunchNote :: !Text
  }

-- | A two-step sign-in request from the grid, and the saved source the retry
-- uses once the person types the code.
data MfaPrompt = MfaPrompt
  { mpText :: !Text                 -- ^ the grid's own words (may be empty)
  , mpSource :: !RejectedLoginSource
  , mpGranted :: ![LoginConsent]    -- ^ consents already given for this attempt
  , mpError :: !(Maybe Text)        -- ^ the local check's refusal, if any
  } deriving (Eq, Show)

-- | What the grid asked the person to agree to, and which saved source the
-- retry should use if they agree.
data ConsentPrompt = ConsentPrompt
  { cpConsent :: !LoginConsent
  , cpText :: !Text                 -- ^ the grid's own text
  , cpSource :: !RejectedLoginSource
  , cpGranted :: ![LoginConsent]
    -- ^ consents already given for the attempt that produced this prompt
    -- (the Terms first, then a critical message, for example)
  } deriving (Eq, Show)

-- Do not derive Show: lmLegacy can contain a plaintext password.
instance Show LoginMenuModel where
  show model = "LoginMenuModel{viewport=" ++ show (lmWidth model, lmHeight model)
    ++ ",screen=" ++ show (lmScreen model)
    ++ ",store=" ++ either (const "error") (show . map lpId . lpsProfiles) (lmStore model)
    ++ ",legacy=" ++ either (const "error") (const "available") (lmLegacy model)
    ++ ",oauth=" ++ show (lmOAuthRuntime model)
    ++ ",error=" ++ show (lmError model)
    ++ ",login_failure=" ++ show (lmLoginFailure model)
    ++ ",consent=" ++ show (fmap cpConsent (lmConsent model))
    ++ ",mfa=" ++ show (fmap (const "asked") (lmMfa model) :: Maybe String) ++ "}"

data LoginMenuAction
  = SelectProfile !Text
  | SelectLegacy
  | ShowManageAccounts
  | ShowChooser
  | ShowAddAccount
  | ShowImportLegacy
  | ShowEditAccount !Text
  | ShowRemoveConfirmation !Text
  | SaveAccountEditor
  | ConfirmProfileRemoval !Text
  | ReloadMenuData
  | LaunchOAuthSetup !OAuthProviderId
  | AgreeLoginConsent
  | DeclineLoginConsent
  | SubmitMfaCode
  | CancelMfaCode
  | ExitLoginMenu
  deriving (Eq, Show)

initialLoginMenuModel
  :: Float
  -> Float
  -> Word64
  -> Either StoreError LoginProfileStore
  -> Either CredentialError ResolvedCredentials
  -> [OAuthProviderState]
  -> LoginMenuModel
initialLoginMenuModel width height logo store legacy oauthRuntime = LoginMenuModel
  { lmWidth = width
  , lmHeight = height
  , lmDpiScale = 1
  , lmLogoTexture = logo
  , lmStore = store
  , lmLegacy = legacy
  , lmOAuthRuntime = oauthRuntime
  , lmScreen = ChooseYourHat
  , lmError = Nothing
  , lmLoginFailure = Nothing
  , lmConsent = Nothing
  , lmMfa = Nothing
  , lmVersionLabel = T.empty
  , lmLaunchNote = T.empty
  }

-- | [RELEASE] TPV-FIX item 7: the release line under the card (PreSession passes Viewer.Release's label). Same
-- arity rule as 'withLoginFailure' below: 'initialLoginMenuModel' keeps its callers.
withVersionLabel :: Text -> LoginMenuModel -> LoginMenuModel
withVersionLabel label model = model { lmVersionLabel = label }

-- | [SUITE] The launch note (see 'lmLaunchNote'); PreSession passes OpenGirl's `--suite` no-menu line. Same arity rule.
withLaunchNote :: Text -> LoginMenuModel -> LoginMenuModel
withLaunchNote note model = model { lmLaunchNote = note }

-- | Reopen the chooser carrying the reason the last attempt was refused.  The
-- arity of 'initialLoginMenuModel' stays put on purpose: every existing caller,
-- fixture and gate row keeps building a model with no banner at all.
withLoginFailure :: Text -> LoginMenuModel -> LoginMenuModel
withLoginFailure message model = model { lmLoginFailure = Just message }

-- | Reopen the chooser on the grid's Terms / critical-message text.  Nothing
-- is sent until the person clicks Agree.
withLoginConsent :: ConsentPrompt -> LoginMenuModel -> LoginMenuModel
withLoginConsent prompt model = model
  { lmConsent = Just prompt, lmLoginFailure = Nothing, lmError = Nothing
  , lmScreen = ChooseYourHat }

-- | Decline: no retry.  Back to the chooser, and say why nothing happened.
declineLoginConsent :: LoginMenuModel -> LoginMenuModel
declineLoginConsent model = case lmConsent model of
  Nothing -> model
  Just prompt -> model
    { lmConsent = Nothing
    , lmScreen = ChooseYourHat
    , lmError = Just $ case cpConsent prompt of
        ConsentTermsOfService ->
          "You declined the Terms of Service, so OpenGirl did not log in."
        ConsentCriticalMessage ->
          "You declined the grid's message, so OpenGirl did not log in."
    }

-- | Reopen the chooser on the "Sign-in code" screen.  Nothing is sent until
-- the person types a code that passes the local check and clicks Log in.
withLoginMfa :: MfaPrompt -> LoginMenuModel -> LoginMenuModel
withLoginMfa prompt model = model
  { lmMfa = Just prompt, lmConsent = Nothing, lmLoginFailure = Nothing
  , lmError = Nothing, lmScreen = ChooseYourHat }

-- | Cancel: no retry.  Back to the chooser, and say why nothing happened.
-- True whether or not a code was already refused: the grid's refusal cannot
-- say if the code or the password was wrong, so the text names the password.
cancelLoginMfa :: LoginMenuModel -> LoginMenuModel
cancelLoginMfa model = model
  { lmMfa = Nothing
  , lmScreen = ChooseYourHat
  , lmError = Just ("Sign-in cancelled, so OpenGirl did not log in. If the grid keeps "
                    <> "refusing the code, the password may be wrong: edit the account, then log in again.")
  }

-- | The consents the code retry carries: the ones already given for this
-- attempt (Terms first, then the code, for example), in 'Enum' order.
mfaRetryGrants :: MfaPrompt -> [LoginConsent]
mfaRetryGrants prompt =
  [ consent | consent <- [minBound .. maxBound], consent `elem` mpGranted prompt ]

-- | The consents the retry carries after Agree: this one plus the ones
-- already given for the same attempt.  In 'Enum' order, no duplicates.
consentGrantsAfterAgree :: ConsentPrompt -> [LoginConsent]
consentGrantsAfterAgree prompt =
  [ consent | consent <- [minBound .. maxBound]
            , consent == cpConsent prompt || consent `elem` cpGranted prompt ]


loginMenuIdMin, loginMenuIdMax :: Word32
loginMenuIdMin = 60000
loginMenuIdMax = 60999

lastUsedButtonId, legacyButtonId, manageButtonId, reloadButtonId :: Word32
exitButtonId, backButtonId, addButtonId, importButtonId :: Word32
saveButtonId, cancelButtonId, confirmRemoveButtonId :: Word32
loginConsentAgreeButtonId, loginConsentDeclineButtonId :: Word32
loginConsentAgreeButtonId = 60012
loginConsentDeclineButtonId = 60013

loginMfaLoginButtonId, loginMfaCancelButtonId, loginMenuMfaCodeInputId :: Word32
loginMfaLoginButtonId = 60014
loginMfaCancelButtonId = 60015
loginMenuMfaCodeInputId = 60906
lastUsedButtonId = 60001
legacyButtonId = 60002
manageButtonId = 60003
reloadButtonId = 60004
exitButtonId = 60005
backButtonId = 60006
addButtonId = 60007
importButtonId = 60008
saveButtonId = 60009
cancelButtonId = 60010
confirmRemoveButtonId = 60011

profileCardBase, editProfileBase, removeProfileBase :: Word32
profileCardBase = 60100
editProfileBase = 60200
removeProfileBase = 60300

loginMenuAccountInputId, loginMenuPasswordInputId :: Word32
loginMenuAccountInputId = 60902
loginMenuPasswordInputId = 60904

isLoginMenuWidgetId :: Word32 -> Bool
isLoginMenuWidgetId widgetId =
  widgetId >= loginMenuIdMin && widgetId <= loginMenuIdMax


-- | Only the exact interactive disposition can obtain the menu command stream.
-- Errors and every direct/automation disposition return an empty stream.
renderPreSession
  :: Either LaunchError LaunchDisposition
  -> LoginMenuModel
  -> [UICmd]
renderPreSession (Right InteractiveMenu) = renderLoginMenu
renderPreSession _ = const []

renderLoginMenu :: LoginMenuModel -> [UICmd]
renderLoginMenu model =
  let layout = loginLayout model
      scale = llScale layout
  in [ SetWindowPosAlways 0 0
     , SetWindowSizeAlways (lmWidth model) (lmHeight model)
     , panelWindowCommand "LoginMenu"
     , DrawRectFilled 0 0 (lmWidth model) (lmHeight model) 0.025 0.012 0.043
     -- Quiet ambient shapes keep a 4K canvas from reading as an empty black void.
     , DrawCircleFilled (lmWidth model * 0.10) (lmHeight model * 0.18)
         (230 * scale) 0.16 0.035 0.12
     , DrawCircleFilled (lmWidth model * 0.91) (lmHeight model * 0.82)
         (300 * scale) 0.07 0.11 0.18
     -- No viewport-spanning accent stripe: it read as a stray render line.
     , DrawRectFilledRounded
         (llCardX layout - 3 * scale) (llCardY layout - 3 * scale)
         (llCardW layout + 6 * scale) (llCardH layout + 6 * scale)
         0.72 0.16 0.47 (28 * scale)
     , DrawRectFilledRounded (llCardX layout) (llCardY layout)
         (llCardW layout) (llCardH layout) 0.050 0.030 0.066 (26 * scale)
     , DrawRectFilledRounded
         (llArtX layout - 9 * scale) (llArtY layout - 9 * scale)
         (llArtW layout + 18 * scale) (llArtH layout + 18 * scale)
         0.98 0.92 0.95 (20 * scale)
     ]
     ++ brandingCommands layout model
     ++ versionCommands layout model
     ++ [ SetCursorPos (llControlX layout) (llControlY layout)
        , BeginChild "##login-menu-content" (llControlW layout) (llControlH layout) False
        , PushFont (20 * scale) False
        ]
     ++ (case (lmMfa model, lmConsent model) of
           (Just prompt, _) -> renderMfa layout prompt
           (Nothing, Just prompt) -> renderConsent layout prompt
           (Nothing, Nothing) ->
             maybe [] (renderLoginFailureBanner layout) (lmLoginFailure model)
             ++ maybe [] (renderLocalError layout) (lmError model)
             ++ renderScreen layout model)
     ++ [ PopFont, EndChild, EndWindow ]

data LoginLayout = LoginLayout
  { llScale :: !Float
  , llCardX :: !Float
  , llCardY :: !Float
  , llCardW :: !Float
  , llCardH :: !Float
  , llArtX :: !Float
  , llArtY :: !Float
  , llArtW :: !Float
  , llArtH :: !Float
  , llControlX :: !Float
  , llControlY :: !Float
  , llControlW :: !Float
  , llControlH :: !Float
  }

loginLayout :: LoginMenuModel -> LoginLayout
loginLayout model =
  let viewportW = max 640 (lmWidth model)
      viewportH = max 480 (lmHeight model)
      dpi = max 1 (lmDpiScale model)
      -- Fit in 96-dpi units, then multiply by the system DPI: a DPI-scaled
      -- window gets the same card fraction as at 96 dpi, with larger text.
      scale = dpi * max 0.82 (min 1.70 (min (viewportW / dpi / 1920) (viewportH / dpi / 1080)))
      margin = 32 * scale
      cardW = min (viewportW - margin * 2) (1120 * scale)
      cardH = min (viewportH - margin * 2) (760 * scale)
      cardX = (viewportW - cardW) / 2
      cardY = (viewportH - cardH) / 2
      inset = 28 * scale
      artH = cardH - inset * 2
      artW = min (artH * (2 / 3)) (cardW * 0.44)
      gap = 28 * scale
      controlX = cardX + inset + artW + gap
      controlRight = cardX + cardW - inset
  in LoginLayout
      { llScale = scale
      , llCardX = cardX
      , llCardY = cardY
      , llCardW = cardW
      , llCardH = cardH
      , llArtX = cardX + inset
      , llArtY = cardY + inset
      , llArtW = artW
      , llArtH = artH
      , llControlX = controlX
      , llControlY = cardY + inset
      , llControlW = max (300 * scale) (controlRight - controlX)
      , llControlH = artH
      }

brandingCommands :: LoginLayout -> LoginMenuModel -> [UICmd]
brandingCommands layout model
  | lmLogoTexture model /= 0 =
      [ DrawImage (lmLogoTexture model)
          (llArtX layout) (llArtY layout) (llArtW layout) (llArtH layout) ]
  | otherwise =
      let scale = llScale layout
      in [ SetCursorPos (llArtX layout + 24 * scale) (llArtY layout + 180 * scale)
         , BeginChild "##login-brand-fallback"
             (llArtW layout - 48 * scale) (llArtH layout - 220 * scale) False
         , PushFont (52 * scale) True
         , ColorText "OPENGIRL" 0.78 0.12 0.48
         , PopFont
         , Spacer (18 * scale)
         , ColorText "Your world. Your look. Your account." 0.35 0.22 0.32
         , EndChild
         ]

-- | [RELEASE] TPV-FIX item 7: the release line, left-aligned just under the card's border (which reaches 3 px,
-- scaled, below the card). The card always leaves at least its 32-px (scaled) margin below it; a 13-px line at
-- +5 keeps its bottom inside that margin even at the smallest scale, so it never grows the window's content.
-- The beta line sits lower, centred at the window's bottom edge minus 40.
versionCommands :: LoginLayout -> LoginMenuModel -> [UICmd]
-- [SUITE] The launch note, when set, follows on the same line (same font and muted colour), so it adds no height.
versionCommands layout model
  | T.null version && T.null note = []
  | otherwise =
      let scale = llScale layout
      in [ SetCursorPos (llCardX layout) (llCardY layout + llCardH layout + 5 * scale)
         , PushFont (13 * scale) False
         ]
         ++ [ColorText version 0.62 0.50 0.60 | not (T.null version)]
         ++ [SameLine | not (T.null version), not (T.null note)]
         ++ [ColorText (if T.null version then note else "      " <> note) 0.62 0.50 0.60 | not (T.null note)]
         ++ [ PopFont ]
  where
    version = lmVersionLabel model
    note = lmLaunchNote model

contentWidth :: LoginLayout -> Float
contentWidth layout = max 240 (llControlW layout - 36 * llScale layout)

-- | The refusal banner sits at the top of the control column, which is
-- immediately above the account and password fields on every screen that has
-- them.  Red, named for what happened, and it says what to do next -- the
-- viewer is still running, so it must not read like a crash report.
renderLoginFailureBanner :: LoginLayout -> Text -> [UICmd]
renderLoginFailureBanner layout message = case T.stripPrefix "Session ended: " message of
  Just why ->
    [ PushFont (15 * llScale layout) True
    , ColorText "SESSION ENDED" 1.00 0.22 0.30
    , PopFont
    , ColorText why 1.00 0.62 0.68
    , ColorText "Log in again to come back." 0.88 0.72 0.80
    , Spacer (14 * llScale layout)
    ]
  Nothing ->
    [ PushFont (15 * llScale layout) True
    , ColorText "LOGIN FAILED" 1.00 0.22 0.30
    , PopFont
    , ColorText message 1.00 0.62 0.68
      -- What to do next is part of the message (Viewer.Login.renderLoginFailure): it differs
      -- between a wrong password, no network and a region that is down.
    , Spacer (14 * llScale layout)
    ]

-- | The viewer's note for a saved password this Windows user cannot open
-- ('CredentialSecretUnreadable'), exactly as it reaches the chooser.
unreadableNote :: Text
unreadableNote = T.pack (renderCredentialError (CredentialSecretUnreadable ""))

-- | Did the grid refuse the user name or the password (and not: no network, region down,
-- already logged in)?  Only then was the saved password "the one that was refused".
isPasswordRefusal :: Text -> Bool
isPasswordRefusal = T.isInfixOf (T.pack passwordRefusedAdvice)

isUnreadableNote :: Text -> Bool
isUnreadableNote message = T.unwords (T.words message) == unreadableNote

-- | The grid's Terms / critical-message text, whole and scrollable, with the
-- only two ways out: Agree (retry this login carrying the consent) or Decline
-- (back to the chooser, nothing sent).  Each paragraph is ONE UIText, whole: the
-- marshaller ('cmdsToRaws') carries text past the FFI's 127-byte field, so no text
-- is lost and no forced break lands mid-sentence.
renderConsent :: LoginLayout -> ConsentPrompt -> [UICmd]
renderConsent layout prompt =
  eyebrow layout "BEFORE YOU LOG IN"
  ++ screenTitle layout title
  ++ [ UIText intro
     , Spacer (12 * scale)
     , BeginChild "##login-consent-text" width textHeight True
     ]
  ++ concatMap paragraph (T.lines body)
  ++ [ EndChild
     , Spacer (16 * scale)
     , ColorButtonSized loginConsentAgreeButtonId agreeLabel
         0.86 0.20 0.55 half (52 * scale)
     , SameLine
     , ButtonSized loginConsentDeclineButtonId "Decline" half (52 * scale)
     ]
  where
    scale = llScale layout
    width = contentWidth layout
    half = (width - 12 * scale) / 2
    textHeight = max (160 * scale) (llControlH layout - 330 * scale)
    body
      | T.null (T.strip (cpText prompt)) =
          "The grid did not send the text. Read the current terms on secondlife.com before you agree."
      | otherwise = cpText prompt
    paragraph line
      | T.null (T.strip line) = [Spacer (8 * scale)]
      | otherwise = [UIText line]
    (title, intro, agreeLabel) = case cpConsent prompt of
      ConsentTermsOfService ->
        ( "Terms of Service"
        , "Second Life needs you to agree to these terms before this account can log in."
        , "I agree" )
      ConsentCriticalMessage ->
        ( "Important message"
        , "Second Life needs you to read this message before this account can log in."
        , "I have read it" )

-- | The "Sign-in code" screen: the grid's headline, ONE code box, Log in and
-- Cancel.  The code is checked here before anything is sent.
renderMfa :: LoginLayout -> MfaPrompt -> [UICmd]
renderMfa layout prompt =
  eyebrow layout "TWO-STEP SIGN-IN"
  ++ screenTitle layout "Sign-in code"
  ++ [UIText headline]
  ++ [ UIText "Open your authenticator app and type the 6-digit code for this account."
     , Spacer (16 * scale) ]
  ++ maybe [] (\message ->
       [ ColorText message 1.00 0.62 0.68, Spacer (8 * scale) ]) (mpError prompt)
  ++ [ PushFont (13 * scale) True
     , ColorText "CODE" 0.78 0.64 0.75
     , PopFont
     , InputTextPersist loginMenuMfaCodeInputId "Sign-in code" width
     , Spacer (16 * scale)
     , ColorButtonSized loginMfaLoginButtonId "Log in" 0.86 0.20 0.55 half (52 * scale)
     , SameLine
     , ButtonSized loginMfaCancelButtonId "Cancel" half (52 * scale)
     ]
  where
    scale = llScale layout
    width = contentWidth layout
    half = (width - 12 * scale) / 2
    -- The grid's first paragraph, as for the refusal banner.
    headline = case filter (not . T.null) (map T.strip (T.lines (mpText prompt))) of
      (firstLine:_) -> firstLine
      [] -> "This account uses two-step sign-in."

renderLocalError :: LoginLayout -> Text -> [UICmd]
renderLocalError layout message =
  [ ColorText "PLEASE CHECK THIS" 1.0 0.55 0.67
  , ColorText message 1.0 0.76 0.82
  , Spacer (14 * llScale layout)
  ]

eyebrow :: LoginLayout -> Text -> [UICmd]
eyebrow layout label =
  [ PushFont (14 * llScale layout) True
  , ColorText label 0.93 0.42 0.70
  , PopFont
  ]

screenTitle :: LoginLayout -> Text -> [UICmd]
screenTitle layout label =
  [ PushFont (34 * llScale layout) True
  , ColorText label 0.98 0.90 0.96
  , PopFont
  ]

renderScreen :: LoginLayout -> LoginMenuModel -> [UICmd]
renderScreen layout model = case lmScreen model of
  ChooseYourHat -> renderChooser layout model
  ManageAccounts -> renderManager layout model
  AccountEditor intent -> renderEditor layout (isRetry model) intent
  ConfirmRemove profileId -> renderRemoveConfirmation layout model profileId
  LoginStarting label source -> renderLoginStarting layout label source

-- | [ROW72] The store the chooser works from.  A saved store this Windows user
-- may not restrict (a Run as administrator made it) stays on disk unread, and
-- the chooser starts empty: the login form plus one plain line.  The next
-- save moves the old folder aside ('Viewer.LoginProfiles.saveOverRefusedStore').
chooserStore :: LoginMenuModel -> Either StoreError LoginProfileStore
chooserStore model = case lmStore model of
  Left (StoreAclFailure _) -> Right emptyProfileStore
  other -> other

-- | The refused store's path, when the chooser is working around one.
refusedStorePath :: LoginMenuModel -> Maybe FilePath
refusedStorePath model = case lmStore model of
  Left (StoreAclFailure path) -> Just path
  _ -> Nothing

renderChooser :: LoginLayout -> LoginMenuModel -> [UICmd]
renderChooser layout model = case chooserStore model of
  Left storeError -> renderStoreFailure layout model storeError
  Right store
    | null (lpsProfiles store) -> renderEmptyState layout model
    | otherwise -> renderStoredAccounts layout model store

renderEmptyState :: LoginLayout -> LoginMenuModel -> [UICmd]
renderEmptyState layout model =
  eyebrow layout "WELCOME"
  ++ screenTitle layout "Log in to OpenGirl."
  -- One line only: once a save found the folder cannot be moved, the error
  -- line with the way out replaces this one.
  ++ (case refusedStorePath model of
        Just _ | not (maybe False isRenameRefusedLine (lmError model)) ->
          [ColorText refusedStoreLine 1.0 0.65 0.73]
        _ -> [])
  ++ [ UIText "Use your Second Life account name."
     , Spacer (18 * scale)
     ]
  ++ renderAccountFields layout (isRetry model) AddAccount
  ++ case lmLegacy model of
       Right _ ->
         [ Spacer (14 * scale)
          , ButtonSized legacyButtonId "Continue with existing creds.txt" width (46 * scale)
          ]
       Left _ -> []
  ++ renderOAuthProviderTiles (lmOAuthRuntime model)
  ++ [ Spacer (22 * scale)
     , ButtonSized exitButtonId "Exit" (82 * scale) (42 * scale)
     ]
  where
    scale = llScale layout
    width = contentWidth layout

renderStoredAccounts :: LoginLayout -> LoginMenuModel -> LoginProfileStore -> [UICmd]
renderStoredAccounts layout model store =
  eyebrow layout "WELCOME BACK"
  ++ screenTitle layout "Choose your account."
  ++ [ UIText "Your last account is ready. No password prompt, no extra screen."
     , Spacer (22 * scale)
     ]
  ++ renderLastUsed layout model store
  ++ [ Spacer (25 * scale) ]
  ++ eyebrow layout "STORED ON THIS DEVICE"
  ++ concatMap (renderProfileCard layout) (zip [0 :: Int ..] (lpsProfiles store))
  ++ renderLegacyCard layout model
  ++ renderOAuthProviderTiles (lmOAuthRuntime model)
  ++ [ Spacer (20 * scale) ]
  ++ chooserFooter layout
  where
    scale = llScale layout

renderStoreFailure :: LoginLayout -> LoginMenuModel -> StoreError -> [UICmd]
renderStoreFailure layout model storeError =
  eyebrow layout "ACCOUNT STORE"
  ++ screenTitle layout "Saved accounts need attention."
  ++ [ UIText "OpenGirl left the file untouched so nothing could be lost."
     , Spacer (18 * scale)
     , ColorText (T.pack (renderStoreError storeError)) 1.0 0.65 0.73
     , Spacer (22 * scale)
     ]
  ++ case lmLegacy model of
       Right _ ->
         [ ColorButtonSized legacyButtonId "Continue with existing creds.txt"
             0.86 0.20 0.55 width (54 * scale)
         , Spacer (14 * scale)
         ]
       Left _ -> []
  ++ [ ButtonSized reloadButtonId "Reload saved accounts" width (48 * scale)
     , Spacer (24 * scale)
     , ButtonSized exitButtonId "Exit" (100 * scale) (42 * scale)
     ]
  where
    scale = llScale layout
    width = contentWidth layout

renderLastUsed :: LoginLayout -> LoginMenuModel -> LoginProfileStore -> [UICmd]
renderLastUsed layout model store = case lpsLastUsed store of
  Just (LastUsedProfile profileId)
    | Just profile <- find ((== profileId) . lpId) (lpsProfiles store) ->
         eyebrow layout "LAST USED"
         ++ [ ColorButtonSized lastUsedButtonId
               ("Log in as " <> profileAccountName profile)
               0.86 0.20 0.55 width (58 * scale)
           ]
  Just LastUsedLegacy -> case lmLegacy model of
    Right _ -> eyebrow layout "LAST USED"
      ++ [ ColorButtonSized lastUsedButtonId "Log in with existing creds.txt"
             0.86 0.20 0.55 width (58 * scale) ]
    Left _ -> noLastUsed
  _ -> noLastUsed
  where
    scale = llScale layout
    width = contentWidth layout
    noLastUsed =
      [ ColorText "Pick an account below. OpenGirl will remember it after a successful login."
          0.75 0.67 0.77
      ]

renderProfileCard :: LoginLayout -> (Int, LoginProfile) -> [UICmd]
renderProfileCard layout (index, profile) =
  [ Spacer (9 * scale)
  , ColorButtonSized (profileCardBase + fromIntegral index)
      ("Continue as " <> profileAccountName profile)
      0.18 0.09 0.20 width (48 * scale)
  ]
  where
    scale = llScale layout
    width = contentWidth layout

renderLegacyCard :: LoginLayout -> LoginMenuModel -> [UICmd]
renderLegacyCard layout model = case lmLegacy model of
  Right _ ->
    [ Spacer (12 * scale)
    , ButtonSized legacyButtonId "Use existing creds.txt" width (44 * scale)
    ]
  -- A missing legacy card is an implementation detail, not a first-run error.
  Left _ -> []
  where
    scale = llScale layout
    width = contentWidth layout

chooserFooter :: LoginLayout -> [UICmd]
chooserFooter layout =
  [ Separator
  , Spacer (10 * scale)
  , ButtonSized manageButtonId "Manage accounts" (190 * scale) (42 * scale)
  , SameLine
  , ButtonSized reloadButtonId "Reload" (105 * scale) (42 * scale)
  , SameLine
  , ButtonSized exitButtonId "Exit" (82 * scale) (42 * scale)
  ]
  where scale = llScale layout

renderManager :: LoginLayout -> LoginMenuModel -> [UICmd]
renderManager layout model =
  eyebrow layout "LOCAL ACCOUNT STORE"
  ++ screenTitle layout "Manage accounts."
  ++ [ UIText "Add, edit, or remove accounts saved only for this Windows user."
     , Spacer (18 * scale)
     ]
  ++ case lmStore model of
       Left storeError ->
         [ColorText (T.pack (renderStoreError storeError)) 1.0 0.55 0.64]
       Right store ->
         concatMap (renderManagedProfile layout) (zip [0 :: Int ..] (lpsProfiles store))
         ++ (if null (lpsProfiles store)
               then [ColorText "No stored accounts yet." 0.76 0.67 0.78, Spacer (14 * scale)]
               else [])
         ++ [ ColorButtonSized addButtonId "Add account"
                0.86 0.20 0.55 width (50 * scale)
            ]
         ++ case lmLegacy model of
              Right _ ->
                [ Spacer (10 * scale)
                , ButtonSized importButtonId "Import existing creds.txt" width (44 * scale)
                ]
              Left _ -> []
  ++ [ Spacer (22 * scale)
     , ButtonSized backButtonId "Back" (105 * scale) (42 * scale)
     , SameLine
     , ButtonSized reloadButtonId "Reload" (105 * scale) (42 * scale)
     ]
  where
    scale = llScale layout
    width = contentWidth layout

renderManagedProfile :: LoginLayout -> (Int, LoginProfile) -> [UICmd]
renderManagedProfile layout (index, profile) =
  [ PushFont (21 * scale) True
  , ColorText (profileAccountName profile) 0.95 0.78 0.89
  , PopFont
  , Spacer (5 * scale)
  -- [TWIN-NAMES] The number behind "##" (never shown) keeps the accounts apart: the window takes two buttons with one
  -- name for one button, and only the first of them answers a click.
  , ButtonSized (editProfileBase + fromIntegral index) ("Edit##" <> T.pack (show index)) half (40 * scale)
  , SameLine
  , ButtonSized (removeProfileBase + fromIntegral index) ("Remove##" <> T.pack (show index)) half (40 * scale)
  , Spacer (14 * scale)
  , Separator
  , Spacer (8 * scale)
  ]
  where
    scale = llScale layout
    half = (contentWidth layout - 12 * scale) / 2

-- | True once a refusal is on screen.  It changes only what the editor's help
-- line promises: "blank keeps the saved password" is true in general and
-- actively wrong here, because the saved password is the one that was refused.
--
-- [LOGIN-STORE] A saved password this Windows user cannot open is its own
-- case: nothing was refused, and a blank box would only come back to the same
-- note, so the help line promises neither.
data EditorRetry
  = NotRetrying
  | RetryRefused
  | RetryUnreadable
  deriving (Eq, Show)

isRetry :: LoginMenuModel -> EditorRetry
isRetry model = case lmLoginFailure model of
  Just message
    | isUnreadableNote message -> RetryUnreadable
    | isPasswordRefusal message -> RetryRefused
    | otherwise -> NotRetrying   -- no network, region down, already logged in: the password was not refused
  Nothing -> NotRetrying

renderEditor :: LoginLayout -> EditorRetry -> EditorIntent -> [UICmd]
renderEditor layout retrying intent =
  eyebrow layout "ACCOUNT"
  ++ screenTitle layout editorTitle
  ++ renderAccountFields layout retrying intent
  ++ [ Spacer (10 * scale)
     , ButtonSized cancelButtonId "Cancel" width (42 * scale)
     ]
  where
    scale = llScale layout
    width = contentWidth layout
    editorTitle = case intent of
      AddAccount -> "Log in with another account."
      ImportLegacyAccount -> "Import and log in."
      EditAccount _ -> "Update and log in."

renderAccountFields :: LoginLayout -> EditorRetry -> EditorIntent -> [UICmd]
renderAccountFields layout retrying intent =
  [ UIText editorHelp
  , Spacer (14 * scale)
  ]
  ++ field "ACCOUNT NAME"
       (InputTextPersist loginMenuAccountInputId "Account name" width)
  ++ field "PASSWORD"
       (InputPassword loginMenuPasswordInputId "Password" width)
  ++ [ ColorText "OpenGirl saves your password on this PC, locked to your Windows account."
         0.70 0.60 0.72
     , Spacer (16 * scale)
     , ColorButtonSized saveButtonId "Log in" 0.86 0.20 0.55 width (52 * scale)
     ]
  where
    scale = llScale layout
    width = contentWidth layout
    field label command =
      [ PushFont (13 * scale) True
      , ColorText label 0.78 0.64 0.75
      , PopFont
      , command
      , Spacer (7 * scale)
      ]
    editorHelp = case intent of
      AddAccount ->
        "Enter one username, or a legacy First Last account name."
      ImportLegacyAccount ->
        "Review the account imported from creds.txt, then log in."
      EditAccount _ -> case retrying of
        RetryRefused -> "Type the password again. Leaving it blank retries the one that was refused."
        RetryUnreadable -> "Type the password again."
        NotRetrying -> "Leave the password blank to keep the saved password."

renderRemoveConfirmation :: LoginLayout -> LoginMenuModel -> Text -> [UICmd]
renderRemoveConfirmation layout model profileId =
  let label = case lmStore model of
        Right store -> maybe "this account" profileAccountName
          (find ((== profileId) . lpId) (lpsProfiles store))
        Left _ -> "this account"
      scale = llScale layout
      width = contentWidth layout
  in eyebrow layout "REMOVE ACCOUNT"
     ++ screenTitle layout "Are you sure?"
     ++ [ UIText ("Remove " <> label <> " from this machine?")
        , UIText "This does not change the account itself or an existing creds.txt file."
        , Spacer (24 * scale)
        , ColorButtonSized confirmRemoveButtonId "Remove account"
            0.68 0.10 0.24 width (52 * scale)
        , Spacer (10 * scale)
        , ButtonSized cancelButtonId "Keep account" width (44 * scale)
        ]

renderLoginStarting :: LoginLayout -> Text -> Text -> [UICmd]
renderLoginStarting layout label source =
  eyebrow layout "ACCOUNT SELECTED"
  ++ screenTitle layout "Logging in as"
  ++ [ PushFont (30 * scale) True
     , ColorText label 0.96 0.48 0.75
     , PopFont
     , ColorText source 0.67 0.58 0.70
     , Spacer (30 * scale)
     , ProgressBar 0.72 "Starting OpenGirl..."
     , Spacer (18 * scale)
     , UIText "One click is all it takes. Your saved credentials are being handed to the normal viewer login path."
     ]
  where scale = llScale layout

beginProfileLogin :: LoginMenuModel -> Text -> LoginMenuModel
beginProfileLogin model profileId =
  let label = case lmStore model of
        Right store -> maybe "saved account" profileAccountName
          (find ((== profileId) . lpId) (lpsProfiles store))
        Left _ -> "saved account"
  in model
      { lmScreen = LoginStarting label "Saved on this device"
      , lmError = Nothing
      , lmLoginFailure = Nothing
      , lmConsent = Nothing
      , lmMfa = Nothing
      }

beginLegacyLogin :: LoginMenuModel -> LoginMenuModel
beginLegacyLogin model = model
  { lmScreen = LoginStarting "saved legacy account" "creds.txt"
  , lmError = Nothing
  , lmLoginFailure = Nothing
  , lmConsent = Nothing
  , lmMfa = Nothing
  }


loginMenuActionForEvent :: LoginMenuModel -> UIEvent -> Maybe LoginMenuAction
loginMenuActionForEvent model event
  -- The code screen is modal: its two buttons, and Enter in the code box.
  | Just _ <- lmMfa model = case event of
      ButtonClicked widgetId
        | widgetId == loginMfaLoginButtonId -> Just SubmitMfaCode
        | widgetId == loginMfaCancelButtonId -> Just CancelMfaCode
      TextChanged widgetId
        | widgetId == loginMenuMfaCodeInputId -> Just SubmitMfaCode
      _ -> Nothing
  -- The consent screen is modal: only its own two buttons do anything.
  | Just _ <- lmConsent model = case event of
      ButtonClicked widgetId
        | widgetId == loginConsentAgreeButtonId -> Just AgreeLoginConsent
        | widgetId == loginConsentDeclineButtonId -> Just DeclineLoginConsent
      _ -> Nothing
  | otherwise = case event of
  ButtonClicked widgetId -> buttonAction widgetId
  TextChanged widgetId
    | widgetId == loginMenuAccountInputId
      || widgetId == loginMenuPasswordInputId -> Just SaveAccountEditor
  _ -> Nothing
  where
    profiles = either (const []) lpsProfiles (lmStore model)
    indexed base widgetId
      | widgetId < base = Nothing
      | otherwise = atMay profiles (fromIntegral (widgetId - base))
    buttonAction widgetId
      | widgetId == lastUsedButtonId = lastUsedAction
      | widgetId == legacyButtonId = either (const Nothing) (const (Just SelectLegacy)) (lmLegacy model)
      | widgetId == manageButtonId = Just ShowManageAccounts
      | widgetId == reloadButtonId = Just ReloadMenuData
      | widgetId == exitButtonId = Just ExitLoginMenu
      | widgetId == backButtonId = Just ShowChooser
      | widgetId == addButtonId = Just ShowAddAccount
      | widgetId == importButtonId = either (const Nothing) (const (Just ShowImportLegacy)) (lmLegacy model)
      | widgetId == saveButtonId = Just SaveAccountEditor
      | widgetId == cancelButtonId = case lmScreen model of
          ConfirmRemove _ -> Just ShowManageAccounts
          AccountEditor _ -> Just ShowManageAccounts
          _ -> Just ShowChooser
      | widgetId == confirmRemoveButtonId = case lmScreen model of
          ConfirmRemove profileId -> Just (ConfirmProfileRemoval profileId)
          _ -> Nothing
      | Just provider <- oauthProviderForWidgetId widgetId
      , oauthProviderReady (lmOAuthRuntime model) provider =
          Just (LaunchOAuthSetup provider)
      | Just profile <- indexed profileCardBase widgetId
      , widgetId < editProfileBase = Just (SelectProfile (lpId profile))
      | Just profile <- indexed editProfileBase widgetId
      , widgetId < removeProfileBase = Just (ShowEditAccount (lpId profile))
      | Just profile <- indexed removeProfileBase widgetId
      , widgetId < loginMenuAccountInputId = Just (ShowRemoveConfirmation (lpId profile))
      | otherwise = Nothing
    lastUsedAction = case lmStore model of
      Left _ -> Nothing
      Right store -> case lpsLastUsed store of
        Nothing -> Nothing
        Just LastUsedLegacy -> either (const Nothing) (const (Just SelectLegacy)) (lmLegacy model)
        Just (LastUsedProfile profileId)
          | any ((== profileId) . lpId) profiles -> Just (SelectProfile profileId)
          | otherwise -> Nothing

atMay :: [a] -> Int -> Maybe a
atMay values index
  | index < 0 = Nothing
  | otherwise = case drop index values of
      value:_ -> Just value
      [] -> Nothing

profileAccountName :: LoginProfile -> Text
profileAccountName profile = formatLoginAccountName (lpFirst profile) (lpLast profile)


loginMenuWidgetIds :: [UICmd] -> [Word32]
loginMenuWidgetIds = map (crId . cmdToRaw)

loginMenuWindowCount :: [UICmd] -> Int
loginMenuWindowCount = length . filter isLoginMenuWindow
  where
    isLoginMenuWindow (BeginWindow title) = title == "##login-menu"
    isLoginMenuWindow _ = False
