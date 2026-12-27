{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Versioned local login-profile storage and live credential-source
-- resolution.  Password-bearing values deliberately have no derived 'Show'
-- instance.
--
-- [LOGIN-STORE] (lane-MFA 2026-11-13): the two secrets of a profile (the
-- password and the two-step trusted value) are sealed for this Windows user
-- ("Viewer.Dpapi") on disk, schema v2.  A v1 store (plaintext) still loads and
-- is rewritten as v2 by the next save.  There is no writer for v1 and no
-- switch that brings one back.  A sealed value this user cannot open is
-- carried through every save untouched, never wiped; it is opened only at the
-- point of use ('resolveCredentialSource', 'profileMfaTrusted').
module Viewer.LoginProfiles
  ( LoginProfile(..)
  , StoredSecret(..)
  , revealProfileStore
  , LastUsed(..)
  , LoginProfileStore(..)
  , CredentialFields(..)
  , CredentialOrigin(..)
  , ResolvedCredentials(..)
  , StoreError(..)
  , CredentialError(..)
  , loginProfileSchema
  , loginProfileStorePath
  , legacyCredentialsPath
  , legacyCredentialSearchPaths
  , renderLegacySearchOrder
  , profileStoreMaxBytes
  , emptyProfileStore
  , formatLoginAccountName
  , deriveLoginName
  , accountProfileId
  , upsertAccountProfile
  , validateProfileId
  , validateProfileStore
  , renderStoreError
  , renderCredentialError
  , renderCredentialErrorForLog
  , renderRejectedSourceForLog
  , loginIdentityLines
  , loggingInLine
  , unsealFailureLine
  , loadProfileStore
  , writeProfileStore
  , refusedStoreLine
  , renameRefusedLine
  , isRenameRefusedLine
  , logRefusedStore
  , saveOverRefusedStore
  , readLegacyCredentials
  , readLegacyCredentialsSearch
  , resolveCredentialSource
  , recordSuccessfulOrigin
  , clearLastUsedOrigin
  , RejectedLoginSource(..)
  , LoginFailureNote(..)
  , loginFailureNotePath
  , writeLoginFailureNote
  , writeLoginConsentNote
  , takeLoginFailureNote
  , loginConsentLogPath
  , recordLoginConsent
  , renderRejectedSelector
  , removeProfile
  , writeLoginMfaNote
  , loginMfaCodePath
  , rejectedMfaCodeOwner
  , originMfaCodeOwner
  , writeMfaCodeFile
  , takeMfaCodeFile
  , profileMfaTrusted
  , withProfileMfaTrusted
  , setProfileMfaTrusted
  ) where

import Control.Exception (IOException, SomeException, evaluate, try)
import Control.Monad (unless, when)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit, isSpace, toUpper)
import Data.List (find, group, intercalate, nubBy, sort)
import qualified Data.Set as Set
import Data.String (IsString(..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getFileSize
  , removeFile
#if !defined(mingw32_HOST_OS)
  , renameFile
#endif
  )
import System.Exit (ExitCode(..))
import System.FilePath (normalise, takeDirectory, takeFileName, (</>))
import System.IO (Handle, hClose, hFlush, openBinaryTempFile, stdout)
import Viewer.ReplayProcess (readProcessWithExitCode)

import Data.Word (Word32)
import Numeric (showHex)
import Viewer.Dpapi (SecretField(..), seal, unseal)
import Viewer.LaunchDisposition
  ( LaunchDisposition(..), LoginConsent(..), validLoginProfileSelector )
import Viewer.LaunchManifest (maskAvatarName, maskProfileId)
import Viewer.LoginMfa (MfaSecret, mfaCodeFresh, mfaSecretString, normaliseMfaCode)
import System.Directory (getModificationTime)
import System.Directory (doesPathExist, makeAbsolute, renameDirectory)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)

#if defined(mingw32_HOST_OS)
import Data.Bits ((.|.))
import Data.Int (Int32)
import Foreign.C.Types (CWchar)
import Foreign.Ptr (Ptr)
import Viewer.Win32 (withWideString)
#endif


-- | The schema every save writes: both secrets sealed for this Windows user.
loginProfileSchema :: Text
loginProfileSchema = "babygirl-login-profiles/v2"

-- | The older plaintext schema.  Read only; the next save rewrites it as v2.
loginProfileSchemaV1 :: Text
loginProfileSchemaV1 = "babygirl-login-profiles/v1"

-- OpenGirl establishes the executable directory as its working directory
-- before either the chooser or live credential resolution can run.  The
-- profile store stays executable-relative; legacy cards use the explicit
-- portable search declared below.
loginProfileStorePath :: FilePath
loginProfileStorePath = "login_profiles" </> "creds.txt"

legacyCredentialsPath :: FilePath
legacyCredentialsPath = "creds.txt"

-- | Where a refused login leaves its password-free note for the short-lived
-- chooser that is waiting on the viewer process.  It sits beside the profile
-- store because both processes resolve that directory the same way: OpenGirl
-- makes the executable directory its working directory before either the
-- chooser or live credential resolution runs.
loginFailureNotePath :: FilePath
loginFailureNotePath = "login_profiles" </> "last_login_failure.txt"

-- | Append-only local record of each Agree the person clicked (time, what,
-- which saved source).  Nothing secret, and it never leaves this machine.
loginConsentLogPath :: FilePath
loginConsentLogPath = "login_profiles" </> "login_consents.log"

-- | Portable legacy-card search order.  Runtime assets and a deliberately
-- staged credential card beside the executable win.  The original launch
-- working directory is second; maintained live launchers use that directory
-- as the repository root, preserving the historical repo-root creds.txt
-- convention without baking a machine-specific checkout path into the viewer.
legacyCredentialSearchPaths :: FilePath -> FilePath -> [FilePath]
legacyCredentialSearchPaths executableDirectory launchDirectory =
  nubBy samePath
    [ normalise (executableDirectory </> legacyCredentialsPath)
    , normalise (launchDirectory </> legacyCredentialsPath)
    ]
  where
    samePath left right = map toUpper left == map toUpper right

renderLegacySearchOrder :: [FilePath] -> String
renderLegacySearchOrder paths = "[" ++ intercalate " -> " paths ++ "]"

profileStoreMaxBytes :: Integer
profileStoreMaxBytes = 1024 * 1024

data LoginProfile = LoginProfile
  { lpId :: !Text
  , lpLabel :: !Text
  , lpFirst :: !Text
  , lpLast :: !Text
  , lpPassword :: !StoredSecret
  , lpMfaTrusted :: !(Maybe StoredSecret)
    -- ^ The 30-day trusted value from this account's last two-step sign-in
    -- on this machine.  Optional on disk.
  } deriving (Eq)

-- | One secret of a profile, as the store holds it in memory.
--
-- * 'SecretClear': typed just now, or read from a v1 (plaintext) store.  It
--   is sealed when the store is next written.
-- * 'SecretSealed': the raw sealed bytes as read from a v2 store.  Written
--   back verbatim, so a value this user cannot open is never lost to an
--   unrelated save.
--
-- No 'Show' instance, on purpose.  'Eq' is structural (a clear value never
-- equals a sealed one); it exists for the store's "did anything change"
-- checks and the offline gate, not for comparing secrets.
data StoredSecret
  = SecretClear !Text
  | SecretSealed !BS.ByteString

instance Eq StoredSecret where
  SecretClear left == SecretClear right = left == right
  SecretSealed left == SecretSealed right = left == right
  _ == _ = False

-- | A string literal is a clear secret (fixtures, mock profiles).
instance IsString StoredSecret where
  fromString = SecretClear . T.pack

secretIsEmpty :: StoredSecret -> Bool
secretIsEmpty secret = case secret of
  SecretClear clear -> T.null clear
  SecretSealed sealed -> BS.null sealed

-- | Open one secret at its point of use.  'Left' = the Win32 error code.
openSecret :: SecretField -> StoredSecret -> IO (Either Word32 Text)
openSecret field secret = case secret of
  SecretClear clear -> pure (Right clear)
  SecretSealed sealed -> unseal field sealed

-- | One log line per store event.  Masked ids, field names and error codes only:
-- never a login name, a secret, a sealed value, its text form or its length.
logStoreEvent :: String -> IO ()
logStoreEvent message = do
  putStrLn ("[LOGIN-STORE] " ++ message)
  hFlush stdout

renderWin32Code :: Word32 -> String
renderWin32Code code =
  let digits = showHex code ""
  in "0x" ++ replicate (8 - length digits) '0' ++ digits

logUnsealFailure :: Text -> String -> Word32 -> IO ()
logUnsealFailure profileId fieldName code =
  logStoreEvent (unsealFailureLine profileId fieldName code)

unsealFailureLine :: Text -> String -> Word32 -> String
unsealFailureLine profileId fieldName code =
  "unseal failed profile=" ++ maskProfileId (T.unpack profileId) ++ " field=" ++ fieldName
    ++ " err=" ++ renderWin32Code code
{-# INLINE unsealFailureLine #-}

-- | The run-log lines that say which account logs in and where its login came
-- from.  A saved login's id is made of the login name, so both print as the tag
-- 'maskAvatarName' gives the name.  Never a password, its length, a hash, raw
-- store content, env or argv.
loginIdentityLines :: ResolvedCredentials -> [String]
loginIdentityLines resolved =
  [ "[LOGIN-SOURCE] resolved=" ++ source ++ " menu=OFF"
  , "Reading credentials... (" ++ source ++ ")"
  , "[Login] account=" ++ maskAvatarName (cfFirst fields ++ " " ++ cfLast fields)
      ++ "  (from " ++ source ++ ")" ]
  where
    fields = rcFields resolved
    source = case rcOrigin resolved of
      OriginProfile profileId -> "profile @" ++ maskProfileId (T.unpack profileId)
      OriginLegacy path -> path
      OriginExplicitFile path -> path
{-# INLINE loginIdentityLines #-}

loggingInLine :: String -> String -> String
loggingInLine firstName lastName =
  "Logging in as " ++ maskAvatarName (firstName ++ " " ++ lastName) ++ "..."
{-# INLINE loggingInLine #-}

-- | The refused, consent and sign-in code lines' source, for the run log only: a
-- saved login prints as its tag.
renderRejectedSourceForLog :: RejectedLoginSource -> String
renderRejectedSourceForLog source = case source of
  RejectedProfile profileId -> "profile@" ++ maskProfileId (T.unpack profileId)
  RejectedLegacy -> "creds.txt"
  RejectedOtherSource -> "other"
{-# INLINE renderRejectedSourceForLog #-}

-- | 'renderCredentialError' for the run log: the same text without the login
-- name.  The window the person sees keeps the name.
renderCredentialErrorForLog :: CredentialError -> String
renderCredentialErrorForLog err = case err of
  CredentialStaleLastUsed profileId ->
    "last-used profile no longer exists: " ++ maskProfileId (T.unpack profileId)
  _ -> renderCredentialError err
{-# INLINE renderCredentialErrorForLog #-}

-- | Every secret of the store opened, or 'Nothing' if any one cannot be.
-- For the offline gate (comparing a reloaded store with what was written);
-- production opens only the one profile being logged in.
revealProfileStore :: LoginProfileStore -> IO (Maybe LoginProfileStore)
revealProfileStore store = do
  revealed <- mapM revealProfile (lpsProfiles store)
  pure (fmap (\profiles -> store { lpsProfiles = profiles }) (sequence revealed))
  where
    revealProfile profile = do
      password <- openSecret FieldPassword (lpPassword profile)
      trusted <- case lpMfaTrusted profile of
        Nothing -> pure (Right Nothing)
        Just secret -> fmap Just <$> openSecret FieldMfaTrusted secret
      pure $ case (password, trusted) of
        (Right clearPassword, Right clearTrusted) -> Just profile
          { lpPassword = SecretClear clearPassword
          , lpMfaTrusted = fmap SecretClear clearTrusted
          }
        _ -> Nothing

-- Never make a password printable by accident in a test failure or exception.
instance Show LoginProfile where
  show profile = "LoginProfile{id=" ++ show (lpId profile)
    ++ ",label=" ++ show (lpLabel profile) ++ ",credentials=<redacted>}"

data LastUsed
  = LastUsedProfile !Text
  | LastUsedLegacy
  deriving (Eq, Show)

data LoginProfileStore = LoginProfileStore
  { lpsSchema :: !Text
  , lpsLastUsed :: !(Maybe LastUsed)
  , lpsProfiles :: ![LoginProfile]
  } deriving (Eq)

instance Show LoginProfileStore where
  show store = "LoginProfileStore{schema=" ++ show (lpsSchema store)
    ++ ",last_used=" ++ show (lpsLastUsed store)
    ++ ",profiles=" ++ show (map lpId (lpsProfiles store)) ++ "}"

data CredentialFields = CredentialFields
  { cfFirst :: !String
  , cfLast :: !String
  , cfPassword :: !String
  } deriving (Eq)

instance Show CredentialFields where
  show fields = "CredentialFields{first=" ++ show (cfFirst fields)
    ++ ",last=" ++ show (cfLast fields) ++ ",password=<redacted>}"

data CredentialOrigin
  = OriginProfile !Text
  | OriginLegacy !FilePath
  | OriginExplicitFile !FilePath
  deriving (Eq, Show)

data ResolvedCredentials = ResolvedCredentials
  { rcFields :: !CredentialFields
  , rcOrigin :: !CredentialOrigin
  } deriving (Eq)

instance Show ResolvedCredentials where
  show resolved = "ResolvedCredentials{origin=" ++ show (rcOrigin resolved)
    ++ ",credentials=<redacted>}"

data StoreError
  = StoreTooLarge
  | StoreInvalidJSON
  | StoreDuplicateJSONKey
  | StoreUnknownSchema
  | StoreTooManyProfiles
  | StoreDuplicateProfileId
  | StoreInvalidProfileId
  | StoreEmptyField
  | StoreIOFailure !FilePath
  | StoreAclFailure !FilePath
  | StoreAtomicReplaceFailure !FilePath
  | StoreSealFailure !Word32
    -- ^ Windows refused to seal a secret (the code is the Win32 error).  The
    -- write is refused and the old file is untouched; there is no plaintext
    -- fallback.
  | StoreRenameRefused !FilePath
    -- ^ A store this user may not restrict could not be moved aside (the path
    -- is the absolute folder).  Nothing moved and nothing was written.
  deriving (Eq, Show)

data CredentialError
  = CredentialStoreError !StoreError
  | CredentialStoreMissing !FilePath
  | CredentialLegacyNotFound ![FilePath]
  | CredentialLegacyUnreadable !FilePath
  | CredentialLegacyMalformed !FilePath
  | CredentialUnknownProfile !Text
  | CredentialNoLastUsed
  | CredentialStaleLastUsed !Text
  | CredentialInvalidProfileSelector
  | CredentialDispositionHasNoSource
  | CredentialSecretUnreadable !Text
    -- ^ This profile's saved password cannot be opened by this Windows user
    -- (another user, another PC, a reset Windows profile, a damaged value).
    -- The person types it again; nothing is wiped.
  deriving (Eq, Show)

renderStoreError :: StoreError -> String
renderStoreError err = case err of
  StoreTooLarge -> "profile store exceeds the 1 MiB limit"
  StoreInvalidJSON -> "profile store is not valid UTF-8 JSON"
  StoreDuplicateJSONKey -> "profile store contains a duplicate JSON key"
  StoreUnknownSchema -> "profile store schema is not supported"
  StoreTooManyProfiles -> "profile store contains more than 64 profiles"
  StoreDuplicateProfileId -> "profile store contains duplicate saved accounts"
  StoreInvalidProfileId -> "saved account data contains an invalid internal key"
  StoreEmptyField -> "profile store contains an empty required field"
  StoreIOFailure path -> "profile store I/O failed at " ++ path
  StoreAclFailure path -> "could not restrict profile-store ACL at " ++ path
  StoreAtomicReplaceFailure path -> "could not atomically replace profile store at " ++ path
  StoreSealFailure _ ->
    "Windows could not protect the saved password for this user; nothing was saved"
  StoreRenameRefused path -> T.unpack (renameRefusedLine path)

renderCredentialError :: CredentialError -> String
renderCredentialError err = case err of
  CredentialStoreError storeErr -> renderStoreError storeErr
  CredentialStoreMissing path -> "profile store is missing at " ++ path
  CredentialLegacyNotFound paths ->
    "credential file was not found; legacy search=" ++ renderLegacySearchOrder paths
  CredentialLegacyUnreadable path -> "credential file could not be read at " ++ path
  CredentialLegacyMalformed path ->
    "credential file must have 3 lines (first, last, password) at " ++ path
  CredentialUnknownProfile _ -> "saved account was not found"
  CredentialNoLastUsed ->
    "no last-used login exists; open the chooser and complete one successful login first"
  CredentialStaleLastUsed profileId ->
    "last-used profile no longer exists: " ++ T.unpack profileId
  CredentialInvalidProfileSelector -> "profile selector is empty or invalid"
  CredentialDispositionHasNoSource -> "launch disposition does not resolve live credentials"
  CredentialSecretUnreadable _ ->
    "The saved password for this account can't be read by this Windows user. Type it again."

emptyProfileStore :: LoginProfileStore
emptyProfileStore = LoginProfileStore loginProfileSchema Nothing []


-- On-disk profile shapes.  There is deliberately NO 'Aeson.ToJSON' instance
-- for a profile or the store: the only encoder is 'sealedStoreBytes', which
-- refuses a clear secret, so no code path can put a plaintext secret on disk.
--
--   v1 (read only): the secret keys hold plaintext.
--   v2: "password_dpapi" / "mfa_trusted_dpapi" hold base64 of the sealed bytes.
--
-- No mixed form: a v2 profile carrying a v1 secret key (or the reverse) is
-- refused as invalid.

parseProfileV1 :: Aeson.Value -> Parser LoginProfile
parseProfileV1 = Aeson.withObject "login profile" $ \object -> do
  when (KeyMap.member "password_dpapi" object || KeyMap.member "mfa_trusted_dpapi" object) $
    fail "sealed key in a v1 profile"
  LoginProfile
    <$> object .: "id"
    <*> object .: "label"
    <*> object .: "first"
    <*> object .: "last"
    <*> (SecretClear <$> object .: "password")
    <*> (fmap SecretClear . nonBlank <$> object .:? "mfa_trusted")
  where
    nonBlank value = case value of
      Just text | not (T.null (T.strip text)) -> Just text
      _ -> Nothing

parseProfileV2 :: Aeson.Value -> Parser LoginProfile
parseProfileV2 = Aeson.withObject "login profile" $ \object -> do
  when (KeyMap.member "password" object || KeyMap.member "mfa_trusted" object) $
    fail "plaintext key in a v2 profile"
  LoginProfile
    <$> object .: "id"
    <*> object .: "label"
    <*> object .: "first"
    <*> object .: "last"
    <*> (object .: "password_dpapi" >>= sealedField)
    <*> (object .:? "mfa_trusted_dpapi" >>= traverse sealedField)
  where
    sealedField :: Text -> Parser StoredSecret
    sealedField encoded = case B64.decode (TE.encodeUtf8 encoded) of
      Right sealed | not (BS.null sealed) -> pure (SecretSealed sealed)
      _ -> fail "sealed field is not base64"

-- | The v2 object for one profile; 'Nothing' if a secret is still clear.
sealedProfileValue :: LoginProfile -> Maybe Aeson.Value
sealedProfileValue profile = do
  password <- sealedText (lpPassword profile)
  trusted <- traverse sealedText (lpMfaTrusted profile)
  Just $ Aeson.object $
    [ "id" .= lpId profile
    , "label" .= lpLabel profile
    , "first" .= lpFirst profile
    , "last" .= lpLast profile
    , "password_dpapi" .= password
    ]
    -- Absent, not null, when there is none.
    ++ [ "mfa_trusted_dpapi" .= value | Just value <- [trusted] ]
  where
    sealedText secret = case secret of
      SecretSealed sealed -> Just (TE.decodeUtf8 (B64.encode sealed))
      SecretClear _ -> Nothing

-- | The store file's bytes (always v2); 'Nothing' if any secret is clear.
sealedStoreBytes :: LoginProfileStore -> Maybe BS.ByteString
sealedStoreBytes store = do
  profiles <- mapM sealedProfileValue (lpsProfiles store)
  Just $ BL.toStrict (Aeson.encode (Aeson.object
    [ "schema" .= loginProfileSchema
    , "last_used" .= lpsLastUsed store
    , "profiles" .= profiles
    ])) <> "\n"

-- | Seal every clear secret; sealed ones pass through byte for byte.
sealProfileStore :: LoginProfileStore -> IO (Either StoreError LoginProfileStore)
sealProfileStore store = do
  sealed <- mapM sealProfile (lpsProfiles store)
  case sequence sealed of
    Left code -> do
      logStoreEvent ("seal failed err=" ++ renderWin32Code code)
      pure (Left (StoreSealFailure code))
    Right profiles -> pure (Right store { lpsProfiles = profiles })
  where
    sealProfile profile = do
      password <- sealSecret FieldPassword (lpPassword profile)
      trusted <- case lpMfaTrusted profile of
        Nothing -> pure (Right Nothing)
        Just secret -> fmap Just <$> sealSecret FieldMfaTrusted secret
      pure $ do
        sealedPassword <- password
        sealedTrusted <- trusted
        Right profile { lpPassword = sealedPassword, lpMfaTrusted = sealedTrusted }
    sealSecret field secret = case secret of
      SecretSealed _ -> pure (Right secret)
      SecretClear clear -> fmap SecretSealed <$> seal field clear

instance Aeson.ToJSON LastUsed where
  toJSON lastUsed = case lastUsed of
    LastUsedProfile profileId -> Aeson.object
      [ "kind" .= ("profile" :: Text), "id" .= profileId ]
    LastUsedLegacy -> Aeson.object ["kind" .= ("legacy" :: Text)]

instance Aeson.FromJSON LastUsed where
  parseJSON = Aeson.withObject "last used login" $ \object -> do
    kindName <- object .: "kind" :: Parser Text
    case kindName of
      "profile" -> LastUsedProfile <$> object .: "id"
      "legacy" -> pure LastUsedLegacy
      _ -> fail "unsupported last_used kind"

-- | Both readable schemas load as the current one ('lpsSchema' = v2): in
-- memory there is one store shape, and every save writes v2.  Any other
-- schema keeps its name and no profiles, so validation reports it as
-- unsupported and nothing is rewritten.
instance Aeson.FromJSON LoginProfileStore where
  parseJSON = Aeson.withObject "login profile store" $ \object -> do
    schema <- object .: "schema" :: Parser Text
    lastUsed <- object .:? "last_used"
    rawProfiles <- object .: "profiles" :: Parser [Aeson.Value]
    if schema == loginProfileSchema
      then LoginProfileStore loginProfileSchema lastUsed <$> mapM parseProfileV2 rawProfiles
      else if schema == loginProfileSchemaV1
        then LoginProfileStore loginProfileSchema lastUsed <$> mapM parseProfileV1 rawProfiles
        else pure (LoginProfileStore schema lastUsed [])


validateProfileId :: Text -> Bool
validateProfileId = validLoginProfileSelector . T.unpack

-- | Display the account name represented by the login protocol's legacy
-- first/last pair.  Modern single-name accounts use the protocol-required
-- @Resident@ last name, which is not part of the account name people enter.
formatLoginAccountName :: Text -> Text -> Text
formatLoginAccountName firstName lastName
  | T.toCaseFold lastName == "resident" = firstName
  | otherwise = firstName <> " " <> lastName

-- | Derive the two fields required by the SL login protocol from the account
-- name shown in the UI.  The accepted public forms are a modern single-word
-- username or one legacy @First Last@ pair.
deriveLoginName :: Text -> Either Text (Text, Text)
deriveLoginName rawAccount = case T.words rawAccount of
  [] -> Left "Account name is required."
  -- A10 (alpha 11-10): a legacy account's USERNAME is "first.last" (SL's own username form for
  -- them); typed as one word it went out as first="first.last", last="Resident" and was refused.
  -- Exactly one dot with both sides non-empty = that pair. Modern single-word usernames have no
  -- dot, so none of them changes; "first.resident" = the modern name "first". The internal
  -- profile id is "first.last" either way ('accountProfileId').
  [oneWord]
    | Just (firstName, lastName) <- splitLegacyUsername oneWord -> do
        validatePart firstName
        validatePart lastName
        Right (firstName, if T.toCaseFold lastName == "resident" then "Resident" else lastName)
  [firstName] -> do
    validatePart firstName
    Right (firstName, "Resident")
  [firstName, lastName] -> do
    validatePart firstName
    validatePart lastName
    Right (firstName, lastName)
  _ -> Left "Use one account name or one legacy First Last name."
  where
    splitLegacyUsername w = case T.splitOn "." w of
      [f, l] | not (T.null f) && not (T.null l) -> Just (f, l)
      _ -> Nothing
    validatePart part
      | validateProfileId part = Right ()
      | otherwise = Left
          "Account names may use letters, numbers, dot, underscore, or dash."

-- | Stable, shell-safe internal selector derived from the account name.  This
-- matches SL's username convention: single-name accounts keep that name and
-- legacy pairs use @first.last@.  It is deliberately never rendered by the UI.
accountProfileId :: Text -> Either Text Text
accountProfileId rawAccount = do
  (firstName, lastName) <- deriveLoginName rawAccount
  let profileId
        | T.toCaseFold lastName == "resident" = T.toLower firstName
        | otherwise = T.toLower firstName <> "." <> T.toLower lastName
  if validateProfileId profileId
    then Right profileId
    else Left "Account name could not be converted to an internal selector."

-- | Pure account editor reducer shared by production and the offline gate.
-- 'Nothing' adds an account; 'Just' replaces that existing internal selector.
-- A blank password is accepted only for an edit, where it retains the saved
-- secret (a sealed value is carried through untouched, never opened here).
upsertAccountProfile
  :: Maybe Text
  -> Text
  -> Text
  -> LoginProfileStore
  -> Either Text (LoginProfile, LoginProfileStore)
upsertAccountProfile maybeOldId rawAccount enteredPassword store = do
  (firstName, lastName) <- deriveLoginName rawAccount
  profileId <- accountProfileId rawAccount
  oldProfile <- case maybeOldId of
    Nothing -> Right Nothing
    Just oldId -> Just <$> maybe
      (Left "Saved account no longer exists.")
      Right
      (find ((== oldId) . lpId) (lpsProfiles store))
  password <- case oldProfile of
    Just existing
      | T.null enteredPassword -> Right (lpPassword existing)
      | otherwise -> Right (SecretClear enteredPassword)
    Nothing
      | T.null enteredPassword -> Left "Password is required."
      | otherwise -> Right (SecretClear enteredPassword)
  let accountName = formatLoginAccountName firstName lastName
      -- Trust belongs to the account on this machine: an edit of the same
      -- account keeps it (a new password included); a different account
      -- starts without one.
      trusted = case oldProfile of
        Just existing | lpId existing == profileId -> lpMfaTrusted existing
        _ -> Nothing
      profile = LoginProfile profileId accountName firstName lastName password trusted
      newProfiles = case maybeOldId of
        Nothing -> lpsProfiles store ++ [profile]
        Just oldId -> map
          (\existing -> if lpId existing == oldId then profile else existing)
          (lpsProfiles store)
      newLastUsed = case (maybeOldId, lpsLastUsed store) of
        (Just oldId, Just (LastUsedProfile current))
          | oldId == current -> Just (LastUsedProfile profileId)
        _ -> lpsLastUsed store
      updatedStore = store
        { lpsProfiles = newProfiles
        , lpsLastUsed = newLastUsed
        }
  case validateProfileStore updatedStore of
    Left storeError -> Left (T.pack (renderStoreError storeError))
    Right _ -> Right (profile, updatedStore)

validateProfileStore :: LoginProfileStore -> Either StoreError LoginProfileStore
validateProfileStore store
  | lpsSchema store /= loginProfileSchema = Left StoreUnknownSchema
  | length profiles > 64 = Left StoreTooManyProfiles
  | not (null duplicateIds) = Left StoreDuplicateProfileId
  | any (not . validateProfileId . lpId) profiles = Left StoreInvalidProfileId
  | any emptyProfileField profiles = Left StoreEmptyField
  | any invalidLastUsed (lpsLastUsed store) = Left StoreInvalidProfileId
  | otherwise = Right store
  where
    profiles = lpsProfiles store
    duplicateIds =
      [ value
      | grouped@(value:_) <- group (sort (map lpId profiles))
      , length grouped > 1
      ]
    emptyProfileField profile =
      T.null (T.strip (lpLabel profile))
      || T.null (T.strip (lpFirst profile))
      || T.null (T.strip (lpLast profile))
      || secretIsEmpty (lpPassword profile)
    invalidLastUsed (LastUsedProfile profileId) = not (validateProfileId profileId)
    invalidLastUsed LastUsedLegacy = False


loadProfileStore :: FilePath -> IO (Either StoreError LoginProfileStore)
loadProfileStore path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right emptyProfileStore)
    else do
      sizeResult <- try (getFileSize path) :: IO (Either IOException Integer)
      case sizeResult of
        Left _ -> pure (Left (StoreIOFailure path))
        Right size | size > profileStoreMaxBytes -> pure (Left StoreTooLarge)
        Right _ -> do
          aclResult <- enforceUserOnlyAcl path False
          case aclResult of
            Left aclError -> pure (Left aclError)
            Right () -> do
              bytesResult <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
              pure $ case bytesResult of
                Left _ -> Left (StoreIOFailure path)
                Right bytes -> decodeProfileStore bytes

decodeProfileStore :: BS.ByteString -> Either StoreError LoginProfileStore
decodeProfileStore bytes = do
  case duplicateKeyCheck bytes of
    Left DuplicateKey -> Left StoreDuplicateJSONKey
    Left InvalidJSONShape -> Left StoreInvalidJSON
    Right () -> Right ()
  decoded <- case Aeson.eitherDecodeStrict' bytes of
    Left _ -> Left StoreInvalidJSON
    Right value -> Right value
  validateProfileStore decoded


writeProfileStore :: FilePath -> LoginProfileStore -> IO (Either StoreError ())
writeProfileStore path store = case validateProfileStore store of
  Left validationError -> pure (Left validationError)
  Right validStore -> do
    -- Seal first; a refusal leaves the old file exactly as it was.
    sealed <- sealProfileStore validStore
    case sealed of
      Left sealError -> pure (Left sealError)
      Right sealedStore -> case sealedStoreBytes sealedStore of
        -- Unreachable after a successful seal; refuse rather than guess.
        Nothing -> pure (Left (StoreSealFailure 0))
        Just contents -> writeUserOnlyFile path contents

-- | A file only this Windows user can read: user-only directory, a user-only
-- temp file beside the target, then an atomic replace.
writeUserOnlyFile :: FilePath -> BS.ByteString -> IO (Either StoreError ())
writeUserOnlyFile path contents = do
    let directory = takeDirectory path
    directoryResult <- try (createDirectoryIfMissing True directory)
      :: IO (Either IOException ())
    case directoryResult of
      Left _ -> pure (Left (StoreIOFailure directory))
      Right () -> do
        dirAcl <- enforceUserOnlyAcl directory True
        case dirAcl of
          Left aclError -> pure (Left aclError)
          Right () -> writeTempAndReplace directory contents
  where
    writeTempAndReplace directory payload = do
      opened <- try (openBinaryTempFile directory (takeFileName path ++ ".tmp"))
        :: IO (Either IOException (FilePath, Handle))
      case opened of
        Left _ -> pure (Left (StoreIOFailure path))
        Right (tempPath, handle) -> do
          writeResult <- try $ do
            BS.hPut handle payload
            hFlush handle
            hClose handle
          case (writeResult :: Either IOException ()) of
            Left _ -> do
              _ <- try (hClose handle) :: IO (Either IOException ())
              removeQuietly tempPath
              pure (Left (StoreIOFailure path))
            Right () -> do
              tempAcl <- enforceUserOnlyAcl tempPath False
              case tempAcl of
                Left aclError -> removeQuietly tempPath >> pure (Left aclError)
                Right () -> do
                  replaced <- atomicReplace tempPath path
                  if not replaced
                    then removeQuietly tempPath >> pure (Left (StoreAtomicReplaceFailure path))
                    else enforceUserOnlyAcl path False

removeQuietly :: FilePath -> IO ()
removeQuietly path = do
  _ <- try (removeFile path) :: IO (Either IOException ())
  pure ()


-- | [ROW72] The chooser's one line over a saved store this Windows user may
-- not restrict (a Run as administrator made it).  It names no file and nothing
-- from inside one.
refusedStoreLine :: Text
refusedStoreLine =
  "Your saved login can't be used: OpenGirl was run as administrator once."
  <> " Log in again to save it."

-- | [ROW72] The way out when that store cannot be moved aside either.  The
-- path is the absolute login_profiles folder.
renameRefusedLine :: FilePath -> Text
renameRefusedLine folder =
  renameRefusedLead
  <> " Rename or delete this folder, then start OpenGirl again: " <> T.pack folder

renameRefusedLead :: Text
renameRefusedLead =
  "OpenGirl can't use its saved logins folder (it was made by a Run as administrator)."

-- | True for a line from 'renameRefusedLine', whatever its path.
isRenameRefusedLine :: Text -> Bool
isRenameRefusedLine = T.isPrefixOf renameRefusedLead

-- | Log a refused store: absolute path and owner.  Its contents are never read.
logRefusedStore :: FilePath -> IO ()
logRefusedStore path = do
  absolute <- absoluteOr path
  owner <- pathOwner path
  putStrLn $ "[LOGIN-STORE] saved login refused (this user may not restrict it; kept, not read): path="
          ++ absolute ++ " owner=" ++ owner
  hFlush stdout

-- | [ROW72] Save over a refused store.  Validate first (nothing moves if the
-- new store is invalid), move the store folder aside to the first free
-- @<folder>.refused-N@ (never over an existing path, never deleted, never
-- read), then write the new store at the original path.  Returns the aside.
-- A refused move leaves everything where it was and writes nothing:
-- 'StoreRenameRefused' with the absolute folder.
saveOverRefusedStore :: FilePath -> LoginProfileStore -> IO (Either StoreError FilePath)
saveOverRefusedStore storePath store = case validateProfileStore store of
  Left validationError -> pure (Left validationError)
  Right _ -> do
    let folder = takeDirectory storePath
    absolute <- absoluteOr folder
    owner <- pathOwner folder
    let refuse reason = do
          putStrLn $ "[LOGIN-STORE] refused store NOT moved (" ++ reason ++ "): path="
                  ++ absolute ++ " owner=" ++ owner ++ "; nothing written"
          hFlush stdout
          pure (Left (StoreRenameRefused absolute))
    if takeFileName folder `elem` ["", ".", ".."]
      then refuse "no store folder of its own"
      else do
        aside <- firstFreeAside folder
        case aside of
          Nothing -> refuse "no free .refused-N name"
          Just asidePath -> do
            moved <- try (renameDirectory folder asidePath) :: IO (Either IOException ())
            case moved of
              Left _ -> refuse ("rename to " ++ asidePath ++ " refused")
              Right () -> do
                asideAbsolute <- absoluteOr asidePath
                putStrLn $ "[LOGIN-STORE] refused store moved aside (kept, not read): from="
                        ++ absolute ++ " to=" ++ asideAbsolute ++ " owner=" ++ owner
                hFlush stdout
                written <- writeProfileStore storePath store
                pure (asidePath <$ written)

-- | The first of @<folder>.refused-1@ .. @-100@ that does not exist.
firstFreeAside :: FilePath -> IO (Maybe FilePath)
firstFreeAside folder = go (1 :: Int)
  where
    go n
      | n > 100 = pure Nothing
      | otherwise = do
          let candidate = folder ++ ".refused-" ++ show n
          taken <- doesPathExist candidate
          if taken then go (n + 1) else pure (Just candidate)

absoluteOr :: FilePath -> IO FilePath
absoluteOr path = do
  result <- try (makeAbsolute path) :: IO (Either IOException FilePath)
  pure (either (const path) id result)

-- | The owner Windows reports for a path, for the log only ("unknown" when it
-- cannot be asked).
pathOwner :: FilePath -> IO String
pathOwner path = do
  let quoted = "'" ++ concatMap (\c -> if c == '\'' then "''" else [c]) path ++ "'"
  result <- try (readProcessWithExitCode "powershell"
      [ "-NoProfile", "-NonInteractive", "-Command"
      , "(Get-Acl -LiteralPath " ++ quoted ++ ").Owner" ] "")
    :: IO (Either SomeException (ExitCode, String, String))
  pure $ case result of
    Right (ExitSuccess, out, _)
      | owner <- trim out, not (null owner) -> owner
    _ -> "unknown"
  where
    trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse


-- | Restrict the store directory and files to the current Windows user.  The
-- icacls arguments contain paths and a SID only; no credential field ever
-- crosses argv or environment.  The grant names the process token's user SID,
-- not %USERDOMAIN%\%USERNAME%: under OpenSSH USERDOMAIN=WORKGROUP, which
-- icacls cannot map (rc 1332), and every store load and write then failed.
enforceUserOnlyAcl :: FilePath -> Bool -> IO (Either StoreError ())
#if defined(mingw32_HOST_OS)
enforceUserOnlyAcl path isDirectory = do
  sid <- currentUserSid
  case sid of
    Nothing -> pure (Left (StoreAclFailure path))
    Just userSid -> do
      let grant = "*" ++ userSid ++ if isDirectory then ":(OI)(CI)F" else ":(F)"
          args =
            [ path, "/inheritance:r", "/grant:r", grant
            , "/remove:g", "*S-1-1-0", "*S-1-5-11", "*S-1-5-32-545", "/Q"
            ]
      result <- try (readProcessWithExitCode "icacls" args "")
        :: IO (Either SomeException (ExitCode, String, String))
      pure $ case result of
        Right (ExitSuccess, _, _) -> Right ()
        _ -> Left (StoreAclFailure path)

-- | The process token's user SID ("S-1-5-21-..."): the last CSV field of
-- @whoami /user /fo csv /nh@.
currentUserSid :: IO (Maybe String)
currentUserSid = do
  result <- try (readProcessWithExitCode "whoami" ["/user", "/fo", "csv", "/nh"] "")
    :: IO (Either SomeException (ExitCode, String, String))
  pure $ case result of
    Right (ExitSuccess, out, _) ->
      let sid = filter (\c -> c /= '"' && not (isSpace c)) (reverse (takeWhile (/= ',') (reverse out)))
      in if take 4 sid == "S-1-" then Just sid else Nothing
    _ -> Nothing
#else
enforceUserOnlyAcl path _ = pure (Left (StoreAclFailure path))
#endif


#if defined(mingw32_HOST_OS)
-- [FZ-R1 (a)] safe, not unsafe: a WRITE_THROUGH rename held on a slow volume inside an unsafe call holds its capability, so a
-- GC sync waits on it and every Haskell thread stalls; a safe call stalls only the caller.
foreign import ccall safe "MoveFileExW"
  c_MoveFileExW :: Ptr CWchar -> Ptr CWchar -> Word32 -> IO Int32

atomicReplace :: FilePath -> FilePath -> IO Bool
atomicReplace source destination =
  withWideString source $ \sourceW ->
    withWideString destination $ \destinationW -> do
      let moveFileReplaceExisting = 0x1
          moveFileWriteThrough = 0x8
      result <- c_MoveFileExW sourceW destinationW
        (moveFileReplaceExisting .|. moveFileWriteThrough)
      pure (result /= 0)
#else
atomicReplace :: FilePath -> FilePath -> IO Bool
atomicReplace source destination = do
  result <- try (renameFile source destination) :: IO (Either IOException ())
  pure (either (const False) (const True) result)
#endif


readLegacyCredentials :: FilePath -> IO (Either CredentialError CredentialFields)
readLegacyCredentials path = do
  -- Force the lazy String while it is still inside 'try'; otherwise a disk or
  -- decoding exception could escape later while 'lines' consumes it.
  rawResult <- (try $ do
    raw <- readFile path
    _ <- evaluate (length raw)
    pure raw) :: IO (Either IOException String)
  pure $ case rawResult of
    Left _ -> Left (CredentialLegacyUnreadable path)
    Right raw -> case lines raw of
      firstName:lastName:password:_ ->
        Right (CredentialFields firstName lastName password)
      _ -> Left (CredentialLegacyMalformed path)

-- | Resolve the first existing legacy card in the declared search order.  An
-- existing-but-broken higher-priority file is authoritative and fails; it is
-- never skipped in favor of a different account at a lower-priority path.
readLegacyCredentialsSearch
  :: [FilePath]
  -> IO (Either CredentialError ResolvedCredentials)
readLegacyCredentialsSearch paths = go paths
  where
    go [] = pure (Left (CredentialLegacyNotFound paths))
    go (path:rest) = do
      exists <- doesFileExist path
      if not exists
        then go rest
        else fmap
          (fmap (\fields -> ResolvedCredentials fields (OriginLegacy path)))
          (readLegacyCredentials path)

resolveCredentialSource
  :: FilePath
  -> [FilePath]
  -> LaunchDisposition
  -> IO (Either CredentialError ResolvedCredentials)
resolveCredentialSource storePath legacyPaths disposition = case disposition of
  DirectCredentialFile explicitPath ->
    fmap (fmap (\fields -> ResolvedCredentials fields (OriginExplicitFile explicitPath)))
      (readLegacyCredentials explicitPath)
  DirectProfile rawProfileId -> resolveProfile (T.pack rawProfileId)
  DirectLastUsed -> do
    loaded <- loadRequiredStore
    case loaded of
      Left err -> pure (Left err)
      Right store -> case lpsLastUsed store of
        Nothing -> pure (Left CredentialNoLastUsed)
        Just LastUsedLegacy -> resolveLegacy
        Just (LastUsedProfile profileId) -> case find ((== profileId) . lpId) (lpsProfiles store) of
          Nothing -> pure (Left (CredentialStaleLastUsed profileId))
          Just profile -> resolvedProfile profile
  DirectLegacy -> resolveLegacy
  _ -> pure (Left CredentialDispositionHasNoSource)
  where
    loadRequiredStore = do
      exists <- doesFileExist storePath
      if not exists
        then pure (Left (CredentialStoreMissing storePath))
        else fmap (either (Left . CredentialStoreError) Right) (loadProfileStore storePath)
    resolveProfile profileId
      | not (validateProfileId profileId) = pure (Left CredentialInvalidProfileSelector)
      | otherwise = do
          loaded <- loadRequiredStore
          let found = do
                store <- loaded
                maybe (Left (CredentialUnknownProfile profileId)) Right
                  (find ((== profileId) . lpId) (lpsProfiles store))
          case found of
            Left err -> pure (Left err)
            Right profile -> resolvedProfile profile
    -- The one place a saved password is opened: only for the profile that is
    -- about to log in.
    resolvedProfile profile = do
      opened <- openSecret FieldPassword (lpPassword profile)
      case opened of
        Left code -> do
          logUnsealFailure (lpId profile) "password" code
          pure (Left (CredentialSecretUnreadable (lpId profile)))
        Right password -> pure (Right (ResolvedCredentials
          (CredentialFields
            (T.unpack (lpFirst profile))
            (T.unpack (lpLast profile))
            (T.unpack password))
          (OriginProfile (lpId profile))))
    resolveLegacy = readLegacyCredentialsSearch legacyPaths


recordSuccessfulOrigin
  :: FilePath
  -> CredentialOrigin
  -> IO (Either StoreError ())
recordSuccessfulOrigin storePath origin = case origin of
  OriginExplicitFile _ -> pure (Right ())
  OriginLegacy _ -> update (Just LastUsedLegacy)
  OriginProfile profileId -> update (Just (LastUsedProfile profileId))
  where
    update lastUsed = do
      loaded <- loadProfileStore storePath
      case loaded of
        Left err -> pure (Left err)
        Right store -> case lastUsed of
          Just (LastUsedProfile profileId)
            | all ((/= profileId) . lpId) (lpsProfiles store) ->
                pure (Left StoreInvalidProfileId)
          _ -> writeProfileStore storePath store { lpsLastUsed = lastUsed }

-- | Retire the one-click fast path for a source whose secret was just refused.
-- Without this the chooser would offer "Log in as ..." again on the very next
-- frame and hand the same rejected password straight back to the grid.  Only
-- the rejected source is retired; the account itself is kept, because the
-- person still wants it -- they want it with a different password.
clearLastUsedOrigin
  :: FilePath
  -> CredentialOrigin
  -> IO (Either StoreError ())
clearLastUsedOrigin storePath origin = do
  loaded <- loadProfileStore storePath
  case loaded of
    Left err -> pure (Left err)
    Right store
      | rejectedIsFastPath (lpsLastUsed store) ->
          writeProfileStore storePath store { lpsLastUsed = Nothing }
      | otherwise -> pure (Right ())
  where
    rejectedIsFastPath (Just (LastUsedProfile profileId)) = case origin of
      OriginProfile rejected -> rejected == profileId
      _ -> False
    rejectedIsFastPath (Just LastUsedLegacy) = case origin of
      OriginLegacy _ -> True
      _ -> False
    rejectedIsFastPath Nothing = False

-- | Which saved source a refused login came from, as the chooser needs to know
-- it: enough to reopen the right editor, never enough to reconstruct a secret.
data RejectedLoginSource
  = RejectedProfile !Text
  | RejectedLegacy
  | RejectedOtherSource
  deriving (Eq, Show)

-- | A refusal, as handed from the viewer process back to the waiting chooser.
-- The message is the viewer's user-facing rendering of the protocol failure.
-- With 'lfnConsent' set, the grid wants the person to agree to something
-- first, and 'lfnMessage' is the grid's full text for them to read.
data LoginFailureNote = LoginFailureNote
  { lfnSource :: !RejectedLoginSource
  , lfnMessage :: !Text
  , lfnConsent :: !(Maybe LoginConsent)
  , lfnMfa :: !Bool
    -- ^ The grid wants this account's two-step sign-in code: the chooser
    -- opens its "Sign-in code" screen.  'lfnMessage' is the grid's text.
  } deriving (Eq, Show)

renderRejectedSelector :: RejectedLoginSource -> Text
renderRejectedSelector source = case source of
  RejectedProfile profileId -> "profile:" <> profileId
  RejectedLegacy -> "legacy"
  RejectedOtherSource -> "other"

consentMarker :: LoginConsent -> Text
consentMarker ConsentTermsOfService = "consent:tos"
consentMarker ConsentCriticalMessage = "consent:critical"

mfaMarker :: Text
mfaMarker = "mfa"

-- | Leave the refusal where the waiting chooser will find it.  Two lines: a
-- non-secret source selector, then the single-line human message.  A failure
-- to write is silent on purpose -- the chooser still reopens, it just shows the
-- generic banner instead of the grid's own words.
writeLoginFailureNote :: FilePath -> RejectedLoginSource -> Text -> IO ()
writeLoginFailureNote path source message =
  writeNoteLines path [renderRejectedSelector source, oneLine]
  where
    -- One line, always: the note shape is what the chooser parses back.
    oneLine = T.unwords (T.words message)

-- | A refusal only the person can clear: selector, consent marker, then the
-- grid's text with its line breaks kept, since it is shown for reading.
writeLoginConsentNote :: FilePath -> RejectedLoginSource -> LoginConsent -> Text -> IO ()
writeLoginConsentNote path source consent message =
  writeNoteLines path
    (renderRejectedSelector source : consentMarker consent
      : T.lines (T.replace "\r" "" message))

-- | The grid asked for a two-step sign-in code: selector, the @mfa@ marker,
-- then the grid's text on one line.  The code itself never comes near a note.
writeLoginMfaNote :: FilePath -> RejectedLoginSource -> Text -> IO ()
writeLoginMfaNote path source message =
  writeNoteLines path [renderRejectedSelector source, mfaMarker, T.unwords (T.words message)]

writeNoteLines :: FilePath -> [Text] -> IO ()
writeNoteLines path noteLines = do
  written <- try (do
    createDirectoryIfMissing True (takeDirectory path)
    BS.writeFile path (TE.encodeUtf8 (T.unlines noteLines)))
    :: IO (Either IOException ())
  either (const (pure ())) pure written

-- | Record one Agree click.  Best effort: a disk that refuses the append
-- does not undo what the person chose.
recordLoginConsent :: FilePath -> RejectedLoginSource -> LoginConsent -> IO ()
recordLoginConsent path source consent = do
  now <- getCurrentTime
  let line = T.pack (iso8601Show now) <> " agreed " <> consentMarker consent
        <> " source=" <> renderRejectedSelector source <> "\n"
  written <- try (do
    createDirectoryIfMissing True (takeDirectory path)
    BS.appendFile path (TE.encodeUtf8 line))
    :: IO (Either IOException ())
  either (const (pure ())) pure written

-- | Read the refusal and delete it in the same breath.  A note that outlived
-- its retry would accuse the next launch of a failure that never happened.
takeLoginFailureNote :: FilePath -> IO (Maybe LoginFailureNote)
takeLoginFailureNote path = do
  raw <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  removeQuietly path
  pure $ case raw of
    Left _ -> Nothing
    Right bytes -> case TE.decodeUtf8' bytes of
      Left _ -> Nothing
      Right text -> case T.lines text of
        [] -> Nothing
        (selectorLine:bodyLines) ->
          let selector = T.strip selectorLine
              source
                | Just profileId <- T.stripPrefix "profile:" selector
                , validateProfileId profileId = RejectedProfile profileId
                | selector == "legacy" = RejectedLegacy
                | otherwise = RejectedOtherSource
              consentOf line = lookup (T.strip line)
                [ (consentMarker consent, consent)
                | consent <- [minBound .. maxBound] ]
          in case bodyLines of
               (markerLine:textLines)
                 | Just consent <- consentOf markerLine ->
                     -- The grid's text may legitimately be empty; the
                     -- person still has to be asked.
                     Just (LoginFailureNote source
                       (T.strip (T.intercalate "\n" (map T.stripEnd textLines)))
                       (Just consent) False)
               -- The code screen opens even when the grid sent no words.
               (markerLine:textLines)
                 | T.strip markerLine == mfaMarker ->
                     Just (LoginFailureNote source
                       (T.strip (T.unwords (map T.strip textLines))) Nothing True)
               _ ->
                 let message = T.strip (T.unwords (map T.strip bodyLines))
                 in if T.null message then Nothing
                      else Just (LoginFailureNote source message Nothing False)

removeProfile :: Text -> LoginProfileStore -> LoginProfileStore
removeProfile profileId store = store
  { lpsProfiles = filter ((/= profileId) . lpId) (lpsProfiles store)
  , lpsLastUsed = case lpsLastUsed store of
      Just (LastUsedProfile current) | current == profileId -> Nothing
      other -> other
  }


-- Two-step sign-in ---------------------------------------------------------

-- | The chooser's one-shot hand-over of the typed code to the viewer it
-- spawns.  Not argv: argv is readable by any process of this user and lands
-- in launch logs.
loginMfaCodePath :: FilePath
loginMfaCodePath = "login_profiles" </> "mfa_code.txt"

-- | The account a handed-over code is for, as the chooser names the source it
-- retries ("profile:<id>" or "legacy").  None for a source the chooser cannot
-- retry: no file is written for it.
rejectedMfaCodeOwner :: RejectedLoginSource -> Maybe Text
rejectedMfaCodeOwner source = case source of
  RejectedOtherSource -> Nothing
  retried -> Just (renderRejectedSelector retried)

-- | The same name, as the viewer knows the source it logs in with.  None for
-- an explicit credentials file: the chooser never spawns one.
originMfaCodeOwner :: CredentialOrigin -> Maybe Text
originMfaCodeOwner origin = case origin of
  OriginProfile profileId -> rejectedMfaCodeOwner (RejectedProfile profileId)
  OriginLegacy _ -> rejectedMfaCodeOwner RejectedLegacy
  OriginExplicitFile _ -> Nothing

-- | Chooser side: the account the code is for, then the code, in a user-only
-- file beside the store.
writeMfaCodeFile :: FilePath -> Text -> MfaSecret -> IO (Either StoreError ())
writeMfaCodeFile path owner code =
  writeUserOnlyFile path (TE.encodeUtf8 (owner <> "\n" <> T.pack (mfaSecretString code)) <> "\n")

-- | Viewer side: read the code and delete the file in the same breath.  A
-- file older than 120 s (a viewer that died before reading it, say) is
-- deleted and ignored, and so is a code typed for another account (the
-- person moved on to it) or anything that is not a 6-digit code.
takeMfaCodeFile :: FilePath -> Text -> IO (Maybe MfaSecret)
takeMfaCodeFile path owner = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      written <- try (getModificationTime path) :: IO (Either IOException UTCTime)
      raw <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      removeQuietly path
      now <- getCurrentTime
      pure $ case (written, raw) of
        (Right stamp, Right bytes)
          | mfaCodeFresh now stamp
          , Right text <- TE.decodeUtf8' bytes
          , (fileOwner : typed : _) <- T.lines text
          , fileOwner == owner
          , Right code <- normaliseMfaCode typed -> Just code
        _ -> Nothing

-- | One profile's saved trusted value, if any.  Any store error reads as none:
-- the login then simply asks for a code.
profileMfaTrusted :: FilePath -> Text -> IO (Maybe Text)
profileMfaTrusted storePath profileId = do
  loaded <- loadProfileStore storePath
  case loaded of
    Right store -> storedMfaTrusted profileId store
    Left _ -> pure Nothing

-- | The profile's trusted value, opened.  One this user cannot open reads as
-- none (and stays on disk untouched): the login then asks for a code once.
storedMfaTrusted :: Text -> LoginProfileStore -> IO (Maybe Text)
storedMfaTrusted profileId store =
  case find ((== profileId) . lpId) (lpsProfiles store) >>= lpMfaTrusted of
    Nothing -> pure Nothing
    Just secret -> do
      opened <- openSecret FieldMfaTrusted secret
      case opened of
        Right value -> pure (Just value)
        Left code -> do
          logUnsealFailure profileId "mfa_trusted" code
          pure Nothing

-- | Set or clear one profile's trusted value; 'Nothing' when it is gone.
withProfileMfaTrusted :: Text -> Maybe StoredSecret -> LoginProfileStore -> Maybe LoginProfileStore
withProfileMfaTrusted profileId trusted store
  | any ((== profileId) . lpId) (lpsProfiles store) = Just store
      { lpsProfiles = map
          (\profile -> if lpId profile == profileId
                         then profile { lpMfaTrusted = trusted } else profile)
          (lpsProfiles store) }
  | otherwise = Nothing

-- | After a success whose reply carried a trusted value: keep it on the
-- profile that logged in.  Unchanged value = no rewrite.
setProfileMfaTrusted :: FilePath -> Text -> MfaSecret -> IO (Either StoreError ())
setProfileMfaTrusted storePath profileId trusted = do
  loaded <- loadProfileStore storePath
  case loaded of
    Left err -> pure (Left err)
    Right store -> do
      let newValue = T.pack (mfaSecretString trusted)
      -- Compare opened values: the stored one is sealed, the new one is not.
      current <- storedMfaTrusted profileId store
      case withProfileMfaTrusted profileId (Just (SecretClear newValue)) store of
        Nothing -> pure (Left StoreInvalidProfileId)
        Just updated
          | current == Just newValue -> pure (Right ())
          | otherwise -> writeProfileStore storePath updated


-- Duplicate-key scanner ----------------------------------------------------

data DuplicateCheckError = DuplicateKey | InvalidJSONShape

duplicateKeyCheck :: BS.ByteString -> Either DuplicateCheckError ()
duplicateKeyCheck bytes = case TE.decodeUtf8' bytes of
  Left _ -> Left InvalidJSONShape
  Right text -> do
    rest <- parseValue (T.unpack text)
    unless (null (dropWhile isSpace rest)) (Left InvalidJSONShape)

parseValue :: String -> Either DuplicateCheckError String
parseValue source = case dropWhile isSpace source of
  ('{':rest) -> parseObject Set.empty rest
  ('[':rest) -> parseArray rest
  ('"':_) -> snd <$> parseJsonString (dropWhile isSpace source)
  rest@('t':_) -> consumeLiteral "true" rest
  rest@('f':_) -> consumeLiteral "false" rest
  rest@('n':_) -> consumeLiteral "null" rest
  rest@(character:_)
    | character == '-' || isDigit character -> parseNumber rest
  _ -> Left InvalidJSONShape

parseObject :: Set.Set Text -> String -> Either DuplicateCheckError String
parseObject seen source = case dropWhile isSpace source of
  ('}':rest) -> Right rest
  rest@('"':_) -> do
    (key, afterKey) <- parseJsonString rest
    when (Set.member key seen) (Left DuplicateKey)
    afterColon <- case dropWhile isSpace afterKey of
      ':':remaining -> Right remaining
      _ -> Left InvalidJSONShape
    afterValue <- parseValue afterColon
    case dropWhile isSpace afterValue of
      ',':remaining -> parseObject (Set.insert key seen) remaining
      '}':remaining -> Right remaining
      _ -> Left InvalidJSONShape
  _ -> Left InvalidJSONShape

parseArray :: String -> Either DuplicateCheckError String
parseArray source = case dropWhile isSpace source of
  ']':rest -> Right rest
  rest -> do
    afterValue <- parseValue rest
    case dropWhile isSpace afterValue of
      ',':remaining -> parseArray remaining
      ']':remaining -> Right remaining
      _ -> Left InvalidJSONShape

parseJsonString :: String -> Either DuplicateCheckError (Text, String)
parseJsonString source = do
  (literal, rest) <- scan source
  case Aeson.eitherDecodeStrict' (TE.encodeUtf8 (T.pack literal)) of
    Left _ -> Left InvalidJSONShape
    Right value -> Right (value, rest)
  where
    scan ('"':remaining) = go ['"'] remaining
    scan _ = Left InvalidJSONShape
    go _ [] = Left InvalidJSONShape
    go reversed ('"':rest) = Right (reverse ('"':reversed), rest)
    go reversed ('\\':escaped:rest) = go (escaped:'\\':reversed) rest
    go _ ('\\':[]) = Left InvalidJSONShape
    go reversed (character:rest)
      | fromEnum character < 0x20 = Left InvalidJSONShape
      | otherwise = go (character:reversed) rest

consumeLiteral :: String -> String -> Either DuplicateCheckError String
consumeLiteral literal source
  | take (length literal) source == literal = Right (drop (length literal) source)
  | otherwise = Left InvalidJSONShape

parseNumber :: String -> Either DuplicateCheckError String
parseNumber source =
  let (token, rest) = span (`elem` ("-+0123456789.eE" :: String)) source
  in case Aeson.eitherDecodeStrict' (TE.encodeUtf8 (T.pack token)) :: Either String Aeson.Value of
       Left _ -> Left InvalidJSONShape
       Right _ -> Right rest
