{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Strict, non-secret configuration for Ellie's production providers.
--
-- Two file shapes are accepted.  The historical single-provider file is one
-- JSON object carrying a @provider@ key.  The multi-provider file names the
-- provider that is live and carries every configured provider beside it:
--
-- > { "active": "anthropic", "providers": { "codex": {...}, "anthropic": {...} } }
--
-- [ELLIE-USER] 2026-11-19 (lane-DEVTOOLS, P1 option A, Envy ruling): the viewer never writes this file.
-- It is a shipped file the installer always replaces. The friend's choice lives beside it in
-- @ellie-user.json@, which holds only @{"active": "<name>"}@; the roster's own @active@ is the
-- shipped default. 'loadEllieProviderChoice' merges the two, 'setActiveProviderChoice' writes
-- only the user file.
module Viewer.Ellie.Config
  ( EllieProviderKind(..)
  , EllieProviderConfig(..)
  , EllieProviderFile(..)
  , ellieCredentialEnv
  , providerKindName
  , providerKindLabel
  , providerCredentialFile
  , signInStamp
  , noteSignInRefused
  , clearSignInRefused
  , signInRefused
  , removeSignIn
  , providerAuthWithoutProbe
  , providerKindClosed
  , loadEllieProviderConfig
  , loadEllieProviderFile
  , ellieUserFileName
  , ellieUserFileFor
  , parseUserChoice
  , loadEllieProviderChoice
  , loadEllieChosenConfig
  , activeProviderConfig
  , setActiveProviderChoice
  , builtInProviders
  , ellieNoticeForConfig
  , ellieProviderOnThisPC
  , ellieSettingsFileLine
  , ellieIsSettingsFileLine
  , ellieBuiltInNow
  , ellieNoticeFileFor
  , loadEllieNoticeOk
  , saveEllieNoticeOk
  , renderPrettyJSON
  , validateProviderToken
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Control.Monad (foldM, void, when)
import Data.Aeson
  ( FromJSON(..), Value(..), eitherDecodeStrict', object, withObject, (.:), (.=) )
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAsciiLower, isDigit, toLower)
import Data.List (isPrefixOf, sort, sortOn)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.URI (URI(..), URIAuth(..), parseURI)
import System.Directory (doesFileExist, getModificationTime, makeAbsolute, removeFile)
import System.Environment (lookupEnv)
import System.FilePath (isRelative, normalise, splitDirectories, takeDirectory, (</>))

import Viewer.Ellie.Notice (EllieNotice(..))
import qualified Viewer.DevRoot as DevRoot   -- [NAME-SCRUB] per-user folder names
import Viewer.Ellie.Types (EllieAuthState(..), EllieClosedWhy(..), ProviderError(..))
import Viewer.SmallFileWriter (swReadBytes, swReplaceBytesVia)


-- | Every provider Ellie can be pointed at.  The three OAuth kinds all drive a
-- vendor CLI through the tracked stdio bridge and never see an API key.
data EllieProviderKind
  = OpenAIResponses
  | CodexOAuth
  | AnthropicOAuth
  | GoogleOAuth
  deriving (Eq, Ord, Show)

data EllieProviderConfig
  = EllieProviderConfig
      { epcProvider :: !EllieProviderKind
      , epcEndpoint :: !Text
      , epcModel :: !Text
      , epcCredentialEnv :: !Text
      , epcResponseTimeoutMs :: !Int
      , epcMaxResponseBytes :: !Int
      , epcMaxOutputTokens :: !Int
      }
  | EllieCliOAuthConfig
      { epcProvider :: !EllieProviderKind
      , epcModel :: !Text
      , epcNodeExecutable :: !FilePath
      , epcCliExecutable :: !FilePath
      , epcBridgeScript :: !FilePath
      , epcAuthHome :: !FilePath
      , epcSandboxRoot :: !FilePath
      , epcResponseTimeoutMs :: !Int
      , epcMaxResponseBytes :: !Int
      }
  deriving (Eq, Show)

-- | A whole provider file: which provider is live, and every provider it
-- offers.  @epfRaw@ is the file's own JSON exactly as parsed, before machine
-- path expansion. Nothing writes it back (the friend's choice goes to
-- @ellie-user.json@, see 'setActiveProviderChoice').
data EllieProviderFile = EllieProviderFile
  { epfActive :: !Text
  , epfProviders :: ![(Text, EllieProviderConfig)]
  , epfMultiProvider :: !Bool
  , epfRaw :: !Value
  , epfBuiltIn :: !Bool   -- ^ no file: 'builtInProviders', because the file cannot be read
  } deriving (Eq, Show)

ellieCredentialEnv :: Text
ellieCredentialEnv = "OPENGIRL_ELLIE_PROVIDER_TOKEN"

-- | The @provider@ discriminator exactly as it appears in the config file.
providerKindName :: EllieProviderKind -> Text
providerKindName kind = case kind of
  OpenAIResponses -> "openai_responses"
  CodexOAuth -> "codex_oauth"
  AnthropicOAuth -> "anthropic_oauth"
  GoogleOAuth -> "google_oauth"

-- | [ELLIE-NAMES] The ONE name a person reads for this provider, on the login screen and in
-- Ellie's window (Envy 2026-12-21): the product they already know. The ids above, the keys in
-- the settings files, the folders and the .bat names stay as they are, so no sign-in and no
-- saved choice is lost (ellie-names-selftest).
providerKindLabel :: EllieProviderKind -> Text
providerKindLabel kind = case kind of
  OpenAIResponses -> "OpenAI (API key)"
  CodexOAuth -> "ChatGPT"
  AnthropicOAuth -> "Claude"
  GoogleOAuth -> "Google"

-- | Where each CLI keeps its browser-authorized session, relative to the
-- provider's private auth home.  Presence of this file is the only sign-in
-- signal the viewer ever uses: its contents are never opened.
providerCredentialFile :: EllieProviderKind -> FilePath
providerCredentialFile kind = case kind of
  OpenAIResponses -> ""
  CodexOAuth -> "auth.json"
  AnthropicOAuth -> ".credentials.json"
  GoogleOAuth -> ".gemini" </> "oauth_creds.json"

-- | A refused sign-in is remembered beside the sign-in file, in Ellie's own folder.
signInRefusedFile :: FilePath -> FilePath
signInRefusedFile credential = takeDirectory credential </> "opengirl-signin-refused.txt"

-- | The company refused this sign-in. Only the TIME of the sign-in file is kept, nothing from
-- inside it: a new sign-in or a renewal writes that file again, and the note stops counting by
-- itself. The login screen needs it: it asks nobody, and the file is there also when the sign-in
-- has ended. The time is the one from BEFORE the refused request: a sign-in that arrived
-- meanwhile was not the one refused. Not for the render thread (a file is written).
noteSignInRefused :: FilePath -> BS.ByteString -> IO ()
noteSignInRefused credential stamp = quietly (BS.writeFile (signInRefusedFile credential) stamp)

-- | When the sign-in file was written. Empty = no such file.
signInStamp :: FilePath -> IO BS.ByteString
signInStamp credential = do
  changed <- try (getModificationTime credential)
  pure (either (\failure -> const "" (failure :: IOException)) (TE.encodeUtf8 . T.pack . show) changed)

-- | The company answered with this sign-in, so it works.
clearSignInRefused :: FilePath -> IO ()
clearSignInRefused credential = quietly $ do
  there <- doesFileExist (signInRefusedFile credential)
  when there (removeFile (signInRefusedFile credential))

-- | Was this very sign-in file refused? No note, or a file written since then: no.
signInRefused :: FilePath -> IO Bool
signInRefused credential = do
  result <- try $ do
    there <- doesFileExist (signInRefusedFile credential)
    if not there then pure False else do
      noted <- BS.readFile (signInRefusedFile credential)
      stamp <- signInStamp credential
      pure (noted == stamp && not (BS.null stamp))
  pure (either (\failure -> const False (failure :: IOException)) id result)

-- | Take a browser sign-in back: its file goes, and the note that it was refused. Only inside
-- OpenGirl's own user folder: a list of the user's own may name the folder where the company's
-- program keeps the user's OWN sign-in, and that one is not Ellie's to delete.
removeSignIn :: EllieProviderConfig -> IO (Either Text ())
removeSignIn config = case config of
  EllieProviderConfig{} -> pure . Left $
    "There is no browser sign-in to remove for " <> enCompany (ellieNoticeForConfig config) <> "."
  EllieCliOAuthConfig{} -> do
    let home = epcAuthHome config
        credential = home </> providerCredentialFile (epcProvider config)
        folded = map (map toLower) . splitDirectories . normalise
    localAppData <- lookupEnv "LOCALAPPDATA"
    ours <- case localAppData of
      Just parent | not (null parent) -> do
        root <- DevRoot.userFolderIn parent
        pure (folded root `isPrefixOf` folded home && ".." `notElem` folded home)
      _ -> pure False
    there <- doesFileExist credential
    if not there then pure (Right ())
      else if not ours then pure . Left $
        "This sign-in is in a folder of your own (" <> T.pack home <> "), so OpenGirl leaves it there."
      else do
        gone <- try (removeFile credential) :: IO (Either IOException ())
        case gone of
          Left _ -> pure (Left "Windows did not let me remove the sign-in file. Close OpenGirl, start it again and try once more.")
          Right () -> Right () <$ clearSignInRefused credential

-- | A note that cannot be written or removed changes nothing but one word on the login screen.
quietly :: IO () -> IO ()
quietly action = void (try action :: IO (Either IOException ()))

-- | [ELLIE-AUTH r7] What a finished probe round publishes for a provider WITHOUT
-- running anything. @Nothing@ = this kind's bridge has an inference-free sign-in
-- probe (only the Claude bridge's @--auth-status@): run it. Codex and Gemini have a
-- browser sign-in and no such probe, so a finished round says 'EllieAuthUnverifiable'
-- for them (the header's "ready (sign-in not verified)"). r5 published
-- 'EllieAuthUnknown' there, which the header reads as "checking sign-in": it said so
-- for ever, with nothing checking (Envy READ 2026-12-06). 'EllieAuthUnknown' is left
-- for "no round has answered yet". The API-key provider has no browser sign-in and
-- nothing draws its auth state (the header and its row both stop at the empty setup
-- script first), so it keeps its old value.
providerAuthWithoutProbe :: EllieProviderKind -> Maybe EllieAuthState
providerAuthWithoutProbe kind = case kind of
  OpenAIResponses -> Just EllieAuthUnknown
  CodexOAuth -> Just EllieAuthUnverifiable
  AnthropicOAuth -> Just (EllieAuthClosed EllieClosedNotYet)
  GoogleOAuth -> Just (EllieAuthClosed EllieClosedEnded)

-- | [ELLIE-CLOSED] Why a provider is closed: its company ended the sign-in Ellie used, or we do
-- not offer it yet. To open Anthropic again, revert the commit that added 'EllieClosedNotYet'.
-- @Just@ = Ellie never signs in to it, never offers it and never sends it a request, also
-- when an older sign-in is still on this computer. The roster keeps the entry, so somebody
-- who had picked it reads why it stopped, and picks another one with a click.
providerKindClosed :: EllieProviderKind -> Maybe EllieClosedWhy
providerKindClosed kind = case kind of
  OpenAIResponses -> Nothing
  CodexOAuth -> Nothing
  AnthropicOAuth -> Just EllieClosedNotYet
  GoogleOAuth -> Just EllieClosedEnded

-- | The config-file key naming each provider's CLI. Kept per-kind so the file
-- stays self-describing instead of collapsing to an anonymous "executable".
cliExecutableKey :: EllieProviderKind -> Text
cliExecutableKey kind = case kind of
  OpenAIResponses -> ""
  CodexOAuth -> "codex_executable"
  AnthropicOAuth -> "claude_executable"
  GoogleOAuth -> "gemini_executable"

instance FromJSON EllieProviderConfig where
  parseJSON = withObject "EllieProviderConfig" $ \objectValue -> do
    providerText <- objectValue .: "provider"
    let actualKeys = sort (map Key.toText (KeyMap.keys objectValue))
        requireKeys expected =
          if actualKeys == sort expected
            then pure ()
            else fail "provider config keys do not match the strict provider schema"
        cliProvider kind = do
          requireKeys
            [ "provider", "model", "node_executable", cliExecutableKey kind
            , "bridge_script", "auth_home", "sandbox_root"
            , "response_timeout_ms", "max_response_bytes"
            ]
          EllieCliOAuthConfig kind
            <$> objectValue .: "model"
            <*> objectValue .: "node_executable"
            <*> objectValue .: Key.fromText (cliExecutableKey kind)
            <*> objectValue .: "bridge_script"
            <*> objectValue .: "auth_home"
            <*> objectValue .: "sandbox_root"
            <*> objectValue .: "response_timeout_ms"
            <*> objectValue .: "max_response_bytes"
    config <- case (providerText :: Text) of
      "openai_responses" -> do
        requireKeys
          [ "provider", "endpoint", "model", "credential_env"
          , "response_timeout_ms", "max_response_bytes", "max_output_tokens"
          ]
        EllieProviderConfig OpenAIResponses
          <$> objectValue .: "endpoint"
          <*> objectValue .: "model"
          <*> objectValue .: "credential_env"
          <*> objectValue .: "response_timeout_ms"
          <*> objectValue .: "max_response_bytes"
          <*> objectValue .: "max_output_tokens"
      "codex_oauth" -> cliProvider CodexOAuth
      "anthropic_oauth" -> cliProvider AnthropicOAuth
      "google_oauth" -> cliProvider GoogleOAuth
      _ -> fail "provider must be openai_responses, codex_oauth, anthropic_oauth, or google_oauth"
    case validateConfig config of
      Left reason -> fail (T.unpack reason)
      Right valid -> pure valid

-- | Load the file and return only the provider that is active in it.
loadEllieProviderConfig :: FilePath -> IO (Either ProviderError EllieProviderConfig)
loadEllieProviderConfig path = do
  fileResult <- loadEllieProviderFile path
  pure (fileResult >>= activeProviderConfig)

-- | Load either file shape. Every CLI provider in the file has its machine
-- paths expanded; an unexpandable path fails the whole file closed.
-- [SMALLFILE-WRITER] 2026-11-06 (ALPHA MUST R5): a write QUEUED on the small-file writer wins over the disk
-- ('swReadBytes'), so the rebuild and the menu refresh right after a switch see the new active provider.
loadEllieProviderFile :: FilePath -> IO (Either ProviderError EllieProviderFile)
loadEllieProviderFile path = do
  bytesResult <- swReadBytes path
  case bytesResult of
    Nothing -> pure . Left . ProviderUnavailable $
      "Ellie provider config is missing or unreadable"
    Just bytes -> case eitherDecodeStrict' bytes of
      Left _ -> pure . Left . ProviderUnavailable $
        ellieSettingsFileLine
      Right rawValue -> case parseProviderFile rawValue of
        Left reason -> pure (Left (ProviderUnavailable reason))
        Right providerFile -> resolveProviderFile path providerFile

-- | Strict structural parse of both accepted file shapes.
parseProviderFile :: Value -> Either Text EllieProviderFile
parseProviderFile rawValue = case rawValue of
  Object fileObject
    | KeyMap.member "provider" fileObject -> do
        config <- decodeConfigValue rawValue
        Right EllieProviderFile
          { epfActive = "default"
          , epfProviders = [("default", config)]
          , epfMultiProvider = False
          , epfRaw = rawValue
          , epfBuiltIn = False
          }
    | otherwise -> do
        let keys = sort (map Key.toText (KeyMap.keys fileObject))
        if keys /= ["active", "providers"]
          then Left "Ellie provider config keys do not match the strict provider-file schema"
          else do
            activeName <- case KeyMap.lookup "active" fileObject of
              Just (String value) -> Right value
              _ -> Left "Ellie provider config active must be a provider name"
            providerObject <- case KeyMap.lookup "providers" fileObject of
              Just (Object value) -> Right value
              _ -> Left "Ellie provider config providers must be an object"
            entries <- mapM decodeNamedProvider (KeyMap.toList providerObject)
            let ordered = sortOn fst entries
            if null ordered
              then Left "Ellie provider config defines no providers"
              else if not (validProviderName activeName)
                then Left "Ellie provider config active is not a valid provider name"
                else if activeName `notElem` map fst ordered
                  then Left "Ellie provider config active names a provider it does not define"
                  else Right EllieProviderFile
                    { epfActive = activeName
                    , epfProviders = ordered
                    , epfMultiProvider = True
                    , epfRaw = rawValue
                    , epfBuiltIn = False
                    }
  _ -> Left "Ellie provider config must be a JSON object"
  where
    decodeNamedProvider (key, value) = do
      let name = Key.toText key
      if not (validProviderName name)
        then Left "Ellie provider config contains an invalid provider name"
        else do
          config <- decodeConfigValue value
          Right (name, config)

-- | What to do about a settings file this version cannot use. A pick in her window does not
-- repair it (it writes ellie-user.json, never this file), and the installer keeps a file that is
-- already there, so it has to be deleted first (ellie-names-selftest SETTINGS).
ellieSettingsFileLine :: Text
ellieSettingsFileLine = settingsFileIs
  <> "damaged, or names a provider this version does not know. "
  <> "Delete that file, then install OpenGirl again to get a good one."

settingsFileIs :: Text
settingsFileIs = "Ellie's settings file (ellie-providers.json) is "

-- | Is this one of the lines about the settings file? A Refresh after the repair takes it away.
ellieIsSettingsFileLine :: Text -> Bool
ellieIsSettingsFileLine = T.isPrefixOf settingsFileIs

-- | Follows that line while she uses 'builtInProviders'.
ellieBuiltInNow :: Text
ellieBuiltInNow = " Until then she uses her built-in list."

-- | The shipped ellie-providers.json once more, for a PC where that file is missing or damaged:
-- Ellie works without it. ellie-names-selftest compares the two, so a change goes into both.
builtInProviders :: Value
builtInProviders = object
  [ "active" .= ("codex" :: Text)
  , "providers" .= object
      [ "anthropic" .= entry AnthropicOAuth "claude-opus-5-5" "claude" "Claude"
      , "codex" .= entry CodexOAuth "auto" "codex" "Codex"
      , "google" .= entry GoogleOAuth "gemini-2.5-pro" "gemini" "Gemini"
      ]
  ]
  where
    entry :: EllieProviderKind -> Text -> Text -> Text -> Value
    entry kind model program folder = object
      [ "provider" .= providerKindName kind
      , "model" .= model
      , "node_executable" .= ("node" :: Text)
      , Key.fromText (cliExecutableKey kind) .= program
      , "bridge_script" .= ("tools\\ellie_" <> program <> "_oauth_bridge.mjs")
      , "auth_home" .= ("%LOCALAPPDATA%\\OpenGirl\\Ellie" <> folder <> "Auth")
      , "sandbox_root" .= ("%LOCALAPPDATA%\\OpenGirl\\Ellie" <> folder <> "Sandbox")
      , "response_timeout_ms" .= (60000 :: Int)
      , "max_response_bytes" .= (262144 :: Int)
      ]

-- | The provider file, or the built-in list and the line that says so. Whoever wrote a list of
-- their own (their own server) and made a typing error gets the built-in one too, which sends to
-- OpenAI: while it is in use no earlier OK counts ('Viewer.Ellie.Providers.buildActiveEllieProvider').
loadEllieProviderFileOrBuiltIn
  :: FilePath -> IO (Either ProviderError (EllieProviderFile, Maybe Text))
loadEllieProviderFileOrBuiltIn path = do
  fileResult <- loadEllieProviderFile path
  case fileResult of
    Right file -> pure (Right (file, Nothing))
    Left _ -> do
      there <- doesFileExist path
      builtIn <- either (pure . Left . ProviderUnavailable) (resolveProviderFile path)
        (parseProviderFile builtInProviders)
      let line | there = ellieSettingsFileLine
               | otherwise = settingsFileIs <> "missing. Install OpenGirl again to put it back."
      pure (fmap (\file -> (file { epfBuiltIn = True }, Just line)) builtIn)

decodeConfigValue :: Value -> Either Text EllieProviderConfig
decodeConfigValue value = case Aeson.fromJSON value of
  Aeson.Error _ -> Left ellieSettingsFileLine
  Aeson.Success config -> Right config

-- | Provider names are file keys, chat-command arguments and widget labels, so
-- they stay to a small, unambiguous alphabet.
validProviderName :: Text -> Bool
validProviderName name =
  not (T.null name)
    && T.length name <= 32
    && T.all (\c -> isAsciiLower c || isDigit c || c == '_' || c == '-') name

validateConfig :: EllieProviderConfig -> Either Text EllieProviderConfig
validateConfig config
  | T.strip (epcModel config) == "" = Left "provider model is empty"
  | isPlaceholder (epcModel config) = Left "provider model is still a placeholder"
  | epcResponseTimeoutMs config < 1000 || epcResponseTimeoutMs config > 120000 =
      Left "response_timeout_ms must be within 1000..120000"
  | epcMaxResponseBytes config < 4096 || epcMaxResponseBytes config > 1048576 =
      Left "max_response_bytes must be within 4096..1048576"
  | otherwise = case config of
      EllieProviderConfig{}
        | epcMaxOutputTokens config < 64 || epcMaxOutputTokens config > 4096 ->
            Left "max_output_tokens must be within 64..4096"
        | epcCredentialEnv config /= ellieCredentialEnv ->
            Left "unsupported provider credential_env"
        | otherwise -> case validateEndpoint (epcEndpoint config) of
            Left reason -> Left reason
            Right () -> Right config
      EllieCliOAuthConfig{}
        | any (isPlaceholder . T.pack)
            [ epcNodeExecutable config, epcCliExecutable config
            , epcBridgeScript config, epcAuthHome config, epcSandboxRoot config
            ] -> Left "provider config still contains a placeholder"
        | otherwise -> Right config

resolveProviderFile
  :: FilePath -> EllieProviderFile -> IO (Either ProviderError EllieProviderFile)
resolveProviderFile configPath providerFile = do
  resolved <- mapM resolveNamed (epfProviders providerFile)
  pure $ case sequence resolved of
    Left err -> Left err
    Right entries -> Right providerFile { epfProviders = entries }
  where
    resolveNamed (name, config) = do
      result <- resolveMachineConfig configPath config
      pure (fmap ((,) name) result)

resolveMachineConfig
  :: FilePath -> EllieProviderConfig -> IO (Either ProviderError EllieProviderConfig)
resolveMachineConfig _ config@EllieProviderConfig{} = pure (Right config)
resolveMachineConfig configPath config@EllieCliOAuthConfig{} = do
  absoluteConfig <- makeAbsolute configPath
  resolved <- sequence
    [ expandMachinePath (epcBridgeScript config)
    , expandMachinePath (epcAuthHome config)
    , expandMachinePath (epcSandboxRoot config)
    ]
  pure $ case resolved of
    [Right bridge0, Right authHome, Right sandboxRoot] ->
      let bridge = if isRelative bridge0
            then normalise (takeDirectory absoluteConfig </> bridge0)
            else normalise bridge0
      in if any isRelative [authHome, sandboxRoot]
           then Left (ProviderUnavailable
             "auth_home and sandbox_root must be absolute")
           else Right config
              { epcBridgeScript = bridge
              , epcAuthHome = normalise authHome
              , epcSandboxRoot = normalise sandboxRoot
              }
    _ -> Left (ProviderUnavailable
      "Ellie's settings file names a folder OpenGirl cannot find. Nothing was sent.")

expandMachinePath :: FilePath -> IO (Either Text FilePath)
expandMachinePath rawPath0 = do
  rawPath <- userFolderPrefix rawPath0
  result <- foldM replaceOne (Right (T.pack rawPath))
    ["LOCALAPPDATA", "APPDATA", "TEMP"]
  pure $ do
    expanded <- result
    if "%" `T.isInfixOf` expanded
      then Left "unsupported environment placeholder in a provider path"
      else Right (T.unpack expanded)
  where
    replaceOne (Left err) _ = pure (Left err)
    replaceOne (Right current) name =
      let marker = "%" <> name <> "%"
      in if marker `T.isInfixOf` current
           then do
             value <- lookupEnv (T.unpack name)
             pure $ case value of
               Nothing -> Left (name <> " is unavailable")
               Just expanded -> Right (T.replace marker (T.pack expanded) current)
           else pure (Right current)

-- | [NAME-SCRUB 2026-12-16] A path under %LOCALAPPDATA%\OpenGirl goes to the pre-rename folder
-- when only that exists (Viewer.DevRoot.userFolderIn), so an existing user's Ellie sign-ins stay found.
userFolderPrefix :: FilePath -> IO FilePath
userFolderPrefix p = do
  let marker = "%localappdata%\\opengirl"
      (front, rest) = splitAt (length marker) p
      boundary = case rest of { [] -> True; (c:_) -> c == '\\' || c == '/' }
  la <- lookupEnv "LOCALAPPDATA"
  case la of
    Just root | not (null root), map toLower front == marker, boundary -> (++ rest) <$> DevRoot.userFolderIn root
    _ -> pure p

-- | [ELLIE-USER] The friend's own provider choice. It sits beside the roster
-- file, so the OPENGIRL_ELLIE_PROVIDER_CONFIG override keeps its choice next to
-- the roster it names.
ellieUserFileName :: FilePath
ellieUserFileName = "ellie-user.json"

ellieUserFileFor :: FilePath -> FilePath
ellieUserFileFor rosterPath = takeDirectory rosterPath </> ellieUserFileName

-- | Strict parse of the user file: one object, exactly one key @active@, whose
-- value is a valid provider name. Whether the roster defines it is checked by
-- the caller, which owns the roster.
parseUserChoice :: BS.ByteString -> Either Text Text
parseUserChoice bytes = case (eitherDecodeStrict' bytes :: Either String Value) of
  Left _ -> Left "is not valid JSON"
  Right (Object userObject)
    | map Key.toText (KeyMap.keys userObject) == ["active"]
    , Just (String name) <- KeyMap.lookup "active" userObject
    , validProviderName name -> Right name
  Right _ -> Left "does not hold exactly one valid \"active\" provider name"

-- | Load the shipped roster, then take @active@ from the user file when the
-- roster still defines that provider. Missing or unreadable user file: the
-- roster's own @active@, no notice. Malformed user file, or one naming a
-- provider the roster no longer offers: the roster's own @active@ plus a
-- notice for the menu. A single-provider roster ignores the user file.
-- "The roster's own @active@" is what 'openDefault' makes of it.
-- A roster that cannot be read: the built-in list, and the notice says that and nothing else.
loadEllieProviderChoice :: FilePath -> FilePath
                        -> IO (Either ProviderError (EllieProviderFile, Maybe Text))
loadEllieProviderChoice rosterPath userPath = do
  rosterResult <- loadEllieProviderFileOrBuiltIn rosterPath
  case rosterResult of
    Left err -> pure (Left err)
    Right (shipped, fileNotice)
      | not (epfMultiProvider shipped) -> pure (Right (shipped, fileNotice))
      | otherwise -> do
          -- read-through: a switch still queued on the small-file writer wins over the disk
          userBytes <- swReadBytes userPath
          let roster = openDefault shipped
              fallback = epfActive roster
              -- [ELLIE-NAMES] the name the person reads, not the file's key
              fallbackName = maybe fallback (providerKindLabel . epcProvider)
                               (lookup fallback (epfProviders roster))
          pure . Right . fmap (fileNotice <|>) $ case userBytes of
            Nothing -> (roster, Nothing)
            Just bytes -> case parseUserChoice bytes of
              Left reason ->
                (roster, Just ("Ellie's saved provider choice (" <> T.pack ellieUserFileName <> ") "
                                 <> reason <> "; using " <> fallbackName <> "."))
              Right name
                | name `elem` map fst (epfProviders roster) -> (roster { epfActive = name }, Nothing)
                | otherwise ->
                    (roster, Just ("Ellie's saved provider " <> name
                                     <> " is no longer offered; using " <> fallbackName <> "."))

-- | [ELLIE-DEFAULT] Who Ellie starts with while nobody has picked one: the roster's own default,
-- or, when that one is closed, the first open provider of the roster. The installer keeps an
-- ellie-providers.json that is already there, so whoever updates from 0.7.0 - 0.7.3 still has the
-- old one, whose default is Claude. Nothing is written: if Claude opens one day, the roster's own
-- default counts again. A saved choice stays as it is, also a closed one ('ellieNothingUsableLine').
openDefault :: EllieProviderFile -> EllieProviderFile
openDefault file
  | maybe False closed (lookup (epfActive file) (epfProviders file))
  , name : _ <- [n | (n, config) <- epfProviders file, not (closed config)] = file { epfActive = name }
  | otherwise = file
  where
    closed config = providerKindClosed (epcProvider config) /= Nothing

-- | The provider Ellie should run: the roster merged with the user file.
loadEllieChosenConfig :: FilePath -> FilePath -> IO (Either ProviderError EllieProviderConfig)
loadEllieChosenConfig rosterPath userPath = do
  choiceResult <- loadEllieProviderChoice rosterPath userPath
  pure (choiceResult >>= activeProviderConfig . fst)

activeProviderConfig :: EllieProviderFile -> Either ProviderError EllieProviderConfig
activeProviderConfig providerFile =
  case lookup (epfActive providerFile) (epfProviders providerFile) of
    Just config -> Right config
    Nothing -> Left (ProviderUnavailable
      "Ellie provider config names an active provider it does not define")

-- | Persist a new active provider into the USER file only; the roster is never
-- written. Single-provider rosters are refused because they have nothing to
-- switch to, and a name the roster does not define is refused.
setActiveProviderChoice :: FilePath -> FilePath -> Text -> IO (Either ProviderError ())
setActiveProviderChoice rosterPath userPath name = do
  rosterResult <- loadEllieProviderFileOrBuiltIn rosterPath
  case rosterResult of
    Left err -> pure (Left err)
    Right (roster, _)
      | not (epfMultiProvider roster) -> pure . Left . ProviderUnavailable $
          "this Ellie provider config holds a single provider; nothing to switch to"
      -- a row of the user's own list, drawn before that file was damaged
      | epfBuiltIn roster, name `notElem` map fst (epfProviders roster) ->
          pure (Left (ProviderUnavailable ellieSettingsFileLine))
      | name `notElem` map fst (epfProviders roster) -> pure . Left . ProviderUnavailable $
          "Ellie provider config does not define a provider by that name"
      | otherwise -> do
          let temporary = userPath ++ ".switching"
          -- Write beside the user file and rename over it, so a crash mid-switch
          -- never leaves half a file.
          -- [SMALLFILE-WRITER] 2026-11-06 (ALPHA MUST R5): the switch runs on hs-render (a menu click or
          -- /ellie use), so the temp write + rename are QUEUED ('swReplaceBytesVia', the same two steps on
          -- the writer thread). A failure there is printed and counted by the writer ([SFW] WRITE FAILED),
          -- no longer returned here; in-session readers see the queued file meanwhile (read-through).
          writeResult <- try (swReplaceBytesVia userPath temporary
                                (renderPrettyJSON (object ["active" .= name])))
          pure $ case writeResult of
            Left (_ :: IOException) -> Left (ProviderUnavailable
              "Ellie provider choice could not be written")
            Right () -> Right ()

-- | The notice for this provider: who gets the question and whose plan or key pays.
ellieNoticeForConfig :: EllieProviderConfig -> EllieNotice
ellieNoticeForConfig config = case epcProvider config of
  CodexOAuth -> EllieNotice way "OpenAI" "ChatGPT (OpenAI)" "It uses your own ChatGPT plan. OpenAI's terms apply."
    -- read off the requests of the real 0.122 to 0.180, 2026-12-23; before 0.145 the path goes along
    ("OpenAI's command-line tool also sends OpenAI some details of its own: your Windows version and language, your time "
      <> "zone, a number for this installation of the tool and, depending on its version, the path of my working folder, "
      <> "which contains your Windows user name.")
  AnthropicOAuth -> EllieNotice way "Anthropic" "Claude (Anthropic)" "It uses your own Claude plan. Anthropic's terms apply." ""
  GoogleOAuth -> EllieNotice way "Google" "Google" "It uses your own Google account. Google's terms apply." ""
  OpenAIResponses
    | host == "api.openai.com" ->
        EllieNotice (way <> " " <> host) "OpenAI" "a model run by OpenAI" (paidBy "OpenAI") ""
    | loopbackHost (T.unpack host) ->
        EllieNotice (way <> " " <> host) "the AI program on this PC" "an AI program on this PC"
          "It uses the API key you gave OpenGirl." ""
    | otherwise -> EllieNotice (way <> " " <> host) host ("a model run by " <> host) (paidBy host) ""
  where
    way = providerKindName (epcProvider config)
    paidBy who = who <> " charges it to your own API key. " <> who <> "'s terms apply."
    host = case config of
      EllieProviderConfig{} -> T.toLower . T.pack $
        maybe "" uriRegName (parseURI (T.unpack (epcEndpoint config)) >>= uriAuthority)
      EllieCliOAuthConfig{} -> ""

-- | Which notices the user pressed OK on, beside the user file. A file of its own: an older
-- viewer refuses an @ellie-user.json@ that holds a second key.
ellieNoticeFileFor :: FilePath -> FilePath
ellieNoticeFileFor rosterPath = takeDirectory rosterPath </> "ellie-notice.json"

-- | @{"ok": ["codex_oauth v1"]}@. A missing or garbled file reads as "none": the notice is
-- shown again.
loadEllieNoticeOk :: FilePath -> IO (Set.Set Text)
loadEllieNoticeOk path = do
  bytes <- swReadBytes path
  pure $ case bytes >>= either (const Nothing) Just . eitherDecodeStrict' of
    Just (Object saved) | Just (Array keys) <- KeyMap.lookup "ok" saved ->
      Set.fromList [ key | String key <- foldr (:) [] keys ]
    _ -> Set.empty

-- | Queued on the small-file writer, which reports a failed write; then the OK lasts for
-- this session only.
saveEllieNoticeOk :: FilePath -> Set.Set Text -> IO ()
saveEllieNoticeOk path keys = do
  _ <- try (swReplaceBytesVia path (path ++ ".saving")
              (renderPrettyJSON (object ["ok" .= Set.toList keys]))) :: IO (Either IOException ())
  pure ()

-- | Deterministic two-space JSON so the config stays hand-editable after the
-- viewer rewrites it. Keys are sorted; scalars are encoded by aeson so every
-- escape stays correct.
renderPrettyJSON :: Value -> BL.ByteString
renderPrettyJSON value = BL.fromStrict (TE.encodeUtf8 (go 0 value <> "\n"))
  where
    indent depth = T.replicate depth "  "
    go depth (Object objectValue) =
      let entries = sortOn fst (map (\(k, v) -> (Key.toText k, v)) (KeyMap.toList objectValue))
      in if null entries
           then "{}"
           else "{\n"
             <> T.intercalate ",\n"
                  [ indent (depth + 1) <> scalar (String k) <> ": " <> go (depth + 1) v
                  | (k, v) <- entries ]
             <> "\n" <> indent depth <> "}"
    go depth (Array items) =
      let elements = foldr (:) [] items
      in if null elements
           then "[]"
           else "[\n"
             <> T.intercalate ",\n" [indent (depth + 1) <> go (depth + 1) e | e <- elements]
             <> "\n" <> indent depth <> "]"
    go _ scalarValue = scalar scalarValue
    scalar = TE.decodeUtf8 . BL.toStrict . Aeson.encode

validateEndpoint :: Text -> Either Text ()
validateEndpoint endpoint = case parseURI (T.unpack endpoint) of
  Nothing -> Left "provider endpoint is not an absolute URI"
  Just uri -> case uriAuthority uri of
    Nothing -> Left "provider endpoint has no authority"
    Just authority
      | not (null (uriUserInfo authority)) -> Left "provider endpoint contains userinfo"
      | not (null (uriQuery uri)) || not (null (uriFragment uri)) ->
          Left "provider endpoint may not contain query or fragment"
      | loopbackHost (uriRegName authority) && uriScheme uri `elem` ["http:", "https:"] ->
          Right ()
      | uriScheme uri == "https:" -> Right ()
      | otherwise -> Left "non-loopback provider endpoint must use HTTPS"

-- | The user's own list sends to a program on this PC, so the internet has no part in it.
ellieProviderOnThisPC :: EllieProviderConfig -> Bool
ellieProviderOnThisPC config = case config of
  EllieProviderConfig{} -> maybe False (loopbackHost . uriRegName)
    (parseURI (T.unpack (epcEndpoint config)) >>= uriAuthority)
  EllieCliOAuthConfig{} -> False

loopbackHost :: String -> Bool
loopbackHost rawHost = map asciiLower rawHost `elem`
  ["localhost", "127.0.0.1", "[::1]", "::1"]
  where
    asciiLower c | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
                 | otherwise = c

validateProviderToken :: Text -> Either ProviderError Text
validateProviderToken rawToken
  | T.strip rawToken == "" = Left (ProviderUnavailable
      "Ellie has no API key: OPENGIRL_ELLIE_PROVIDER_TOKEN is empty. Nothing was sent.")
  | isPlaceholder rawToken = Left (ProviderUnavailable
      "Ellie has no API key: OPENGIRL_ELLIE_PROVIDER_TOKEN still holds the example text. Nothing was sent.")
  | otherwise = Right rawToken

isPlaceholder :: Text -> Bool
isPlaceholder value =
  let folded = T.toCaseFold (T.strip value)
  in any (`T.isInfixOf` folded) ["token_here", "replace_with", "placeholder"]
