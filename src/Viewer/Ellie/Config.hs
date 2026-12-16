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
  , providerCredentialFile
  , providerAuthWithoutProbe
  , loadEllieProviderConfig
  , loadEllieProviderFile
  , ellieUserFileName
  , ellieUserFileFor
  , parseUserChoice
  , loadEllieProviderChoice
  , loadEllieChosenConfig
  , setActiveProviderChoice
  , renderPrettyJSON
  , validateProviderToken
  ) where

import Control.Exception (IOException, try)
import Control.Monad (foldM)
import Data.Aeson
  ( FromJSON(..), Value(..), eitherDecodeStrict', object, withObject, (.:), (.=) )
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAsciiLower, isDigit, toLower)
import Data.List (sort, sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.URI (URI(..), URIAuth(..), parseURI)
import System.Directory (makeAbsolute)
import System.Environment (lookupEnv)
import System.FilePath (isRelative, normalise, takeDirectory, (</>))

import qualified Viewer.DevRoot as DevRoot   -- [NAME-SCRUB] per-user folder names
import Viewer.Ellie.Types (EllieAuthState(..), ProviderError(..))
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

-- | Where each CLI keeps its browser-authorized session, relative to the
-- provider's private auth home.  Presence of this file is the only sign-in
-- signal the viewer ever uses: its contents are never opened.
providerCredentialFile :: EllieProviderKind -> FilePath
providerCredentialFile kind = case kind of
  OpenAIResponses -> ""
  CodexOAuth -> "auth.json"
  AnthropicOAuth -> ".credentials.json"
  GoogleOAuth -> ".gemini" </> "oauth_creds.json"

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
  AnthropicOAuth -> Nothing
  GoogleOAuth -> Just EllieAuthUnverifiable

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
  pure $ do
    providerFile <- fileResult
    case lookup (epfActive providerFile) (epfProviders providerFile) of
      Just config -> Right config
      Nothing -> Left (ProviderUnavailable
        "Ellie provider config names an active provider it does not define")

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
        "Ellie provider config is invalid; strict schema required"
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

decodeConfigValue :: Value -> Either Text EllieProviderConfig
decodeConfigValue value = case Aeson.fromJSON value of
  Aeson.Error _ -> Left "Ellie provider config is invalid; strict schema required"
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
            ] -> Left "OAuth provider config still contains a placeholder"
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
             "OAuth auth_home and sandbox_root must be absolute")
           else Right config
              { epcBridgeScript = bridge
              , epcAuthHome = normalise authHome
              , epcSandboxRoot = normalise sandboxRoot
              }
    _ -> Left (ProviderUnavailable
      "OAuth path expansion failed; zero provider attempts")

expandMachinePath :: FilePath -> IO (Either Text FilePath)
expandMachinePath rawPath0 = do
  rawPath <- userFolderPrefix rawPath0
  result <- foldM replaceOne (Right (T.pack rawPath))
    ["LOCALAPPDATA", "APPDATA", "TEMP"]
  pure $ do
    expanded <- result
    if "%" `T.isInfixOf` expanded
      then Left "unsupported environment placeholder in OAuth path"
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
loadEllieProviderChoice :: FilePath -> FilePath
                        -> IO (Either ProviderError (EllieProviderFile, Maybe Text))
loadEllieProviderChoice rosterPath userPath = do
  rosterResult <- loadEllieProviderFile rosterPath
  case rosterResult of
    Left err -> pure (Left err)
    Right roster
      | not (epfMultiProvider roster) -> pure (Right (roster, Nothing))
      | otherwise -> do
          -- read-through: a switch still queued on the small-file writer wins over the disk
          userBytes <- swReadBytes userPath
          let fallback = epfActive roster
          pure . Right $ case userBytes of
            Nothing -> (roster, Nothing)
            Just bytes -> case parseUserChoice bytes of
              Left reason ->
                (roster, Just ("Ellie's saved provider choice (" <> T.pack ellieUserFileName <> ") "
                                 <> reason <> "; using " <> fallback <> "."))
              Right name
                | name `elem` map fst (epfProviders roster) -> (roster { epfActive = name }, Nothing)
                | otherwise ->
                    (roster, Just ("Ellie's saved provider " <> name
                                     <> " is no longer offered; using " <> fallback <> "."))

-- | The provider Ellie should run: the roster merged with the user file.
loadEllieChosenConfig :: FilePath -> FilePath -> IO (Either ProviderError EllieProviderConfig)
loadEllieChosenConfig rosterPath userPath = do
  choiceResult <- loadEllieProviderChoice rosterPath userPath
  pure $ do
    (providerFile, _) <- choiceResult
    case lookup (epfActive providerFile) (epfProviders providerFile) of
      Just config -> Right config
      Nothing -> Left (ProviderUnavailable
        "Ellie provider config names an active provider it does not define")

-- | Persist a new active provider into the USER file only; the roster is never
-- written. Single-provider rosters are refused because they have nothing to
-- switch to, and a name the roster does not define is refused.
setActiveProviderChoice :: FilePath -> FilePath -> Text -> IO (Either ProviderError ())
setActiveProviderChoice rosterPath userPath name = do
  rosterResult <- loadEllieProviderFile rosterPath
  case rosterResult of
    Left err -> pure (Left err)
    Right roster
      | not (epfMultiProvider roster) -> pure . Left . ProviderUnavailable $
          "this Ellie provider config holds a single provider; nothing to switch to"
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

loopbackHost :: String -> Bool
loopbackHost rawHost = map asciiLower rawHost `elem`
  ["localhost", "127.0.0.1", "[::1]", "::1"]
  where
    asciiLower c | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
                 | otherwise = c

validateProviderToken :: Text -> Either ProviderError Text
validateProviderToken rawToken
  | T.strip rawToken == "" = Left (ProviderUnavailable
      "OPENGIRL_ELLIE_PROVIDER_TOKEN is empty; zero network attempts")
  | isPlaceholder rawToken = Left (ProviderUnavailable
      "OPENGIRL_ELLIE_PROVIDER_TOKEN is still a placeholder; zero network attempts")
  | otherwise = Right rawToken

isPlaceholder :: Text -> Bool
isPlaceholder value =
  let folded = T.toCaseFold (T.strip value)
  in any (`T.isInfixOf` folded) ["token_here", "replace_with", "placeholder"]
