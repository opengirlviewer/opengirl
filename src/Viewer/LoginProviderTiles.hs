{-# LANGUAGE OverloadedStrings #-}

-- | OAuth-provider cards owned independently from the login-screen frame.
-- Mission 46c may restyle or reposition the frame without absorbing provider
-- behavior or widget IDs into its lane.
module Viewer.LoginProviderTiles
  ( OAuthProviderId(..)
  , OAuthRuntimeStatus(..)
  , OAuthProviderState(..)
  , oauthProviderTiles
  , oauthProviderForWidgetId
  , oauthProviderSetupScript
  , oauthProviderWidgetIds
  , classifyOAuthRuntime
  , detectOAuthRuntimeStatus
  , detectOAuthProviderStates
  , oauthRuntimeReady
  , oauthProviderReady
  , renderOAuthProviderTiles
  ) where

import qualified Viewer.DevRoot as DevRoot   -- [NAME-SCRUB] per-user folder names
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import System.Directory (doesFileExist, findExecutable, getHomeDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

import Viewer.UITypes (UICmd(..))


-- | Every browser-authenticated provider Ellie can speak through. Each one is
-- a subscription sign-in; none of them stores an API key in the viewer.
data OAuthProviderId
  = ChatGPTOAuth
  | AnthropicOAuth
  | GoogleOAuth
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Render-time capability for a browser-authenticated Ellie provider.
-- Missing runtimes are represented in the declarative model so the tile can
-- fail visibly without creating a clickable no-op.
data OAuthRuntimeStatus
  = OAuthRuntimeReady
  | OAuthRuntimeMissing !Text
  deriving (Eq, Show)

-- | One provider's render-time truth: is its runtime installed, and has its
-- browser sign-in already happened. Sign-in is the presence of that CLI's own
-- credential file inside Ellie's private auth home; its contents are never
-- opened.
data OAuthProviderState = OAuthProviderState
  { opsProvider :: !OAuthProviderId
  , opsRuntime :: !OAuthRuntimeStatus
  , opsSignedIn :: !Bool
  } deriving (Eq, Show)

data OAuthProviderTile = OAuthProviderTile
  { optProvider :: !OAuthProviderId
  , optButtonId :: !Word32
  , optTitle :: !Text
  , optSubtitle :: !Text
  , optAction :: !Text
  }

oauthProviderTiles :: [OAuthProviderTile]
oauthProviderTiles =
  [ OAuthProviderTile
      { optProvider = ChatGPTOAuth
      , optButtonId = 60400
      , optTitle = "ChatGPT OAuth"
      , optSubtitle = "browser sign-in, no API key"
      , optAction = "Sign in / refresh"
      }
  , OAuthProviderTile
      { optProvider = AnthropicOAuth
      , optButtonId = 60401
      , optTitle = "Anthropic OAuth"
      , optSubtitle = "Claude subscription sign-in, no API key"
      , optAction = "Sign in / refresh"
      }
  , OAuthProviderTile
      { optProvider = GoogleOAuth
      , optButtonId = 60402
      , optTitle = "Google OAuth"
      , optSubtitle = "Gemini subscription sign-in, no API key"
      , optAction = "Sign in / refresh"
      }
  ]

oauthProviderWidgetIds :: [Word32]
oauthProviderWidgetIds = map optButtonId oauthProviderTiles

oauthProviderForWidgetId :: Word32 -> Maybe OAuthProviderId
oauthProviderForWidgetId widgetId = go oauthProviderTiles
  where
    go [] = Nothing
    go (tile : rest)
      | optButtonId tile == widgetId = Just (optProvider tile)
      | otherwise = go rest

oauthProviderSetupScript :: OAuthProviderId -> FilePath
oauthProviderSetupScript provider = case provider of
  ChatGPTOAuth -> "setup_ellie_oauth.bat"
  AnthropicOAuth -> "setup_ellie_claude.bat"
  GoogleOAuth -> "setup_ellie_gemini.bat"

-- | The CLI each provider drives, exactly as @where <name>@ would find it.
oauthProviderCli :: OAuthProviderId -> (String, Text)
oauthProviderCli provider = case provider of
  ChatGPTOAuth -> ("codex", "Codex CLI")
  AnthropicOAuth -> ("claude", "Claude Code CLI")
  GoogleOAuth -> ("gemini", "Gemini CLI")

classifyOAuthRuntime :: Maybe FilePath -> Maybe FilePath -> OAuthRuntimeStatus
classifyOAuthRuntime nodePath codexPath =
  classifyProviderRuntime ChatGPTOAuth nodePath codexPath

-- | Runtime classification for one provider. Node.js is required by every
-- bridge; the provider's own CLI is required by its bridge alone.
classifyProviderRuntime
  :: OAuthProviderId -> Maybe FilePath -> Maybe FilePath -> OAuthRuntimeStatus
classifyProviderRuntime provider nodePath cliPath =
  let (_, cliLabel) = oauthProviderCli provider
  in case (nodePath, cliPath) of
       (Just _, Just _) -> OAuthRuntimeReady
       (Nothing, Nothing) -> OAuthRuntimeMissing
         ("Ellie runtime not installed (Node.js and " <> cliLabel <> " required).")
       (Nothing, Just _) -> OAuthRuntimeMissing
         "Ellie runtime not installed (Node.js required)."
       (Just _, Nothing) -> OAuthRuntimeMissing
         ("Ellie runtime not installed (" <> cliLabel <> " required).")

-- | Legacy single-status probe, kept for callers that only ask about Codex.
detectOAuthRuntimeStatus :: IO OAuthRuntimeStatus
detectOAuthRuntimeStatus = do
  states <- detectOAuthProviderStates
  pure $ case [opsRuntime s | s <- states, opsProvider s == ChatGPTOAuth] of
    (status : _) -> status
    [] -> OAuthRuntimeMissing "Ellie runtime has not been probed."

-- | Probe every provider once, for the login screen's keyring block.
detectOAuthProviderStates :: IO [OAuthProviderState]
detectOAuthProviderStates = do
  nodePath <- findExecutable "node"
  mapM (detectOne nodePath) [minBound .. maxBound]
  where
    detectOne nodePath provider = do
      let (cliName, _) = oauthProviderCli provider
      cliPath <- findFirstExecutable [cliName, cliName ++ ".cmd"]
      credentialPath <- oauthCredentialPath provider
      signedIn <- maybe (pure False) doesFileExist credentialPath
      pure OAuthProviderState
        { opsProvider = provider
        , opsRuntime = classifyProviderRuntime provider nodePath cliPath
        , opsSignedIn = signedIn
        }

-- | Where each CLI keeps the session its browser sign-in produced, inside the
-- private auth home the viewer gives it. Presence is the only signal read.
oauthCredentialPath :: OAuthProviderId -> IO (Maybe FilePath)
oauthCredentialPath provider = do
  localAppData <- lookupEnv "LOCALAPPDATA"
  base <- case localAppData of
    Just path | not (null path) -> pure (Just path)
    _ -> do
      home <- lookupEnv "USERPROFILE"
      case home of
        Just path | not (null path) -> pure (Just path)
        _ -> Just <$> getHomeDirectory
  -- [NAME-SCRUB] the pre-rename folder when only that exists (Viewer.DevRoot.userFolderIn)
  traverse (\root -> (\dir -> dir </> authHome </> credentialFile) <$> DevRoot.userFolderIn root) base
  where
    (authHome, credentialFile) = case provider of
      ChatGPTOAuth -> ("EllieCodexAuth", "auth.json")
      AnthropicOAuth -> ("EllieClaudeAuth", ".credentials.json")
      GoogleOAuth -> ("EllieGeminiAuth", ".gemini" </> "oauth_creds.json")

-- | GHC's 'findExecutable' on Windows only resolves bare names to @.exe@, but
-- an npm-installed CLI is @<name>.cmd@ — the same tool @where <name>@ and the
-- setup scripts find. Probe the launcher-script names explicitly so the keyring
-- tile does not report a machine with a working CLI as missing.
findFirstExecutable :: [String] -> IO (Maybe FilePath)
findFirstExecutable [] = pure Nothing
findFirstExecutable (name : rest) = do
  found <- findExecutable name
  case found of
    Just path -> pure (Just path)
    Nothing -> findFirstExecutable rest

oauthRuntimeReady :: OAuthRuntimeStatus -> Bool
oauthRuntimeReady OAuthRuntimeReady = True
oauthRuntimeReady OAuthRuntimeMissing{} = False

-- | Whether this provider's Sign in button should be clickable at all.
oauthProviderReady :: [OAuthProviderState] -> OAuthProviderId -> Bool
oauthProviderReady states provider =
  or [oauthRuntimeReady (opsRuntime state)
     | state <- states, opsProvider state == provider]

renderOAuthProviderTiles :: [OAuthProviderState] -> [UICmd]
renderOAuthProviderTiles states =
  [ Separator
  , ColorText "ELLIE'S KEYRING" 0.96 0.66 0.84
  , ColorText "Private provider connections stay local to this machine." 0.70 0.58 0.72
  ]
  ++ concatMap renderTile oauthProviderTiles
  -- 2026-11-04 (Envy, friends' kit): Ellie is optional, so a missing runtime is ONE muted
  -- note under the keyring (not a red error per tile). The classifier's exact reason stays
  -- for the Ellie gate/tooling; the login screen no longer prints it.
  ++ [ ColorText "  Ellie is optional: see the README to set her up." 0.68 0.61 0.72
     | any (not . oauthRuntimeReady . opsRuntime . stateFor . optProvider) oauthProviderTiles
     ]
  where
    stateFor provider =
      case [state | state <- states, opsProvider state == provider] of
        (state : _) -> state
        [] -> OAuthProviderState provider
          (OAuthRuntimeMissing "Ellie runtime has not been probed.") False
    renderTile tile = case stateFor (optProvider tile) of
      OAuthProviderState _ OAuthRuntimeReady signedIn ->
        [ ColorText ("  " <> optTitle tile) 0.95 0.78 0.90
        , SameLine
        , ColorText ("- " <> optSubtitle tile) 0.68 0.61 0.72
        , if signedIn
            then ColorText "    signed in" 0.52 0.80 0.66
            else ColorText "    not set up" 0.82 0.72 0.48
        , ColorButton (optButtonId tile) (optAction tile) 0.55 0.22 0.46
        ]
      OAuthProviderState _ (OAuthRuntimeMissing _) _ ->
        [ ColorText ("  " <> optTitle tile <> " - unavailable") 0.52 0.48 0.54 ]

-- Keep the text dependency explicit for warning-clean builds when the tile
-- labels are compiled without a consumer.
_tileTitles :: [Text]
_tileTitles = map (T.strip . optTitle) oauthProviderTiles
