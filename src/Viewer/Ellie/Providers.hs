{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Ellie's provider roster: which providers exist, which one is live, whether
-- each one is signed in, and how to switch between them at runtime.
--
-- This module deliberately sits below the command surface so the panel, the
-- Esc-menu Ellie tab and the @\/ellie@ chat command can all drive it without
-- any of them importing each other.  It owns config-file I\/O and provider
-- construction; @Viewer.Ellie@ owns the conversation.
module Viewer.Ellie.Providers
  ( ellieProviderConfigPath
  , buildActiveEllieProvider
  , refreshEllieProviderMenu
  , kickEllieAuthProbe
  , kickEllieAuthProbeIfStale
  , noteEllieTurnAuth
  , clearEllieTurnAuth
  , withAuthProbe
  , switchEllieProvider
  , launchEllieProviderSetup
  , ellieSignInCommand
  , providerKindLabel
  , providerKindSetupScript
  , providerKindCli
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (putMVar, tryTakeMVar)
import Control.DeepSeq (force)
import Control.Exception (IOException, SomeException, evaluate, finally, try)
import Control.Monad (forM, void, when)
import Data.IORef (atomicModifyIORef', atomicWriteIORef, readIORef, writeIORef)
import Data.Text (Text)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hFlush, stdout)
import qualified Data.Text as T
import System.Directory (doesFileExist, findExecutable, getCurrentDirectory)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath (takeDirectory, (</>))
import Viewer.ReplayProcess
  ( CreateProcess(..), createProcess, shell, waitForProcess )

import Viewer.Ellie.CliOAuth (mkCliOAuthCompletionProvider, probeCliOAuthSignIn)
import Viewer.Ellie.Config
import Viewer.Ellie.OpenAI (mkOpenAICompletionProvider)
import Viewer.Ellie.Types


-- | Ellie ships on by default: with no environment override the viewer reads
-- the tracked multi-provider file sitting beside the executable, so a plain
-- launch still offers every provider the owner has signed into.
defaultProviderConfigName :: FilePath
defaultProviderConfigName = "ellie-providers.json"

-- | Resolve the provider file. @OPENGIRL_ELLIE_PROVIDER_CONFIG@ still wins when
-- it is set to a non-empty path.
ellieProviderConfigPath :: IO FilePath
ellieProviderConfigPath = do
  override <- lookupEnv "OPENGIRL_ELLIE_PROVIDER_CONFIG"
  case override of
    Just path | not (null (trim path)) -> pure (trim path)
    _ -> do
      directory <- viewerDirectory
      pure (directory </> defaultProviderConfigName)
  where
    trim = T.unpack . T.strip . T.pack

-- | The directory the setup scripts and the tracked config live in. The
-- executable's own directory is authoritative; the working directory is the
-- fallback for a @cabal run@ launch out of the source tree.
viewerDirectory :: IO FilePath
viewerDirectory = do
  executableResult <- try getExecutablePath :: IO (Either SomeException FilePath)
  case executableResult of
    Right executablePath | not (null executablePath) -> do
      let directory = takeDirectory executablePath
      beside <- doesFileExist (directory </> defaultProviderConfigName)
      if beside then pure directory else fallback
    _ -> fallback
  where
    fallback = do
      cwdResult <- try getCurrentDirectory :: IO (Either SomeException FilePath)
      pure (either (const ".") id cwdResult)

providerKindLabel :: EllieProviderKind -> Text
providerKindLabel kind = case kind of
  OpenAIResponses -> "OpenAI (API key)"
  CodexOAuth -> "Codex"
  AnthropicOAuth -> "Anthropic"
  GoogleOAuth -> "Google"

providerKindCli :: EllieProviderKind -> Text
providerKindCli kind = case kind of
  OpenAIResponses -> "none"
  CodexOAuth -> "codex"
  AnthropicOAuth -> "claude"
  GoogleOAuth -> "gemini"

-- | The browser sign-in script each provider ships beside the viewer.
providerKindSetupScript :: EllieProviderKind -> FilePath
providerKindSetupScript kind = case kind of
  OpenAIResponses -> ""
  CodexOAuth -> "setup_ellie_oauth.bat"
  AnthropicOAuth -> "setup_ellie_claude.bat"
  GoogleOAuth -> "setup_ellie_gemini.bat"

-- | Build the provider named @active@ in the config file and install it as the
-- session's counted provider. Called once at startup and again on every
-- in-world switch, so a switch takes effect on the next request without a
-- restart. The scripted offline seam is handled by the caller and never
-- reaches this function.
buildActiveEllieProvider :: EllieState -> IO (Either ProviderError CompletionProvider)
buildActiveEllieProvider state = do
  path <- ellieProviderConfigPath
  -- [ELLIE-USER] the shipped roster merged with the friend's ellie-user.json beside it
  configResult <- loadEllieChosenConfig path (ellieUserFileFor path)
  case configResult of
    Left err -> pure (Left err)
    Right config -> do
      providerResult <- case epcProvider config of
        OpenAIResponses -> do
          token <- lookupEnv "OPENGIRL_ELLIE_PROVIDER_TOKEN"
          case token of
            Nothing -> pure . Left . ProviderUnavailable $
              "OPENGIRL_ELLIE_PROVIDER_TOKEN is unset; zero network attempts"
            Just tokenValue -> case validateProviderToken (T.pack tokenValue) of
              Left err -> pure (Left err)
              Right validToken -> Right <$> mkOpenAICompletionProvider config validToken
        _ -> mkCliOAuthCompletionProvider config
      case providerResult of
        Left err -> pure (Left err)
        Right provider -> do
          let countedProvider = CompletionProvider $ \providerRequest -> do
                atomicModifyIORef' (ellieNetworkAttempts state)
                  (\count -> (count + 1, ()))
                complete provider providerRequest
          writeIORef (ellieProviderOverride state) (Just countedProvider)
          pure (Right countedProvider)

-- | Re-read the roster and re-detect every provider's runtime and sign-in
-- state. Cheap enough to run at startup, after a switch, and whenever the
-- owner presses Refresh.
refreshEllieProviderMenu :: EllieState -> IO ()
refreshEllieProviderMenu state = do
  path <- ellieProviderConfigPath
  fileResult <- loadEllieProviderChoice path (ellieUserFileFor path)
  case fileResult of
    Left _ -> do
      writeIORef (ellieProviderMenu state) []
      writeIORef (ellieActiveProvider state) ""
    Right (providerFile, choiceNotice) -> do
      probes <- readIORef (ellieAuthProbes state)
      entries <- mapM (describeProvider probes) (epfProviders providerFile)
      writeIORef (ellieProviderMenu state) entries
      writeIORef (ellieActiveProvider state) (epfActive providerFile)
      -- [ELLIE-USER] a saved choice the roster no longer offers (or a garbled ellie-user.json) is said, not hidden
      mapM_ (writeIORef (ellieProviderNotice state)) choiceNotice
  -- [ELLIE-AUTH] startup runs through here with an empty cache, so this is the startup probe.
  kickEllieAuthProbeIfStale state

-- [ELLIE-AUTH] 'withAuthProbe' (overlay the probe cache onto an entry, so a finished
-- probe shows without waiting for the next roster refresh) lives in Viewer.Ellie.Types
-- since r5 and is re-exported from here unchanged.

-- | [ELLIE-AUTH] Probe cadence (Envy [84903a] READ 2026-12-05): at startup (the first
-- roster refresh), when the Ellie window opens and the newest probe is over 60 s
-- old, on Refresh (the notice after Sign in tells the owner to press it), and after
-- any "auth" result. Cached in 'ellieAuthProbes'; never per frame; runs on its own
-- thread, so it never blocks a frame; at most one in flight ('ellieAuthProbeLock').
-- The probe thread is the only writer of the cache and publishes a forced list.
kickEllieAuthProbe :: EllieState -> IO ()
kickEllieAuthProbe state = do
  claimed <- tryTakeMVar (ellieAuthProbeLock state)
  case claimed of
    Nothing -> pure ()
    Just () -> void . forkIO $
      runEllieAuthProbe state `finally` putMVar (ellieAuthProbeLock state) ()

kickEllieAuthProbeIfStale :: EllieState -> IO ()
kickEllieAuthProbeIfStale state = do
  now <- getMonotonicTimeNSec
  probes <- readIORef (ellieAuthProbes state)
  let newest = maximum (0 : [t | (_, _, t) <- probes])
  when (null probes || now - newest > 60000000000) (kickEllieAuthProbe state)

-- | [ELLIE-AUTH K] A real turn's verdict on the ACTIVE provider's sign-in: True = it
-- came back "auth" (the provider reads Rejected over any probe, see
-- 'ellieTurnAuthOverlay'), False = a turn answered (the mark is lifted). PIN_RENDER:
-- called from the ingress drain on the render thread; the probe thread never touches
-- this list. A provider switch during a turn attributes it to the new active name.
noteEllieTurnAuth :: EllieState -> Bool -> IO ()
noteEllieTurnAuth state rejected = do
  active <- readIORef (ellieActiveProvider state)
  marks <- readIORef (ellieTurnAuthRejected state)
  let marks' = filter (/= active) marks ++ [active | rejected, not (T.null active)]
  writeIORef (ellieTurnAuthRejected state) $! force marks'
{-# INLINE noteEllieTurnAuth #-}

-- | [ELLIE-AUTH K] Refresh (the "after Sign in" step) drops every turn's "auth"
-- mark, so the probe decides again; a turn that still fails marks it again.
clearEllieTurnAuth :: EllieState -> IO ()
clearEllieTurnAuth state = writeIORef (ellieTurnAuthRejected state) []
{-# INLINE clearEllieTurnAuth #-}

runEllieAuthProbe :: EllieState -> IO ()
runEllieAuthProbe state = do
  path <- ellieProviderConfigPath
  fileResult <- loadEllieProviderChoice path (ellieUserFileFor path)
  case fileResult of
    Left _ -> pure ()
    Right (providerFile, _) -> do
      results <- forM (epfProviders providerFile) $ \(name, config) -> do
        authState <- probeCliOAuthSignIn config
        stamp <- getMonotonicTimeNSec
        pure (name, authState, stamp)
      published <- evaluate (force results)
      atomicWriteIORef (ellieAuthProbes state) published
      putStrLn ("[ELLIE-AUTH] probe " ++ unwords
        [T.unpack n ++ "=" ++ show s | (n, s, _) <- published])
      hFlush stdout

describeProvider :: [(Text, EllieAuthState, a)] -> (Text, EllieProviderConfig) -> IO EllieProviderEntry
describeProvider probes (name, config) = withAuthProbe probes <$> case config of
  EllieProviderConfig{} -> pure EllieProviderEntry
    { epeName = name
    , epeLabel = providerKindLabel (epcProvider config)
    , epeCliName = providerKindCli (epcProvider config)
    , epeSetupScript = ""
    , epeRuntimeReady = True
    , epeSignedIn = False
    , epeAuth = EllieAuthUnknown
    }
  EllieCliOAuthConfig{} -> do
    let kind = epcProvider config
    nodePath <- findExecutable (epcNodeExecutable config)
    cliPath <- findFirstExecutable
      [epcCliExecutable config, epcCliExecutable config ++ ".cmd"]
    signedIn <- doesFileExist (epcAuthHome config </> providerCredentialFile kind)
    pure EllieProviderEntry
      { epeName = name
      , epeLabel = providerKindLabel kind
      , epeCliName = T.pack (epcCliExecutable config)
      , epeSetupScript = providerKindSetupScript kind
      , epeRuntimeReady = nodePath /= Nothing && cliPath /= Nothing
      , epeSignedIn = signedIn
      , epeAuth = EllieAuthUnknown
      }

-- | GHC's 'findExecutable' only resolves a bare name to @.exe@ on Windows, but
-- every one of these CLIs is normally an npm-installed @.cmd@ launcher. Probe
-- both, the same way @where <name>@ and the setup scripts do.
findFirstExecutable :: [String] -> IO (Maybe FilePath)
findFirstExecutable [] = pure Nothing
findFirstExecutable (name : rest) = do
  found <- findExecutable name
  case found of
    Just path -> pure (Just path)
    Nothing -> findFirstExecutable rest

-- | Persist the new active provider and rebuild it immediately. Returns a
-- short, owner-facing message on failure.
switchEllieProvider :: EllieState -> Text -> IO (Either Text ())
switchEllieProvider state name = do
  path <- ellieProviderConfigPath
  -- [ELLIE-USER] the choice goes to ellie-user.json; the shipped roster is never written
  writeResult <- setActiveProviderChoice path (ellieUserFileFor path) name
  case writeResult of
    Left err -> do
      let message = providerErrorText err
      writeIORef (ellieProviderNotice state) message
      pure (Left message)
    Right () -> do
      writeIORef (ellieProviderOverride state) Nothing
      writeIORef (ellieProviderInitError state) Nothing
      providerResult <- buildActiveEllieProvider state
      refreshEllieProviderMenu state
      case providerResult of
        Left err -> do
          let message = providerErrorText err
          writeIORef (ellieProviderInitError state) (Just err)
          writeIORef (ellieStatus state) EllieProviderUnavailable
          writeIORef (ellieResult state) message
          writeIORef (ellieProviderNotice state)
            ("Switched to " <> name <> ", but it is not usable yet: " <> message)
          pure (Left message)
        Right _ -> do
          writeIORef (ellieProviderInitError state) Nothing
          writeIORef (ellieStatus state) EllieProviderReady
          writeIORef (ellieResult state) ""
          writeIORef (ellieProviderNotice state) ("Now using " <> name <> ".")
          pure (Right ())

-- | Run a provider's browser sign-in script from the viewer's own directory,
-- exactly the way the login-screen tile does.
launchEllieProviderSetup :: EllieState -> Text -> IO (Either Text ())
launchEllieProviderSetup state name = do
  entries <- readIORef (ellieProviderMenu state)
  case [entry | entry <- entries, epeName entry == name] of
    [] -> failWith ("No Ellie provider named " <> name <> ".")
    (entry : _)
      | null (epeSetupScript entry) ->
          failWith (epeLabel entry <> " has no browser sign-in.")
      | otherwise -> do
          directory <- viewerDirectory
          let scriptPath = directory </> epeSetupScript entry
          exists <- doesFileExist scriptPath
          if not exists
            then failWith ("Sign-in script is not installed beside the viewer: "
              <> T.pack (epeSetupScript entry))
            else do
              -- `start` gives the sign-in its own console window: inherited stdio would send its
              -- text (and Gemini's interactive CLI) into the viewer's log when START HERE redirects it.
              -- Nothing waits for the sign-in (the notice says to press Refresh), so no /wait; cmd
              -- itself returns at once, and only its exit code 0 means the window opened.
              launched <- try (do
                  (_, _, _, ph) <- createProcess (shell (ellieSignInCommand scriptPath))
                    { cwd = Just directory }
                  waitForProcess ph)
                :: IO (Either IOException ExitCode)
              case launched of
                Right ExitSuccess -> do
                  writeIORef (ellieProviderNotice state)
                    ("Browser sign-in opened for " <> epeLabel entry
                      <> ". Press Refresh when it finishes.")
                  pure (Right ())
                Right (ExitFailure code) ->
                  failWith ("Sign-in could not be launched (cmd exit " <> T.pack (show code) <> ").")
                Left _ -> failWith "Sign-in could not be launched."
  where
    failWith message = do
      writeIORef (ellieProviderNotice state) message
      pure (Left message)

-- | cmd's own @start@ line for a sign-in script (also the login-screen tile's, in
-- "Viewer.PreSession"): a titled window, the path in quotes (spaces, & ^ ( ) | stay
-- literal). Run it as ONE 'shell' string, never 'proc': process quotes every
-- RawCommand argument on Windows, so cmd was handed @"start"@ in quotes and looked for
-- a program of that name - nothing opened, on any path (lane-KIT 2026-11-04). After
-- @cmd /c@ the first character here is not a quote, so cmd keeps every quote.
ellieSignInCommand :: FilePath -> String
ellieSignInCommand scriptPath = "start \"Ellie sign-in\" \"" ++ scriptPath ++ "\""

providerErrorText :: ProviderError -> Text
providerErrorText providerError = case providerError of
  ProviderUnavailable reason -> reason
  ProviderTimeout -> "completion provider timed out"
  ProviderTransport reason -> "completion transport failed: " <> reason
  ProviderMalformed reason -> "completion response was rejected: " <> reason
  ProviderLimitExceeded -> "completion provider limit exceeded"
  ProviderAuth reason -> reason
  ProviderFailed _ reason -> reason
