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
  , windowOffers
  , switchEllieProvider
  , signOutEllieProvider
  , installCompanyProvider
  , launchEllieProviderSetup
  , ellieSignInCommand
  , providerKindLabel
  , providerKindSetupScript
  , providerKindCli
  , providerKindProgram
  , ellieExtendPath
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (putMVar, tryTakeMVar)
import Control.DeepSeq (force)
import Control.Exception (IOException, SomeException, evaluate, finally, try)
import Control.Monad (filterM, forM, forM_, void, when)
import Data.IORef (atomicModifyIORef', atomicWriteIORef, modifyIORef', readIORef, writeIORef)
import Data.List (intercalate)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hFlush, stdout)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, doesFileExist, findExecutable, getCurrentDirectory)
import System.Environment (getExecutablePath, lookupEnv, setEnv)
import System.Exit (ExitCode(..))
import System.FilePath (takeDirectory, (</>))
import Viewer.ReplayProcess
  ( CreateProcess(..), createProcess, shell, waitForProcess )

import Viewer.Ellie.CliOAuth (mkCliOAuthCompletionProvider, probeCliOAuthSignIn)
import Viewer.Ellie.Config
import Viewer.Ellie.Notice (EllieHeld(..), EllieNotice(..), ellieNoticeOwed)
import Viewer.Ellie.OpenAI (mkOpenAICompletionProvider)
import Viewer.Ellie.Types
import qualified Viewer.GUI.WidgetIds as WidgetIds
import Viewer.UIFFI (setInputBuf)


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
      -- the list may be missing there; then her other files say that this is the folder
      beside <- or <$> mapM (doesFileExist . (directory </>))
        [defaultProviderConfigName, "tools" </> "ellie_codex_oauth_bridge.mjs"]
      if beside then pure directory else fallback
    _ -> fallback
  where
    fallback = do
      cwdResult <- try getCurrentDirectory :: IO (Either SomeException FilePath)
      pure (either (const ".") id cwdResult)

providerKindCli :: EllieProviderKind -> Text
providerKindCli kind = case kind of
  OpenAIResponses -> "none"
  CodexOAuth -> "codex"
  AnthropicOAuth -> "claude"
  GoogleOAuth -> "gemini"

-- | [ELLIE-NAMES] The company's program, as the user reads it in Ellie's window. Only the setup
-- window, which installs it, says its own name (Codex).
providerKindProgram :: EllieProviderKind -> Text
providerKindProgram kind = case kind of
  OpenAIResponses -> ""
  CodexOAuth -> "OpenAI's program"
  AnthropicOAuth -> "Claude's program"
  GoogleOAuth -> "Google's program"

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
  choiceResult <- loadEllieProviderChoice path (ellieUserFileFor path)
  case choiceResult >>= \(file, _) -> (,) (epfBuiltIn file) <$> activeProviderConfig file of
    Left err -> pure (Left err)
    Right (builtIn, config) -> do
      providerResult <- case epcProvider config of
        OpenAIResponses -> do
          token <- lookupEnv "OPENGIRL_ELLIE_PROVIDER_TOKEN"
          case token of
            Nothing -> pure . Left . ProviderUnavailable $
              "Ellie has no API key: OPENGIRL_ELLIE_PROVIDER_TOKEN is not set. Nothing was sent."
            Just tokenValue -> case validateProviderToken (T.pack tokenValue) of
              Left err -> pure (Left err)
              Right validToken -> Right <$> mkOpenAICompletionProvider config validToken
        _ -> mkCliOAuthCompletionProvider config
      case providerResult of
        Left err -> pure (Left err)
        Right provider -> do
          -- The built-in list may stand in for the user's own one, which sent somewhere else: then
          -- no earlier OK counts, and she asks before she sends anything.
          if builtIn
            then writeIORef (ellieNoticeOk state) Set.empty
            else do
              saved <- loadEllieNoticeOk (ellieNoticeFileFor path)
              modifyIORef' (ellieNoticeOk state) (Set.union saved)
          writeIORef (ellieFromBuiltIn state) builtIn
          Right <$> installCompanyProvider state (ellieNoticeForConfig config)
            (rememberRefusedSignIn config provider)

-- | What the company says about the sign-in is kept for the login screen of the next start
-- ('noteSignInRefused'). Runs where the request runs, so no file is touched on the render thread.
rememberRefusedSignIn :: EllieProviderConfig -> CompletionProvider -> CompletionProvider
rememberRefusedSignIn config provider = case config of
  EllieCliOAuthConfig{} -> CompletionProvider $ \providerRequest -> do
    let credential = epcAuthHome config </> providerCredentialFile (epcProvider config)
    stamp <- signInStamp credential
    answer <- complete provider providerRequest
    case answer of
      Left ProviderAuth{} -> noteSignInRefused credential stamp
      Left _ -> pure ()
      Right _ -> clearSignInRefused credential
    pure answer
  _ -> provider

-- | Install a provider that sends to a company: every production provider comes through
-- here. It counts the attempts, and it is the last stop of the notice rule: without the
-- user's OK for this company it sends nothing, whatever path the request took. A question
-- that is waiting for an OK now waits for this company's.
installCompanyProvider :: EllieState -> EllieNotice -> CompletionProvider -> IO CompletionProvider
installCompanyProvider state notice provider = do
  let guarded = CompletionProvider $ \providerRequest -> do
        oks <- readIORef (ellieNoticeOk state)
        case ellieNoticeOwed oks (Just notice) of
          Just _ -> pure . Left . ProviderUnavailable $
            "Nothing was sent to " <> enCompany notice <> ": the notice about it has no OK yet."
          Nothing -> do
            atomicModifyIORef' (ellieNetworkAttempts state)
              (\count -> (count + 1, ()))
            complete provider providerRequest
  writeIORef (ellieNoticeFor state) (Just notice)
  waiting <- readIORef (ellieHeld state)
  forM_ waiting $ \held -> do
    writeIORef (ellieHeld state) (Just held { ehNotice = notice })
    writeIORef (ellieScrollBottom state) True   -- another company's notice: from its first line again
  writeIORef (ellieProviderOverride state) (Just guarded)
  pure guarded

-- | A provider that could not be built when the viewer started is built again, so Refresh
-- after the first sign-in is enough and the viewer needs no restart. Does nothing while a
-- provider is installed, or before the first try. PIN_RENDER, like the switch.
retryEllieProvider :: EllieState -> IO ()
retryEllieProvider state = do
  installed <- readIORef (ellieProviderOverride state)
  failed <- readIORef (ellieProviderInitError state)
  case (installed, failed) of
    (Nothing, Just _) -> do
      providerResult <- buildActiveEllieProvider state
      case providerResult of
        Left err -> do
          writeIORef (ellieProviderInitError state) (Just err)
          writeIORef (ellieResult state) (ellieProviderErrorLine err)
        Right _ -> do
          writeIORef (ellieProviderInitError state) Nothing
          writeIORef (ellieStatus state) EllieProviderReady
          writeIORef (ellieResult state) ""
          writeIORef (ellieProviderNotice state) ""   -- it asked for the Refresh
          sayEllieReady state ellieReadyLine
    _ -> pure ()

-- | True = her window offers a sign-in, an install or somebody else right now, in her words
-- ('ellieSignInOffer', read as the panel reads it).
windowOffers :: EllieState -> IO Bool
windowOffers state
  | ellieScriptedSeam state = pure False
  | otherwise = do
      probes <- ellieTurnAuthOverlay <$> readIORef (ellieTurnAuthRejected state) <*> readIORef (ellieAuthProbes state)
      entries <- take WidgetIds.ellieProviderSlots . map (withAuthProbe probes) <$> readIORef (ellieProviderMenu state)
      active <- readIORef (ellieActiveProvider state)
      pure (ellieSignInOffer active entries /= EllieOfferNone)

-- | She could not answer and now she can: she says so, under the question that got no answer. An
-- empty chat has her greeting, and a question that waits for its OK is shown again anyway. Not
-- while her window still offers a sign-in or an install (a provider is built without its program,
-- and with a sign-in the company has refused), and not between a question and its answer.
sayEllieReady :: EllieState -> Text -> IO ()
sayEllieReady state line = do
  chat <- readIORef (ellieLines state)
  held <- readIORef (ellieHeld state)
  asking <- readIORef (ellieInFlight state)
  offered <- windowOffers state
  when (not (Seq.null chat) && null held && not asking && not offered) $ do
    let longer = chat Seq.|> EllieLine EllieSpeaker Neutral line False
    writeIORef (ellieLines state) (Seq.drop (Seq.length longer - 128) longer)
    writeIORef (ellieScrollBottom state) True

-- | Re-read the roster and re-detect every provider's runtime and sign-in
-- state. Cheap enough to run at startup, after a switch, and whenever the
-- owner presses Refresh.
refreshEllieProviderMenu :: EllieState -> IO ()
refreshEllieProviderMenu state = do
  addInstallFolders
  path <- ellieProviderConfigPath
  fileResult <- loadEllieProviderChoice path (ellieUserFileFor path)
  case fileResult of
    Left _ -> do
      writeIORef (ellieProviderMenu state) []
      writeIORef (ellieActiveProvider state) ""
    Right (providerFile, choiceNotice) -> do
      -- The file is good again: who answers comes from it, not from the built-in list.
      fromBuiltIn <- readIORef (ellieFromBuiltIn state)
      when (fromBuiltIn && not (epfBuiltIn providerFile)) $ do
        writeIORef (ellieFromBuiltIn state) False
        writeIORef (ellieProviderOverride state) Nothing
        writeIORef (ellieNoticeFor state) Nothing
        writeIORef (ellieProviderInitError state) (Just (ProviderUnavailable ellieSettingsFileLine))
        writeIORef (ellieStatus state) EllieProviderUnavailable
      -- A file damaged while its provider answers: that one goes on, and her window goes on naming
      -- it. The built-in list would say "ChatGPT" while the user's own server answers.
      installed <- readIORef (ellieNoticeFor state)
      let shown = not (epfBuiltIn providerFile) || fromBuiltIn || installed == Nothing
      when shown $ do
        probes <- readIORef (ellieAuthProbes state)
        entries <- mapM (describeProvider probes) (epfProviders providerFile)
        writeIORef (ellieProviderMenu state) entries
        writeIORef (ellieActiveProvider state) (epfActive providerFile)
      retryEllieProvider state
      -- [ELLIE-USER] a saved choice the roster no longer offers (or a garbled ellie-user.json) is said, not hidden
      modifyIORef' (ellieProviderNotice state) (\old -> if ellieIsSettingsFileLine old then "" else old)
      forM_ choiceNotice $ \line -> writeIORef (ellieProviderNotice state)
        (if epfBuiltIn providerFile && shown then line <> ellieBuiltInNow else line)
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
-- mark, so the probe decides again; a turn that still fails marks it again. The light of
-- such a turn goes with it, or it would still say "Sign-in needed" after a new sign-in.
clearEllieTurnAuth :: EllieState -> IO ()
clearEllieTurnAuth state = do
  writeIORef (ellieTurnAuthRejected state) []
  status <- readIORef (ellieStatus state)
  fault <- readIORef (ellieTurnFault state)
  installed <- readIORef (ellieProviderOverride state)
  active <- readIORef (ellieActiveProvider state)
  usable <- (\entries -> or [ellieEntryUsable e | e <- entries, epeName e == active]) <$> readIORef (ellieProviderMenu state)
  let again = do
        writeIORef (ellieTurnFault state) Nothing
        writeIORef (ellieStatus state) EllieProviderReady
        when usable $ sayEllieReady state ellieTryAgainLine
  case (status, fault, installed) of
    (EllieTurnFailed, Just (EllieLightSignIn, _), _) -> again
    -- a question found the company's program missing, and it is there now
    (EllieProviderUnavailable, Just _, Just _) | usable -> again
    _ -> pure ()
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

-- | A program installed while the viewer runs is not on the viewer's own PATH. Refresh adds
-- the two folders the sign-in window installs into (Node.js, npm's programs) once they exist.
addInstallFolders :: IO ()
addInstallFolders = do
  programFiles <- lookupEnv "ProgramFiles"
  appData <- lookupEnv "APPDATA"
  path <- maybe "" id <$> lookupEnv "PATH"
  there <- filterM doesDirectoryExist
    ([ dir </> "nodejs" | Just dir <- [programFiles] ] ++ [ dir </> "npm" | Just dir <- [appData] ])
  let extended = ellieExtendPath path there
  when (extended /= path) (setEnv "PATH" extended)

-- | Folders the PATH does not list yet go to its end; any spelling of a listed one counts.
ellieExtendPath :: String -> [FilePath] -> String
ellieExtendPath path folders = intercalate ";" (path : filter new folders)
  where
    new folder = plain (T.pack folder) `notElem` map plain (T.splitOn ";" (T.pack path))
    plain = T.toLower . T.dropWhileEnd (== '\\') . T.filter (/= '"') . T.strip

describeProvider :: [(Text, EllieAuthState, a)] -> (Text, EllieProviderConfig) -> IO EllieProviderEntry
describeProvider probes (name, config) = withAuthProbe probes <$> case config of
  EllieProviderConfig{} -> pure EllieProviderEntry
    { epeName = name
      -- only OpenAI's own server is "OpenAI"; the user's own is named as the notice names it
    , epeLabel = let who = enCompany (ellieNoticeForConfig config)
                 in if who == "OpenAI" then providerKindLabel (epcProvider config) else who
    , epeCliName = providerKindCli (epcProvider config)
    , epeSetupScript = ""
    , epeMissing = []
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
      , epeMissing = [ "Node.js" | nodePath == Nothing ] ++ [ providerKindProgram kind | cliPath == Nothing ]
      , epeSignedIn = signedIn
      , epeAuth = maybe EllieAuthUnknown EllieAuthClosed (providerKindClosed kind)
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
  -- [ELLIE-CLOSED] a closed provider is refused with its sentence; the saved choice stays as it is
  entries <- readIORef (ellieProviderMenu state)
  case [why | entry <- entries, epeName entry == name, Just why <- [ellieEntryClosedWhy entry]] of
    why : _ -> do
      writeIORef (ellieProviderNotice state) (ellieClosedLine why)
      pure (Left (ellieClosedLine why))
    [] -> switchOpenEllieProvider state name

switchOpenEllieProvider :: EllieState -> Text -> IO (Either Text ())
switchOpenEllieProvider state name = do
  path <- ellieProviderConfigPath
  -- [ELLIE-USER] the choice goes to ellie-user.json; the shipped roster is never written
  writeResult <- setActiveProviderChoice path (ellieUserFileFor path) name
  case writeResult of
    Left err -> do
      let message = ellieProviderErrorLine err
      writeIORef (ellieProviderNotice state) message
      pure (Left message)
    Right () -> do
      -- picking the same one again mends no failed question
      other <- (/= name) <$> readIORef (ellieActiveProvider state)
      stuck <- (||) <$> (not . null <$> readIORef (ellieProviderInitError state))
        <*> ((&& other) . (== EllieTurnFailed) <$> readIORef (ellieStatus state))
      writeIORef (ellieProviderOverride state) Nothing
      writeIORef (ellieNoticeFor state) Nothing
      writeIORef (ellieProviderInitError state) Nothing
      providerResult <- buildActiveEllieProvider state
      refreshEllieProviderMenu state
      -- [ELLIE-NAMES] the notice says the name on the row, not the settings file's key
      entries <- readIORef (ellieProviderMenu state)
      let label = case [epeLabel entry | entry <- entries, epeName entry == name] of
            (shown : _) -> shown
            [] -> name
      case providerResult of
        Left err -> do
          let message = ellieProviderErrorLine err
          waitingQuestionBack state
          writeIORef (ellieProviderInitError state) (Just err)
          writeIORef (ellieStatus state) EllieProviderUnavailable
          writeIORef (ellieResult state) message
          writeIORef (ellieProviderNotice state)
            ("Switched to " <> label <> ", but it is not usable yet: " <> message)
          pure (Left message)
        Right _ -> do
          writeIORef (ellieProviderInitError state) Nothing
          writeIORef (ellieStatus state) EllieProviderReady
          writeIORef (ellieResult state) ""
          writeIORef (ellieProviderNotice state) ("Now using " <> label <> ".")
          when stuck $ sayEllieReady state ellieReadyLine
          pure (Right ())

-- | Nobody is left to send to: a question that waits for its OK goes back into her box, as "Not
-- now" does, and its notice goes.
waitingQuestionBack :: EllieState -> IO ()
waitingQuestionBack state = do
  held <- atomicModifyIORef' (ellieHeld state) (\value -> (Nothing, value))
  forM_ held $ \waiting -> do
    setInputBuf (fromIntegral WidgetIds.ellieInput) (T.unpack (ehQuestion waiting))
    writeIORef (ellieScrollBottom state) True   -- the chat is back in the pane, at its newest line

-- | Sign out: the company's sign-in file leaves this PC, the user's OK for that company is
-- taken back, and nothing can be sent until the user signs in again. Not while a question is
-- out: the company's program renews that file while it runs and would put it back.
-- Returns the line to show. PIN_RENDER, like the switch.
signOutEllieProvider :: EllieState -> Text -> IO (Either Text Text)
signOutEllieProvider state name = do
  asking <- readIORef (ellieInFlight state)
  path <- ellieProviderConfigPath
  choice <- loadEllieProviderChoice path (ellieUserFileFor path)
  case choice of
    _ | asking -> failWith "Ellie is still waiting for an answer. Sign out when she is done."
    Left err -> failWith (ellieProviderErrorLine err)
    Right (file, _) -> case lookup name (epfProviders file) of
      Nothing -> failWith ("Ellie knows nobody named " <> name <> ". /ellie providers shows the names.")
      Just config -> do
        there <- signedInFile config
        removed <- removeSignIn config
        case removed of
          Left why -> failWith why
          Right () | not there -> failWith ("You are not signed in to " <> providerKindLabel (epcProvider config) <> ".")
          Right () -> do
            let ofThisWay key = (enWay (ellieNoticeForConfig config) <> " v") `T.isPrefixOf` key
                oksFile = ellieNoticeFileFor path
            saved <- loadEllieNoticeOk oksFile
            saveEllieNoticeOk oksFile (Set.filter (not . ofThisWay) saved)
            modifyIORef' (ellieNoticeOk state) (Set.filter (not . ofThisWay))
            modifyIORef' (ellieTurnAuthRejected state) (filter (/= name))   -- the refused sign-in is gone
            active <- readIORef (ellieActiveProvider state)
            let live = active == name
            when live $ do
              writeIORef (ellieProviderOverride state) Nothing
              writeIORef (ellieNoticeFor state) Nothing
              writeIORef (ellieTurnFault state) Nothing
              writeIORef (ellieProviderInitError state) (Just (ProviderUnavailable "Ellie is not signed in."))
              writeIORef (ellieStatus state) EllieProviderUnavailable
              waitingQuestionBack state
            refreshEllieProviderMenu state
            let line = "Signed out of " <> providerKindLabel (epcProvider config)
                  <> ": the sign-in is gone from this PC."
                  <> (if live then " Ellie sends nothing until you sign in again." else "")
            writeIORef (ellieProviderNotice state) line
            pure (Right line)
  where
    failWith message = writeIORef (ellieProviderNotice state) message >> pure (Left message)
    signedInFile config = case config of
      EllieCliOAuthConfig{} -> doesFileExist (epcAuthHome config </> providerCredentialFile (epcProvider config))
      _ -> pure True   -- 'removeSignIn' says why there is nothing to remove

-- | Run a provider's browser sign-in script from the viewer's own directory,
-- exactly the way the login-screen tile does.
launchEllieProviderSetup :: EllieState -> Text -> IO (Either Text ())
launchEllieProviderSetup state name = do
  entries <- readIORef (ellieProviderMenu state)
  case [entry | entry <- entries, epeName entry == name] of
    [] -> failWith ("No Ellie provider named " <> name <> ".")
    (entry : _)
      | Just why <- ellieEntryClosedWhy entry -> failWith (ellieClosedLine why)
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
                    ((if epeRuntimeReady entry
                        then "Browser sign-in opened for " <> epeLabel entry
                        else "A window opened that asks before it installs what " <> epeLabel entry
                               <> " needs, and then signs you in")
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
