{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Short-lived standalone login-menu phase.  It owns only a Win32 window,
-- renderer, declarative menu model, and local profile files.  It never creates
-- session state or sockets.  A selection closes this phase and launches the
-- normal viewer with a non-secret source selector.
module Viewer.PreSession
  ( runPreSession
  , LoginMenuShot(..)
  , parseLoginMenuShot
  , runPreSessionShot
  , importOfferAtChooserStart
  ) where

#if defined(mingw32_HOST_OS)

import Codec.Picture (convertRGBA8, imageData, imageHeight, imageWidth, readImage)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, finally, try)
import Control.Monad (foldM, when)
import Data.IORef
import Data.Aeson (eitherDecodeStrict')
import Data.List (find)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString as BS
import Foreign
import Foreign.C.Types (CInt(..))
import qualified Data.Vector.Storable as VS
import System.Directory (doesFileExist)
import System.Exit (ExitCode(..))
import System.Environment (getExecutablePath)
import System.FilePath ((</>), takeDirectory)
import System.IO (Handle, hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Viewer.ReplayProcess
  ( CreateProcess(..), ProcessHandle, createProcess, proc, shell, waitForProcess )
import qualified Viewer.BetaUpdate as BetaUpdate   -- [BETAGATE] build expiry + auto-update (item 42)
import qualified Viewer.Release as Release          -- [RELEASE] TPV-FIX item 7: the login screen's release line
import Viewer.Ellie.Providers (ellieSignInCommand)

import Renderer.FFI
  ( rendererApplyTheme
  , rendererBeginFrame
  , rendererClearDraws
  , rendererCreateTextureUI
  , rendererDestroyTexture
  , rendererEndFrame
  , rendererForwardWndProc
  , rendererImGuiWantsTextInput
  , rendererInit
  , rendererNotifyResize
  , rendererPrepareFrame
  , rendererRegisterCrashCrumbs
  , rendererSetEnginePanelVisible
  , rendererSetUiScale
  , rendererShutdown
  , rendererTextureToImGuiId
  )
import Renderer.Types (RendererConfig(..), TextureHandle)
import Viewer.LaunchDisposition
  ( LaunchDisposition(..), LoginConsent(..), loginConsentArgs
  , loginMenuHandoffFlag, loginRetryExitStatus )
import Viewer.LoginMenu
import Viewer.LoginProviderTiles
  ( OAuthProviderId
  , OAuthProviderState(..)
  , OAuthSignIn(..)
  , OAuthRuntimeStatus(..)
  , detectOAuthProviderStates
  , oauthProviderSetupScript
  )
import Viewer.LoginProfiles
import Viewer.ImportApply (readImportPrefill)
import Viewer.GUI.ImportDialog
  ( ImportDialog, ImportPhase(..), importDialogEscape, importDialogEvent, importDialogFrame, importDialogModal
  , newImportDialog, openImportDialogFirstLaunch, renderImportDialog, sampleImportScan )
import Viewer.ImportApply (defaultTicks)
import Viewer.LoginMfa (normaliseMfaCode)
import Viewer.GUI.MessageWiring (wireInstantMessage)
import qualified Viewer.GUI.PanelSpec as PanelSpec
import qualified Viewer.GUI.CameraGuide as CameraGuide
import Viewer.GUI.PanelState
  ( ChatMessage(..)
  , FriendInfo(..)
  , GUIState(..)
  , IMMessage(..)
  , IMSession(..)
  , loadUiTheme, loadUiScale
  , newGUIStateWith
  )
import Viewer.GUI.StatusBar (StatusSnapshot, statusCommands, statusLegacyCommands)
import Viewer.Frame.UploadShots (uploadShots)
import Viewer.GUI.Components
import Data.Time(getCurrentTime)
import qualified Viewer.GUI.PeopleModel as PM
import Viewer.GUI.PeopleSearch
import Viewer.GUI.Panels (renderFriends, renderIM, renderChat, renderNotificationModal)
import Viewer.UIFFI (getInputBuf, setInputBuf, submitUI)
import Viewer.UITypes (UICmd(..), KitOp(..), UIEvent)
import Viewer.Win32

#else

import Data.Text (Text)
import System.Exit (ExitCode(..))

#endif


-- | Offline-only states for the screenshot acceptance harness.  Its render
-- loop discards events, so these fixtures cannot write a store or start login.
data LoginMenuShot
  = LoginShotEmpty
  | LoginShotFilled
  | LoginShotStored
  | LoginShotStarting
  | LoginShotEnterFocus
  | LoginShotTeleportOffer
  | LoginShotTeleportFriends
  | LoginShotTeleportFriendsEmpty
  | LoginShotTeleportP2P
  | LoginShotTeleportP2PEmpty
  | LoginShotStatus !Bool !FilePath
  | LoginShotComponents
  | LoginShotPeople
  | LoginShotChatHistory
  | LoginShotIMHistory
  | LoginShotOAuthMissing
  | LoginShotImport
  | LoginShotMfaCode
  | LoginShotCameraGuide
  | LoginShotUpload !FilePath
  deriving (Eq, Show)

parseLoginMenuShot :: [String] -> Either String (Maybe LoginMenuShot)
parseLoginMenuShot [] = Right Nothing
parseLoginMenuShot (arg:rest)
  | arg /= "--login-menu-replay-shot" = parseLoginMenuShot rest
  | otherwise = case rest of
      "chat-history":_ -> Right (Just LoginShotChatHistory)
      "im-history":_ -> Right (Just LoginShotIMHistory)
      "status-before":path:_ -> Right (Just (LoginShotStatus True path))
      "status-after":path:_ -> Right (Just (LoginShotStatus False path))
      "components":_ -> Right (Just LoginShotComponents)
      "people":_ -> Right (Just LoginShotPeople)
      "empty":_ -> Right (Just LoginShotEmpty)
      "filled":_ -> Right (Just LoginShotFilled)
      "stored":_ -> Right (Just LoginShotStored)
      "login":_ -> Right (Just LoginShotStarting)
      "login-enter":_ -> Right (Just LoginShotEnterFocus)
      "tp-offer":_ -> Right (Just LoginShotTeleportOffer)
      "tp-friends":_ -> Right (Just LoginShotTeleportFriends)
      "tp-friends-empty":_ -> Right (Just LoginShotTeleportFriendsEmpty)
      "tp-p2p":_ -> Right (Just LoginShotTeleportP2P)
      "tp-p2p-empty":_ -> Right (Just LoginShotTeleportP2PEmpty)
      "oauth-missing":_ -> Right (Just LoginShotOAuthMissing)
      "import":_ -> Right (Just LoginShotImport)
      "mfa":_ -> Right (Just LoginShotMfaCode)
      "camguide":_ -> Right (Just LoginShotCameraGuide)
      "upload":steps:_ -> Right (Just (LoginShotUpload steps))
      [] -> Left "--login-menu-replay-shot requires empty, filled, stored, login, login-enter, tp-offer, tp-friends, tp-friends-empty, tp-p2p, tp-p2p-empty, oauth-missing, import, mfa, or upload with a file of steps"
      value:_ -> Left ("unsupported login-menu replay-shot state: " ++ value)

-- | Does this chooser start offer the first-launch import window?  Only a
-- FRESH start of the live chooser does.  A chooser that re-opens with a
-- pending login failure (a refused password, a Terms or critical-message
-- prompt, the two-step sign-in code screen) is in the middle of a sign-in:
-- the import window is modal over whatever the chooser shows, and the person
-- did not come back to import.  Nothing is written when the offer is held
-- back, so it returns at the next fresh start.  The offline screenshot
-- fixtures never offer it.  First argument: is this the live chooser.
{-# INLINE importOfferAtChooserStart #-}
importOfferAtChooserStart :: Bool -> Maybe pendingFailure -> Bool
importOfferAtChooserStart liveChooser pendingFailure = case pendingFailure of
  Nothing -> liveChooser
  Just _ -> False


runPreSession :: FilePath -> FilePath -> [FilePath] -> Text -> IO ExitCode
#if !defined(mingw32_HOST_OS)
runPreSession _ _ _ _ = pure (ExitFailure 1)
#else
runPreSession executablePath launchDirectory legacySearch launchNote = do
  -- [BETAGATE] Before the chooser exists: an installer verified on an earlier run is launched here (re-checked from
  -- disk first) and this process exits so it can replace the viewer. Never mid-session: the world process never
  -- comes here. Otherwise this starts the background manifest check and the chooser opens at once.
  installing <- BetaUpdate.betaAtStart
  case installing of
    Just code -> pure code
    Nothing -> attempt Nothing
  where
    -- This phase owns the whole human login, not one try at it.  A refused
    -- password ends the spawned viewer with 'loginRetryExitStatus' and nothing
    -- else -- it is the one status this loop interprets.  Every other status is
    -- the session's own (a clean quit, a crash, a directive refusal) and is
    -- handed straight back to whoever launched us.
    --
    -- The consents the spawned viewer carried come back with its status, so a
    -- second prompt (a critical message after the Terms, say) retries with
    -- both.
    attempt pendingFailure = do
      result <- try (runPreSessionInteractive
        (LivePreSession executablePath legacySearch) launchDirectory launchNote pendingFailure)
        :: IO (Either SomeException (ExitCode, [LoginConsent]))
      case result of
        Left _ -> visiblePreSessionFailure "The login menu could not start."
        Right (exitCode, grantsCarried)
          | exitCode == ExitFailure loginRetryExitStatus -> do
              note <- takeLoginFailureNote loginFailureNotePath
              putStrLn $ "[LOGINMENU] login refused; reopening the chooser"
                      ++ " source=" ++ maybe "unknown" (renderRejectedSourceForLog . lfnSource) note
                      ++ maybe "" (\c -> " consent_required=" ++ show c) (note >>= lfnConsent)
                      ++ (if maybe False lfnMfa note then " sign_in_code_required" else "")
              hFlush stdout
              attempt (Just (maybe genericLoginFailure id note, grantsCarried))
          | otherwise -> pure exitCode

-- | Shown when the viewer could not leave its note (a full or read-only disk,
-- say).  The chooser still reopens: losing the grid's wording is no reason to
-- lose the retry.
genericLoginFailure :: LoginFailureNote
genericLoginFailure = LoginFailureNote RejectedOtherSource
  "The login was refused. Check the account name and password, then try again."
  Nothing False

runPreSessionShot :: FilePath -> LoginMenuShot -> IO ExitCode
runPreSessionShot launchDirectory shot = do
  result <- try (runPreSessionInteractive (ShotPreSession shot) launchDirectory T.empty Nothing)
    :: IO (Either SomeException (ExitCode, [LoginConsent]))
  case result of
    Left _ -> visiblePreSessionFailure "The login screenshot preview could not start."
    Right (exitCode, _) -> pure exitCode

data PreSessionMode
  = LivePreSession !FilePath ![FilePath]
  | ShotPreSession !LoginMenuShot

-- | [PHASE] The login-menu process's crash-phase cell. The menu is its own process (OpenGirl.hs
-- ends it with exitWith) and inits its own renderer, so it never reaches the world's crumb
-- registration. 60 = menu renderer up, crumbs registered (pre-world); 61 = menu renderer shut
-- down (waiting on the world child, or exiting). The engine keeps the registered pointer after
-- rendererShutdown, so this cell lives for the whole process and is never freed.
{-# NOINLINE menuPhaseCell #-}
menuPhaseCell :: Ptr Int
menuPhaseCell = unsafePerformIO $ do
  p <- mallocBytes (sizeOf (undefined :: Int))
  poke p (0 :: Int)
  pure p

runPreSessionInteractive
  :: PreSessionMode -> FilePath -> Text -> Maybe (LoginFailureNote, [LoginConsent])
  -> IO (ExitCode, [LoginConsent])
runPreSessionInteractive mode launchDirectory launchNote pendingFailure = do
  case mode of
    LivePreSession _ legacySearch ->
      putStrLn $ "[LOGIN-SOURCE] disposition=InteractiveMenu menu=ON legacy_search="
              ++ renderLegacySearchOrder legacySearch
    ShotPreSession shot ->
      putStrLn $ "[LOGIN-SHOT] offline=TRUE state=" ++ show shot
              ++ " credentials=MOCK network=OFF writes=OFF"
  hFlush stdout
  setDpiAwareness
  runningRef <- newIORef True
  rendererReadyRef <- newIORef False
  hInstance <- getModuleHandle
  cursor <- loadCursor
  -- [IMPORT] made here (plain IORefs, nothing runs yet) so the window procedure can hand it the
  -- Esc key; the scan is started further down, once the chooser exists.
  importDialog <- newImportDialog
  wndProcPointer <- mkWndProc (menuWndProc runningRef rendererReadyRef importDialog)
  withWideString "OpenGirlLoginMenu" $ \classNameW ->
    -- [DEVBUILD 2026-12-13] the dev flavour's title says "development build, dev use only" (Release.windowTitle).
    withWideString (Release.windowTitle "OpenGirl") $ \titleW -> do
      -- Dark class backdrop (0x00BBGGRR): the window is shown before the renderer's first present, and a null
      -- brush left it blank white for 1-2 s (lane-S review 10-01).
      _ <- registerClassExBg (Just 0x00181414) (CS_HREDRAW .|. CS_VREDRAW)
        wndProcPointer hInstance cursor classNameW
      -- Windowed and centred on the primary monitor (owner 09-28), sized in
      -- 96-dpi units and scaled to the monitor; the layout and swapchain follow
      -- the live client rect, so resize and maximize work.
      hwnd <- createWindowCentered classNameW titleW 1280 800 hInstance
      if hwnd == nullPtr
        then do
          unregisterClass classNameW hInstance
          freeHaskellFunPtr wndProcPointer
          noGrants <$> visiblePreSessionFailure "The login menu window could not be created."
        else do
          setAppIcon hwnd hInstance
          showWindow hwnd SW_SHOW
          updateWindow hwnd
          -- [RECKIT] Bug 2 r2: a launch started minimized makes this first show a minimize
          -- (0x0 client -> a 1x1 swapchain -> VkInit 18/20 aborts). Restore before rendererInit.
          restoreBeforeVulkanInit hwnd (pumpMenuMessages runningRef)
          (_, _, clientW, clientH) <- getClientRect hwnd
          let viewW = max 1 clientW
              viewH = max 1 clientH
          initialized <- try $ alloca $ \configPointer -> do
            poke configPointer RendererConfig
              { rcWindowHandle = ptrToWordPtr hwnd
              , rcWidth = fromIntegral viewW
              , rcHeight = fromIntegral viewH
              , rcUseExternalSurface = False
              , rcVkSurfaceKHR = 0
              }
            rendererInit configPointer
          case (initialized :: Either SomeException ()) of
            Left _ -> do
              destroyWindow hwnd
              unregisterClass classNameW hInstance
              freeHaskellFunPtr wndProcPointer
              noGrants <$> visiblePreSessionFailure "The login menu could not start its graphics."
            Right () -> do
              -- [PHASE] crumbs for the menu process (see menuPhaseCell); a reopened chooser
              -- registers the same cell again (the engine's re-armed path).
              poke menuPhaseCell (60 :: Int)
              rendererRegisterCrashCrumbs menuPhaseCell nullPtr nullPtr 0 0
              writeIORef rendererReadyRef True
              -- This renderer belongs to the login phase. A successful choice
              -- closes it and launches a fresh in-world process with its own HUD.
              rendererSetEnginePanelVisible 0
              putStrLn "[LOGINMENU] pre-session debug-panels=OFF"
              savedTheme <- loadUiTheme
              savedScale <- loadUiScale
              rendererApplyTheme (fromIntegral savedTheme :: CInt)
              rendererSetUiScale (realToFrac savedScale)
              (logoHandle, logoId) <- loadMenuLogo launchDirectory
              -- [RELEASE] TPV-FIX item 7: the release line under the card, live and shot alike (a shot shows
              -- what a person sees).
              versionLabel <- Release.currentReleaseLabel
              -- [SUITE] launchNote: the `--suite` no-menu line beside it (empty otherwise; shots never have one).
              initialModel <- withLaunchNote launchNote . withVersionLabel versionLabel <$> case mode of
                LivePreSession _ legacySearch -> do
                  (storeState, legacyState) <- loadMenuData legacySearch
                  oauthRuntime <- detectOAuthProviderStates
                  applyPendingFailure pendingFailure (initialLoginMenuModel
                     (fromIntegral viewW) (fromIntegral viewH)
                     logoId storeState legacyState oauthRuntime)
                ShotPreSession shot -> do
                  seedShotEditorBuffers shot
                  pure (shotModel
                    (fromIntegral viewW) (fromIntegral viewH) logoId shot)
              shotOverlay <- makeShotOverlay hwnd mode
              let cleanup = do
                    writeIORef rendererReadyRef False
                    when (logoHandle /= 0) (rendererDestroyTexture logoHandle)
                    rendererShutdown
                    poke menuPhaseCell (61 :: Int)  -- [PHASE] menu renderer gone
                    destroyWindow hwnd
                    -- WM_DESTROY posted a WM_QUIT; left queued it would end
                    -- the reopened chooser on its first pump.
                    pumpMenuMessages runningRef
                    unregisterClass classNameW hInstance
                    freeHaskellFunPtr wndProcPointer
              -- [IMPORT] first launch: offer to bring things over from another viewer. The
              -- scan runs on a worker; the window shows only if something is found.
              -- Not when this chooser re-opened in the middle of a sign-in (Envy 11-18):
              -- see 'importOfferAtChooserStart'.
              let liveChooser = case mode of
                    LivePreSession _ _ -> True
                    ShotPreSession _ -> False
              when (importOfferAtChooserStart liveChooser pendingFailure)
                (openImportDialogFirstLaunch importDialog)
              outcome <- (case mode of
                  LivePreSession _ legacySearch ->
                    menuLoop hwnd runningRef importDialog legacySearch initialModel
                  ShotPreSession _ -> shotLoop hwnd runningRef shotOverlay initialModel)
                `finally` cleanup
              case (mode, outcome) of
                (ShotPreSession _, _) -> pure (ExitSuccess, [])
                (_, MenuCancelled) -> pure (ExitSuccess, [])
                -- The handoff marker rides along with every selector this menu
                -- spawns, and nothing else in the fleet carries it.  It is what
                -- buys the person a second try at the password; an unattended
                -- launcher never has it, so its refusal stays terminal.  The
                -- consent markers appear only after the person clicked Agree,
                -- and the viewer honours them only beside the handoff marker.
                (LivePreSession executablePath _, MenuSelectedProfile profileId grants) ->
                  withGrants grants <$> spawnViewer executablePath launchDirectory
                    (["--login-profile", T.unpack profileId, loginMenuHandoffFlag]
                      ++ loginConsentArgs grants)
                (LivePreSession executablePath _, MenuSelectedLegacy grants) ->
                  withGrants grants <$> spawnViewer executablePath launchDirectory
                    (["--legacy-login", loginMenuHandoffFlag] ++ loginConsentArgs grants)
  where
    withGrants grants exitCode = (exitCode, grants)
    noGrants exitCode = (exitCode, [] :: [LoginConsent])
#endif

#if !defined(mingw32_HOST_OS)
runPreSessionShot :: FilePath -> LoginMenuShot -> IO ExitCode
runPreSessionShot _ _ = pure (ExitFailure 1)
#endif


#if defined(mingw32_HOST_OS)

-- | The consent list is empty except on the retry after an Agree click.
data MenuOutcome
  = MenuCancelled
  | MenuSelectedProfile !Text ![LoginConsent]
  | MenuSelectedLegacy ![LoginConsent]

data FrameOutcome
  = KeepMenu !LoginMenuModel
  | FinishMenu !MenuOutcome
  | FinishMenuAfterPaint !LoginMenuModel !MenuOutcome

menuWndProc :: IORef Bool -> IORef Bool -> ImportDialog -> WNDPROC
menuWndProc runningRef rendererReadyRef importDialog hwnd message wParam lParam = do
  ready <- readIORef rendererReadyRef
  consumed <- if ready
    then rendererForwardWndProc hwnd message wParam lParam
    else pure 0
  case message of
    WM_CLOSE -> writeIORef runningRef False >> postQuitMessage >> pure 0
    WM_DESTROY -> writeIORef runningRef False >> postQuitMessage >> pure 0
    WM_SIZE -> do
      let width = loWord lParam
          height = hiWord lParam
      when (ready && width > 0 && height > 0) (rendererNotifyResize width height)
      pure 0
    WM_KEYDOWN | wParam == VK_ESCAPE -> do
      -- 2026-11-10 (review F5, same class): Esc while typing a name or password only leaves the
      -- field (ImGui got the key above); it used to close the viewer on the first press.
      typing <- if ready then (/= 0) <$> rendererImGuiWantsTextInput else pure False
      if typing
        then putStrLn "[ESC] login: text field, Esc only leaves it" >> hFlush stdout >> pure 0
        else do
          -- [IMPORT] Envy 11-14, C7: with the import window up, Esc closes ONLY that window ("not
          -- now", no marker) and never the viewer. No import window = Esc ends the chooser, as before.
          importTookIt <- importDialogEscape importDialog
          -- A HELD Esc auto-repeats (lParam bit 30 = the key was already down). The repeat of the
          -- press that just closed the import window must not end the viewer: only a fresh press does.
          let heldRepeat = testBit lParam 30
          if importTookIt || heldRepeat
            then pure 0
            else writeIORef runningRef False >> postQuitMessage >> pure 0
    _ | consumed /= 0 -> pure 0
      | otherwise -> defWindowProc hwnd message wParam lParam

menuLoop :: HWND -> IORef Bool -> ImportDialog -> [FilePath] -> LoginMenuModel -> IO MenuOutcome
menuLoop hwnd runningRef importDialog legacySearch firstModel = do
  -- [IMPORT] D1: the import window sizes itself from the chooser's height and the UI scale, so
  -- that its buttons are in view when it opens. The scale is read once, as the start-up does.
  uiScale <- loadUiScale
  let importOverlay = do
        (_, _, _, clientHeight) <- getClientRect hwnd
        importDialogFrame (fromIntegral (max 1 clientHeight)) uiScale importDialog
      -- [BETAGATE] the expiry / update line (or the update-only window), drawn last so it sits on top.
      betaOverlay = do
        (_, _, clientWidth, clientHeight) <- getClientRect hwnd
        BetaUpdate.betaMenuOverlay (fromIntegral (max 1 clientWidth)) (fromIntegral (max 1 clientHeight))
  go importOverlay betaOverlay firstModel
  where
    go importOverlay betaOverlay model = do
      pumpMenuMessages runningRef
      running <- readIORef runningRef
      if not running
        then pure MenuCancelled
        else do
          -- [IMPORT] the import window is modal over the chooser: while it is up, this frame's
          -- events go to it alone (a click that lands on the chooser behind it does nothing).
          importModal <- importDialogModal importDialog
          -- [BETAGATE] the update-only window outranks both: while it is up only it is drawn over the chooser and
          -- only it gets this frame's clicks (Install update now / Open the download page / Quit).
          betaModal <- BetaUpdate.betaMenuModal
          let overlay = if betaModal then betaOverlay else (++) <$> importOverlay <*> betaOverlay
          (frameModel, allEvents) <- drawMenuFrameWith hwnd overlay model
          leaveForBeta <- BetaUpdate.betaMenuEvents allEvents
          events <- if betaModal
            then pure []
            else if importModal
              then mapM_ (importDialogEvent importDialog) allEvents >> pure []
              else pure allEvents
          frameOutcome <- if leaveForBeta
            then pure (FinishMenu MenuCancelled)   -- Quit, or the installer was launched: this process ends
            else foldM (applyEvent legacySearch) (KeepMenu frameModel) events
          case frameOutcome of
            KeepMenu nextModel -> go importOverlay betaOverlay nextModel
            FinishMenu outcome -> pure outcome
            FinishMenuAfterPaint transitionModel outcome -> do
              -- Put the one-click confirmation on the swapchain before closing
              -- this short-lived process and handing off to the normal viewer.
              _ <- drawMenuFrame hwnd transitionModel
              pure outcome

shotLoop :: HWND -> IORef Bool -> IO [UICmd] -> LoginMenuModel -> IO MenuOutcome
shotLoop hwnd runningRef renderOverlay = go
  where
    go model = do
      pumpMenuMessages runningRef
      running <- readIORef runningRef
      if not running
        then pure MenuCancelled
        else do
          (frameModel, _) <- drawMenuFrameWith hwnd renderOverlay model
          -- Keep the offline fixture deterministic and leave enough time for
          -- capture-side focus injection before its fixed blink-catcher frame.
          threadDelay 16000
          go frameModel

drawMenuFrame :: HWND -> LoginMenuModel -> IO (LoginMenuModel, [UIEvent])
drawMenuFrame hwnd = drawMenuFrameWith hwnd (pure [])

drawMenuFrameWith :: HWND -> IO [UICmd] -> LoginMenuModel
                  -> IO (LoginMenuModel, [UIEvent])
drawMenuFrameWith hwnd renderOverlay model = do
  (_, _, clientWidth, clientHeight) <- getClientRect hwnd
  let width = fromIntegral (max 1 clientWidth)
      height = fromIntegral (max 1 clientHeight)
  dpiScale <- getSystemDpiScale
  let frameModel = model { lmWidth = width, lmHeight = height, lmDpiScale = dpiScale }
  rendererPrepareFrame
  rendererBeginFrame
  rendererClearDraws
  overlay <- renderOverlay
  let isPeople (BeginChild label _ _ _) = "##im_" `T.isPrefixOf` label || "##upload_" `T.isPrefixOf` label
      isPeople (BeginChildSpaced label _ _ _ _) = label == "##chat_scroll"
      isPeople (ListRow _ _ _) = True
      isPeople (Kit KitRow _ _ _ _ _) = True
      isPeople (Kit KitStatusBegin _ _ _ _ _) = True
      isPeople _ = False
      background = if any isPeople overlay
        then [SetWindowPosAlways 0 0, SetWindowSizeAlways width height, BeginWindow "##ui-pick-canvas", EndWindow]
        else renderPreSession (Right InteractiveMenu) frameModel
      -- The retained offline status replay follows its actual native client width.
      fitStatus (begin@(Kit KitStatusBegin _ _ _ _ _) : pos@(SetWindowPosAlways _ _) : SetWindowSizeAlways _ h : rest) =
        begin : pos : SetWindowSizeAlways width h : rest
      fitStatus commands = commands
  events <- submitUI (background ++ fitStatus overlay)
  rendererEndFrame
  pure (frameModel, events)

-- | Build screenshot-only overlay state.  The TP offer is injected through the
-- same GUI message router as live UDP/EQG delivery; Friends and P2P states use
-- the production panel renderers with synthetic in-memory records.  This
-- short-lived mode creates no socket, reads no credentials, and discards all
-- UI events.
makeShotOverlay :: HWND -> PreSessionMode -> IO (IO [UICmd])
-- Offline People capture uses the real panel renderer and discards all events.
-- No credential/store reads, networking, or alternate product implementation.
-- P1 native component gallery. Explicitly synthetic; no backend proof.
-- Input is a bounded public StatusSnapshot JSON record with an external
-- provenance manifest. This existing offline render loop discards all events.
makeShotOverlay hwnd (ShotPreSession (LoginShotStatus before path)) = do
  bytes <- BS.readFile path
  when (BS.length bytes > 16384) (ioError (userError "status snapshot exceeds16KiB"))
  snapshot <- either (ioError . userError) pure (eitherDecodeStrict' bytes :: Either String StatusSnapshot)
  scale <- loadUiScale
  let emit = if before then statusLegacyCommands else statusCommands
  pure $ do
    -- Native SB1 width probes must render at the actual client width, including
    -- resize. The former literal1440 hid narrow-menu overflow in shot fixtures.
    (_, _, clientWidth, _) <- getClientRect hwnd
    pure (emit scale (fromIntegral (max 1 clientWidth)) 35 snapshot)
makeShotOverlay _ (ShotPreSession LoginShotComponents) = do
  scale <- loadUiScale
  setInputBuf 31011 "Aurora"
  let residents =
        [("Aurora Vale","aurora.vale","AV",True)
        ,("Aurora Skye","aurora.skye","AS",True)
        ,("Aurora Linden","aurora.linden","AL",False)
        ,("Aurora Bloom","aurora.bloom","AB",False)
        ,("Aurora Night","aurora.night","AN",True)]
      rows = concat [identityRow (31100+i) name username initials (Just online) (i==0)
                    |(i,(name,username,initials,online))<-zip [0..] residents]
      (x,y,w,h) = if scale >= 1.5
        then let top=40*scale+10 in (60,top,1320,min 710 (790-top))
        else (200,74,1040,680)
      body = searchToolbar 31011 "Search people" 31020 31000
        ++ resultsHeader [(31030,"All",Just 5,True),(31031,"Online",Just 3,False)
                         ,(31032,"Friends",Just 1,False),(31033,"Nearby",Just 2,False)]
                         "5 synthetic results" 31040 "Sort: Name" [(0,"Name",True),(1,"Server order",False)]
        ++ [kit KitBodyBegin,kit KitListBegin,kit KitListHeading]
        ++ rows
        ++ [kit KitListEnd,kit KitDetailBegin]
        ++ detailIdentity "Aurora Vale" "aurora.vale" "AV" (Just True)
        ++ [Separator] ++ metadata "Status" "Online" ++ metadata "Born" "Fixture date"
        ++ componentText True "Shared geometry demonstration. All resident records in this image are synthetic."
        ++ [kit KitActionsBegin,actionButton 31200 "View Profile" primary (-1) 36
           ,actionButton 31201 "IM" secondary (-0.5) 36,SameLine
           ,actionButton 31202 "Add Friend" secondary (-1) 36
           ,actionButton 31204 "Offer teleport" link 0 28,SameLine
           ,actionButton 31205 "Pay" link 0 28,SameLine
           ,actionButton 31206 "Block" danger 0 28
           ,kit KitDetailEnd,kit KitBodyEnd,kit KitFooterBegin
           ,Kit KitFooterLabel 0 "Selected: Aurora Vale" 0 0 0]
        ++ paging 31400 31401 "1-5 received" False False
        ++ [kit KitFooterEnd]
      status = [Kit KitStatusBegin 0 "" scale 0 0,SetWindowPosAlways 0 0
               ,SetWindowSizeAlways 1440 0,BeginWindow "##components-status"
               ,Kit KitStatusButton 2029 "OpenGirl" 1 0 26
               ,Kit KitStatusSeparator 0 "" 0 0 0
               ,Kit KitStatusText 0 "P1 native layout fixture" 0 0 0
               ,Kit KitStatusText 0 "Live measurements unavailable" 0 0 0
               ,EndWindow,kit KitStatusEnd]
  pure (pure (status ++ [SetWindowPosAlways x y,SetWindowSizeAlways w h]
       ++ sharedWindow scale (PanelSpec.panelWindowCommand "PeopleSearch") body))
makeShotOverlay _ (ShotPreSession LoginShotPeople) = do
  scale <- loadUiScale
  state <- newPeopleSearchState
  now <- getCurrentTime
  let uid n="00000000-0000-4000-8000-00000000000"<>T.pack(show n)
      rows=[PeopleSearchResult(uid n) "Aurora" lastName online
           |(n,lastName,online)<-[(1,"Vale",True),(2,"Skye",True),(3,"Linden",False),(4,"Bloom",False),(5,"Night",True)]]
      facts=PM.emptyPeopleFacts{PM.pfCanAct=True,PM.pfOurAgent=Just(uid 9)}
      started=either (error.T.unpack) id (PM.beginPeopleQuery now (uid 8) "Aurora" 0 PM.emptyPeopleModel)
      (received,_)=PM.acceptPeopleReply (uid 8) rows started
      selected=PM.cachePeopleProfile (uid 1) (PM.PeopleProfile "" "Synthetic offline layout fixture. No backend proof or live actions.")
        received{PM.pmSelected=Just(uid 1)}
  writeIORef (pssModel state) selected
  setInputBuf 31011 "Aurora"
  pure $ do
    commands <- renderPeopleSearchWith scale facts state
    let (x,y,w,h) = if scale >= 1.5 then (100,30,1240,750) else (200,74,1040,680)
    pure (resizeFirstShotWindow w h (moveFirstShotWindow x y commands))
makeShotOverlay _ (ShotPreSession LoginShotChatHistory) = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsChatLogEnabled gs) False
  writeIORef (gsChatMessages gs) (Seq.fromList
    [ ChatMessage "Aurora Vale" "The history has vertical grain; the entry below is solid." 1 "19:10" ""
    , ChatMessage "Willow Reed" "A quiet painted-wood conversation." 1 "19:11" ""
    , ChatMessage "Aurora Vale" "These are synthetic offline messages." 1 "19:12" "" ])
  pure (resizeFirstShotWindow 1040 680 . moveFirstShotWindow 200 74 <$> renderChat gs)
makeShotOverlay _ (ShotPreSession LoginShotIMHistory) = do
  gs <- newGUIStateWith PanelSpec.defaultPanelState
  let key=BS.pack [0x30..0x3F]
      session=IMSession "Aurora Vale" (Seq.fromList
        [IMMessage "Aurora Vale" "The IM history uses the same vertical material role." "19:10" False
        ,IMMessage "You" "The message-entry field stays solid." "19:11" True]) False 0 False False False False False
  writeIORef (gsChatLogEnabled gs) False
  writeIORef (gsIMSessions gs) (Map.singleton key session)
  writeIORef (gsActiveIMTab gs) (Just key)
  pure (resizeFirstShotWindow 1040 680 . moveFirstShotWindow 200 74 <$> renderIM gs)
makeShotOverlay _ (ShotPreSession LoginShotTeleportOffer) = do
  guiState <- newGUIStateWith PanelSpec.defaultPanelState
  let senderKey = BS.pack [0x30 .. 0x3F]
      lureKey = BS.pack [0x50 .. 0x5F]
      shotLog line = putStrLn ("[TP-OFFER-SHOT] " ++ line)
  wireInstantMessage guiState shotLog shotLog senderKey lureKey
    "30313233-3435-3637-3839-3a3b3c3d3e3f"
    "AvatarName Resident" "Come join me at Tiki Lodge!" 22
  pure (renderNotificationModal guiState)
makeShotOverlay _ (ShotPreSession LoginShotTeleportFriends) = do
  guiState <- newGUIStateWith PanelSpec.defaultPanelState
  writeIORef (gsFriends guiState) (Map.fromList
    [ ("30313233-3435-3637-3839-3a3b3c3d3e3f", FriendInfo
        "AvatarName Resident" True 3 3)
    , ("50515253-5455-5657-5859-5a5b5c5d5e5f", FriendInfo
        "T'Pol Resident" False 1 1)
    ])
  pure $ do
    commands <- renderFriends guiState
    -- In place of Friends' own SetWindowSize (S3, 2026-11-04): a size prepended ahead of it would lose
    -- to it (the last SetNextWindowSize before Begin wins).
    pure (resizeFirstShotWindow 860 340 (moveFirstShotWindow 504 410 commands))
makeShotOverlay _ (ShotPreSession LoginShotTeleportFriendsEmpty) = do
  guiState <- newGUIStateWith PanelSpec.defaultPanelState
  pure $ do
    commands <- renderFriends guiState
    pure (resizeFirstShotWindow 860 340 (moveFirstShotWindow 504 410 commands))
makeShotOverlay _ (ShotPreSession LoginShotTeleportP2P) = do
  guiState <- newGUIStateWith PanelSpec.defaultPanelState
  let partnerKey = BS.pack [0x30 .. 0x3F]
      partnerId = "30313233-3435-3637-3839-3a3b3c3d3e3f"
      session = IMSession
        { isPartnerName = "AvatarName Resident"
        , isMessages = Seq.fromList
            [ IMMessage "AvatarName Resident" "Ready when you are." "09:41" False ]
        , isScrollBottom = False
        , isUnread = 0
        , isGroup = False
        , isWindowOpen = False
        , isTyping = False
        , isOurTyping = False
        , isMuted = False
        }
  writeIORef (gsFriends guiState)
    (Map.singleton partnerId (FriendInfo "AvatarName Resident" True 3 3))
  writeIORef (gsIMSessions guiState) (Map.singleton partnerKey session)
  writeIORef (gsActiveIMTab guiState) (Just partnerKey)
  pure (resizeFirstShotWindow 820 340 <$> renderIM guiState)
makeShotOverlay _ (ShotPreSession LoginShotTeleportP2PEmpty) = do
  guiState <- newGUIStateWith PanelSpec.defaultPanelState
  pure (renderIM guiState)
-- The first-launch import window over the chooser: the production pure renderer on synthetic
-- contents. No file is read, no worker starts, events are discarded.
makeShotOverlay hwnd (ShotPreSession LoginShotImport) = do
  scale <- loadUiScale
  pure $ do
    (_, _, _, clientHeight) <- getClientRect hwnd
    pure (renderImportDialog (fromIntegral (max 1 clientHeight)) scale ImportChoose (Just sampleImportScan)
      (let (sampleFound, sampleFree, sampleOwnPrefs) = sampleImportScan
       in defaultTicks sampleOwnPrefs sampleFound sampleFree) False Nothing)
-- [CAMGUIDE] the camera guide window as the first in-world UI build shows it (Show at launch ticked).
makeShotOverlay _ (ShotPreSession LoginShotCameraGuide) = pure (pure (CameraGuide.cameraGuideCmds True))
-- The window "Upload a model" with real files, led by a list of steps.
makeShotOverlay _ (ShotPreSession (LoginShotUpload steps)) = uploadShots steps
makeShotOverlay _ _ = pure (pure [])

resizeFirstShotWindow :: Float -> Float -> [UICmd] -> [UICmd]
resizeFirstShotWindow _ _ [] = []
resizeFirstShotWindow width height (SetWindowSize _ _ : rest) =
  SetWindowSizeAlways width height : rest
resizeFirstShotWindow width height (command : rest) =
  command : resizeFirstShotWindow width height rest

moveFirstShotWindow :: Float -> Float -> [UICmd] -> [UICmd]
moveFirstShotWindow _ _ [] = []
moveFirstShotWindow x y (SetWindowPos _ _ : rest) =
  SetWindowPosAlways x y : rest
moveFirstShotWindow x y (command : rest) =
  command : moveFirstShotWindow x y rest

applyEvent :: [FilePath] -> FrameOutcome -> UIEvent -> IO FrameOutcome
applyEvent _ finished@FinishMenu{} _ = pure finished
applyEvent _ pending@FinishMenuAfterPaint{} _ = pure pending
applyEvent legacySearch (KeepMenu model) event = case loginMenuActionForEvent model event of
  Nothing -> pure (KeepMenu model)
  Just action -> applyAction legacySearch model action

applyAction :: [FilePath] -> LoginMenuModel -> LoginMenuAction -> IO FrameOutcome
applyAction legacySearch model action = case action of
  SelectProfile profileId -> pure (FinishMenuAfterPaint
    (beginProfileLogin model profileId) (MenuSelectedProfile profileId []))
  SelectLegacy -> pure (FinishMenuAfterPaint
    (beginLegacyLogin model) (MenuSelectedLegacy []))
  -- The only place a consent is granted: this click.  It is recorded locally,
  -- then the same saved source is retried with the consent marker(s).
  AgreeLoginConsent -> case lmConsent model of
    Nothing -> pure (KeepMenu model)
    Just prompt -> do
      recordLoginConsent loginConsentLogPath (cpSource prompt) (cpConsent prompt)
      let grants = consentGrantsAfterAgree prompt
          cleared = model { lmConsent = Nothing }
      putStrLn $ "[LOGIN-CONSENT] person agreed to " ++ show (cpConsent prompt)
              ++ "; retrying source=" ++ renderRejectedSourceForLog (cpSource prompt)
              ++ " with " ++ unwords (loginConsentArgs grants)
      hFlush stdout
      case cpSource prompt of
        RejectedProfile profileId -> pure (FinishMenuAfterPaint
          (beginProfileLogin cleared profileId) (MenuSelectedProfile profileId grants))
        RejectedLegacy -> pure (FinishMenuAfterPaint
          (beginLegacyLogin cleared) (MenuSelectedLegacy grants))
        -- No saved source to retry.  Unreachable from the chooser, which
        -- only spawns profile and creds.txt logins.
        RejectedOtherSource -> pure (KeepMenu cleared
          { lmError = Just "Choose the account again to finish logging in." })
  DeclineLoginConsent -> do
    putStrLn "[LOGIN-CONSENT] person declined; back to the chooser, nothing sent"
    hFlush stdout
    pure (KeepMenu (declineLoginConsent model))
  -- One click = one request.  The code is checked here; a good one goes to
  -- the spawned viewer through a one-shot user-only file, never argv, and
  -- never into a log line.
  SubmitMfaCode -> case lmMfa model of
    Nothing -> pure (KeepMenu model)
    Just prompt -> do
      typed <- T.pack <$> getInputBuf loginMenuMfaCodeInputId
      case normaliseMfaCode typed of
        Left refusal -> pure (KeepMenu model { lmMfa = Just prompt { mpError = Just refusal } })
        Right code -> do
          setInputBuf loginMenuMfaCodeInputId ""
          let grants = mfaRetryGrants prompt
              cleared = model { lmMfa = Nothing }
              -- The file names the account the code is for, and the viewer
              -- reads it only for that account.
              retry = case mpSource prompt of
                RejectedProfile profileId -> Just (FinishMenuAfterPaint
                  (beginProfileLogin cleared profileId) (MenuSelectedProfile profileId grants))
                RejectedLegacy -> Just (FinishMenuAfterPaint
                  (beginLegacyLogin cleared) (MenuSelectedLegacy grants))
                -- Unreachable from the chooser, which only spawns profile and
                -- creds.txt logins.  No file is written for it.
                RejectedOtherSource -> Nothing
          case (retry, rejectedMfaCodeOwner (mpSource prompt)) of
            (Just next, Just owner) -> do
              handed <- writeMfaCodeFile loginMfaCodePath owner code
              case handed of
                Left storeError -> pure (KeepMenu model { lmMfa = Just prompt
                  { mpError = Just ("OpenGirl could not pass the code to the login: "
                                    <> T.pack (renderStoreError storeError)) } })
                Right () -> do
                  putStrLn $ "[LOGIN-MFA] sign-in code entered; retrying source="
                          ++ renderRejectedSourceForLog (mpSource prompt)
                  hFlush stdout
                  pure next
            _ -> pure (KeepMenu cleared
              { lmError = Just "Choose the account again to finish logging in." })
  CancelMfaCode -> do
    setInputBuf loginMenuMfaCodeInputId ""
    putStrLn "[LOGIN-MFA] person cancelled the sign-in code; back to the chooser, nothing sent"
    hFlush stdout
    pure (KeepMenu (cancelLoginMfa model))
  ExitLoginMenu -> pure (FinishMenu MenuCancelled)
  ShowManageAccounts -> clearEditorBuffers >> pure (KeepMenu model
    { lmScreen = ManageAccounts, lmError = Nothing })
  ShowChooser -> clearEditorBuffers >> pure (KeepMenu model
    { lmScreen = ChooseYourHat, lmError = Nothing })
  ShowAddAccount -> do
    -- [IMPORT] a login NAME brought over from another viewer starts the form (never a password)
    importedName <- readImportPrefill "."
    seedEditorBuffers importedName ""
    pure (KeepMenu model { lmScreen = AccountEditor AddAccount, lmError = Nothing })
  ShowImportLegacy -> do
    case lmLegacy model of
      Left legacyError -> pure (KeepMenu model
        { lmError = Just (T.pack (renderCredentialError legacyError)) })
      Right legacyResolved -> do
        let legacyFields = rcFields legacyResolved
            accountName = formatLoginAccountName
              (T.pack (cfFirst legacyFields)) (T.pack (cfLast legacyFields))
        seedEditorBuffers (T.unpack accountName) (cfPassword legacyFields)
        pure (KeepMenu model
          { lmScreen = AccountEditor ImportLegacyAccount, lmError = Nothing })
  ShowEditAccount profileId -> case currentStore model >>= findProfile profileId of
    Left message -> pure (KeepMenu model { lmError = Just message })
    Right profile -> do
      -- Editing never pre-fills the secret; blank means keep it.
      seedEditorBuffers
        (T.unpack (formatLoginAccountName (lpFirst profile) (lpLast profile))) ""
      pure (KeepMenu model
        { lmScreen = AccountEditor (EditAccount profileId), lmError = Nothing })
  ShowRemoveConfirmation profileId -> pure (KeepMenu model
    { lmScreen = ConfirmRemove profileId, lmError = Nothing })
  ConfirmProfileRemoval profileId -> case currentStore model of
    Left message -> pure (KeepMenu model { lmError = Just message })
    Right store -> do
      let updated = removeProfile profileId store
      written <- writeChooserStore model updated
      case written of
        Left storeError -> pure (KeepMenu model
          { lmError = Just (T.pack (renderStoreError storeError)) })
        Right () -> pure (KeepMenu model
          { lmStore = Right updated, lmScreen = ManageAccounts, lmError = Nothing })
  SaveAccountEditor -> saveEditor model
  ReloadMenuData -> do
    (storeState, legacyState) <- loadMenuData legacySearch
    pure (KeepMenu model
      { lmStore = storeState, lmLegacy = legacyState, lmError = Nothing })
  LaunchOAuthSetup provider -> do
    launched <- launchOAuthSetup provider
    pure (KeepMenu model { lmError = either Just (const Nothing) launched })

launchOAuthSetup :: OAuthProviderId -> IO (Either Text ())
launchOAuthSetup provider = do
  executablePath <- getExecutablePath
  let executableDirectory = takeDirectory executablePath
      scriptPath = executableDirectory </> oauthProviderSetupScript provider
  exists <- doesFileExist scriptPath
  if not exists
    then pure (Left ("Sign-in script is not installed beside the viewer: "
      <> T.pack (oauthProviderSetupScript provider)))
    else do
      -- Own console window via `start`, one shell string (see Viewer.Ellie.Providers.ellieSignInCommand);
      -- nothing waits for the sign-in, so no /wait. cmd returns at once: exit 0 = the window opened.
      launched <- try (do
          (_, _, _, ph) <- createProcess
            (shell (ellieSignInCommand scriptPath)) { cwd = Just executableDirectory }
          waitForProcess ph)
        :: IO (Either IOException ExitCode)
      pure $ case launched of
        Right ExitSuccess -> Right ()
        Right (ExitFailure code) -> Left ("Sign-in could not be launched (cmd exit " <> T.pack (show code) <> ").")
        Left _ -> Left "Sign-in could not be launched."

currentStore :: LoginMenuModel -> Either Text LoginProfileStore
currentStore model = case chooserStore model of
  Left storeError -> Left (T.pack (renderStoreError storeError))
  Right store -> Right store

-- | [ROW72] A save from the menu.  Over a store this user may not restrict
-- (see 'chooserStore') the old folder is moved aside first, kept and never
-- read; a refused move comes back as the line with the way out.
writeChooserStore :: LoginMenuModel -> LoginProfileStore -> IO (Either StoreError ())
writeChooserStore model store = case refusedStorePath model of
  Nothing -> writeProfileStore loginProfileStorePath store
  Just _ -> fmap (const ()) <$> saveOverRefusedStore loginProfileStorePath store

findProfile :: Text -> LoginProfileStore -> Either Text LoginProfile
findProfile profileId store = maybe
  (Left "Saved account no longer exists.")
  Right
  (find ((== profileId) . lpId) (lpsProfiles store))

saveEditor :: LoginMenuModel -> IO FrameOutcome
saveEditor model = case activeEditorIntent model of
  Just intent -> case currentStore model of
    Left message -> pure (KeepMenu model { lmError = Just message })
    Right store -> do
      accountName <- T.pack <$> getInputBuf loginMenuAccountInputId
      enteredPassword <- T.pack <$> getInputBuf loginMenuPasswordInputId
      let maybeOldId = case intent of
            EditAccount oldId -> Just oldId
            _ -> Nothing
      case upsertAccountProfile maybeOldId accountName enteredPassword store of
        Left message -> pure (KeepMenu model { lmError = Just message })
        Right (profile, updatedStore) -> do
          written <- writeChooserStore model updatedStore
          case written of
            Left storeError -> pure (KeepMenu model
              { lmError = Just (T.pack (renderStoreError storeError)) })
            Right () -> do
              clearEditorBuffers
              let updatedModel = model
                    { lmStore = Right updatedStore
                    , lmError = Nothing
                    }
                  transitionModel = beginProfileLogin updatedModel (lpId profile)
              pure (FinishMenuAfterPaint transitionModel
                (MenuSelectedProfile (lpId profile) []))
  Nothing -> pure (KeepMenu model)

activeEditorIntent :: LoginMenuModel -> Maybe EditorIntent
activeEditorIntent model = case lmScreen model of
  AccountEditor intent -> Just intent
  ChooseYourHat -> case chooserStore model of
    Right store | null (lpsProfiles store) -> Just AddAccount
    _ -> Nothing
  _ -> Nothing

-- | Reopen on the screen that can actually fix the refusal.  For a saved
-- account that means its editor, with the account name kept and the password
-- box empty: the person's next keystroke is the correction, and saving it
-- rewrites the stored secret before the retry goes out.  A rejected creds.txt
-- or an account that has since been removed falls back to the chooser -- same
-- red banner, just nowhere specific to put the cursor.
--
-- A refusal that needs the person's consent (Terms of Service, critical
-- message) opens on the grid's text with Agree / Decline instead.  Nothing is
-- resubmitted until they click Agree.
applyPendingFailure
  :: Maybe (LoginFailureNote, [LoginConsent]) -> LoginMenuModel -> IO LoginMenuModel
applyPendingFailure Nothing model = pure model
applyPendingFailure (Just (note, grantsCarried)) model
  | Just consent <- lfnConsent note = do
      clearEditorBuffers
      putStrLn $ "[LOGIN-CONSENT] showing " ++ show consent
              ++ " text (" ++ show (T.length (lfnMessage note)) ++ " chars); waiting for Agree/Decline"
      hFlush stdout
      pure (withLoginConsent (ConsentPrompt consent (lfnMessage note)
        (lfnSource note) grantsCarried) model)
  | lfnMfa note = do
      clearEditorBuffers
      setInputBuf loginMenuMfaCodeInputId ""
      putStrLn "[LOGIN-MFA] grid asked for the sign-in code; showing the code screen"
      hFlush stdout
      pure (withLoginMfa (MfaPrompt (lfnMessage note) (lfnSource note) grantsCarried Nothing) model)
applyPendingFailure (Just (note, _)) model = do
  let bannered = withLoginFailure (lfnMessage note) model
      rejectedProfile = case (lfnSource note, lmStore model) of
        (RejectedProfile profileId, Right store) ->
          find ((== profileId) . lpId) (lpsProfiles store)
        _ -> Nothing
  case rejectedProfile of
    Just profile -> do
      seedEditorBuffers
        (T.unpack (formatLoginAccountName (lpFirst profile) (lpLast profile))) ""
      pure bannered { lmScreen = AccountEditor (EditAccount (lpId profile)) }
    Nothing -> do
      clearEditorBuffers
      pure bannered

seedEditorBuffers :: String -> String -> IO ()
seedEditorBuffers accountName password = do
  setInputBuf loginMenuAccountInputId accountName
  setInputBuf loginMenuPasswordInputId password

clearEditorBuffers :: IO ()
clearEditorBuffers = seedEditorBuffers "" ""

loadMenuData
  :: [FilePath]
  -> IO ( Either StoreError LoginProfileStore
        , Either CredentialError ResolvedCredentials
        )
loadMenuData legacySearch = do
  store <- loadProfileStore loginProfileStorePath
  case store of
    Left (StoreAclFailure path) -> logRefusedStore path
    _ -> pure ()
  legacy <- readLegacyCredentialsSearch legacySearch
  pure (store, legacy)

shotModel :: Float -> Float -> Word64 -> LoginMenuShot -> LoginMenuModel
shotModel width height logo shot =
  let mockProfiles =
        [ LoginProfile "ellie-main" "Ellie Resident"
            "Ellie" "Resident" "mock-password-never-resolved" Nothing
        , LoginProfile "build-alt" "Build account"
            "Builder" "Resident" "mock-password-never-resolved" Nothing
        ]
      mockStore = LoginProfileStore
        loginProfileSchema (Just (LastUsedProfile "ellie-main")) mockProfiles
      noLegacy = Left (CredentialLegacyNotFound [])
      readyKeyring =
        [ OAuthProviderState provider OAuthRuntimeReady OAuthSignedIn
        | provider <- [minBound .. maxBound] ]
      missingKeyring =
        [ OAuthProviderState provider
            (OAuthRuntimeMissing
              "Ellie runtime not installed (Node.js and Codex CLI required.)") OAuthNotSignedIn
        | provider <- [minBound .. maxBound] ]
      emptyModel = initialLoginMenuModel width height logo
        (Right emptyProfileStore) noLegacy readyKeyring
      storedModel = initialLoginMenuModel width height logo
        (Right mockStore) noLegacy readyKeyring
      oauthMissingModel = initialLoginMenuModel width height logo
        (Right emptyProfileStore) noLegacy missingKeyring
  in case shot of
      LoginShotEmpty -> emptyModel
      LoginShotFilled -> emptyModel
      LoginShotStored -> storedModel
      LoginShotStarting -> beginProfileLogin storedModel "ellie-main"
      LoginShotEnterFocus -> emptyModel
      LoginShotTeleportOffer -> storedModel
      LoginShotTeleportFriends -> storedModel
      LoginShotTeleportFriendsEmpty -> storedModel
      LoginShotTeleportP2P -> storedModel
      LoginShotTeleportP2PEmpty -> storedModel
      LoginShotStatus _ _ -> emptyModel
      LoginShotComponents -> emptyModel
      LoginShotPeople -> emptyModel
      LoginShotChatHistory -> emptyModel
      LoginShotIMHistory -> emptyModel
      LoginShotOAuthMissing -> oauthMissingModel
      LoginShotImport -> emptyModel
      LoginShotCameraGuide -> emptyModel
      LoginShotUpload _ -> emptyModel
      -- The two-step sign-in screen as a stored account meets it.  No grid
      -- text: the screen shows its own fallback headline.
      LoginShotMfaCode -> withLoginMfa
        (MfaPrompt "" (RejectedProfile "ellie-main") [] Nothing) storedModel

seedShotEditorBuffers :: LoginMenuShot -> IO ()
seedShotEditorBuffers shot = case shot of
  LoginShotFilled -> seedEditorBuffers "Sample Avatar" "synthetic-password"
  LoginShotEnterFocus -> seedEditorBuffers "Sample Avatar" "synthetic-password"
  _ -> clearEditorBuffers

loadMenuLogo :: FilePath -> IO (TextureHandle, Word64)
loadMenuLogo launchDirectory = tryCandidates
  [ launchDirectory </> "assets" </> "opengirl_logo.png"
  , "assets" </> "opengirl_logo.png"
  , ".." </> "assets" </> "opengirl_logo.png"
  , ".." </> ".." </> "assets" </> "opengirl_logo.png"
  ]
  where
    tryCandidates [] = pure (0, 0)
    tryCandidates (path:rest) = do
      exists <- doesFileExist path
      if not exists
        then tryCandidates rest
        else do
          imageResult <- readImage path
          case imageResult of
            Left _ -> tryCandidates rest
            Right dynamicImage -> do
              let rgbaImage = convertRGBA8 dynamicImage
                  width = fromIntegral (imageWidth rgbaImage) :: Word32
                  height = fromIntegral (imageHeight rgbaImage) :: Word32
              VS.unsafeWith (imageData rgbaImage) $ \pixels -> do
                textureHandle <- rendererCreateTextureUI width height (castPtr pixels)
                imageId <- rendererTextureToImGuiId textureHandle
                pure (textureHandle, imageId)

pumpMenuMessages :: IORef Bool -> IO ()
pumpMenuMessages runningRef = alloca $ \messagePointer -> do
  let go = do
        available <- peekMessage messagePointer
        when available $ do
          message <- peek messagePointer
          when (msgMessage message == WM_QUIT) (writeIORef runningRef False)
          translateMessage messagePointer
          dispatchMessage messagePointer
          go
  go

spawnViewer :: FilePath -> FilePath -> [String] -> IO ExitCode
spawnViewer executablePath launchDirectory selectorArgs = do
  started <- try (createProcess
    (proc executablePath selectorArgs) { cwd = Just launchDirectory })
    :: IO (Either IOException (Maybe Handle, Maybe Handle,
         Maybe Handle, ProcessHandle))
  case started of
    Left _ -> do
      visiblePreSessionFailure "The viewer could not be started from the login menu."
    Right (_, _, _, processHandle) -> waitForProcess processHandle

visiblePreSessionFailure :: String -> IO ExitCode
visiblePreSessionFailure message = do
  putStrLn $ "[LoginMenu] terminal-error: " ++ message
  hFlush stdout
  showErrorMessage "OpenGirl - Login could not start" message
  pure (ExitFailure 1)

#endif
