{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | [SUITE] The OpenSuite window (@opengirl.exe --suite <suiteRoot>@), IO half: its own Win32 window and renderer,
-- the frame loop, and everything a click does (MENU_SPEC_r1 rules 4-11, 15-18, 21). The frame itself is
-- "Viewer.Suite.Render" (pure); the menu model and its rules are "Viewer.Suite.Menu" (pure).
--
-- It never signs in, opens no socket, and never reads or writes the viewer's own settings or window rect (rules 16,
-- 18): the only files it writes are @<suiteRoot>\\.suite\\settings.json@ (rules 15, 16). Each live button starts one
-- PowerShell script as an argv list with cwd @<suiteRoot>@ (rule 5) and watches its process (rules 8, 9, 21 Q3).
--
-- PIN class: the whole loop runs on the thread that owns the window and the renderer (PIN_RENDER, like the login
-- menu's loop in "Viewer.PreSession"); the frame build ('R.renderSuite') is FREE.
module Viewer.Suite.Run
  ( loadSuiteMenu
  , parseSuiteArgs
  , runSuite
  , suiteNoMenuLine
  ) where

import Viewer.LaunchManifest (maskUserPath)
import Data.List (dropWhileEnd, isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as T
import System.Exit (ExitCode (..))
import System.FilePath (normalise, (</>))

import qualified Viewer.SafeFile as SafeFile
import qualified Viewer.Suite.Menu as SM

#if defined(mingw32_HOST_OS)
import Codec.Picture (convertRGBA8, imageData, imageHeight, imageWidth, readImage)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, finally, try)
import Control.Monad (filterM, foldM, forM, unless, when)
import qualified Data.ByteString as BS
import Data.Char (isControl)
import Data.IORef
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import qualified Data.Vector.Storable as VS
import Foreign
import Foreign.C.String (CWString, withCWString)
import Foreign.C.Types (CInt (..))
import GHC.Clock (getMonotonicTime)
import System.Directory (doesDirectoryExist, getModificationTime, listDirectory)
import System.IO (Handle, IOMode (ReadMode), hFlush, stdout, withBinaryFile)

import Renderer.FFI
  ( rendererApplyTheme, rendererBeginFrame, rendererClearDraws, rendererCreateTextureUI, rendererDestroyTexture
  , rendererEndFrame, rendererForwardWndProc, rendererInit, rendererNotifyResize, rendererPrepareFrame
  , rendererRegisterCrashCrumbs, rendererSetEnginePanelVisible, rendererShutdown, rendererTextureToImGuiId )
import Renderer.Types (RendererConfig (..), TextureHandle)
import Viewer.ReplayProcess
  ( CreateProcess (..), NoWindowProcess, ProcessHandle, createProcess, getNoWindowExitCode, getProcessExitCode, proc
  , spawnNoWindow )
import qualified Viewer.Suite.Render as R
import Viewer.UIFFI (submitUI)
import Viewer.UITypes (UIEvent (..))
import Viewer.Win32
#endif

-- | The one line the launch screen shows when @--suite@ has no readable menu (MENU_SPEC "Launch").
suiteNoMenuLine :: Text
suiteNoMenuLine = "Start the Suite with Suite.bat"
{-# INLINE suiteNoMenuLine #-}

-- | @<suiteRoot>\\suite_menu.json@, decoded; 'Left' = no menu (missing, unreadable or not a menu).
loadSuiteMenu :: FilePath -> IO (Either Text SM.SuiteMenu)
loadSuiteMenu root = do
  bytes <- SafeFile.readStrict (root </> "suite_menu.json")
  pure (maybe (Left "suite_menu.json is missing or unreadable") SM.decodeMenu bytes)
{-# INLINE loadSuiteMenu #-}

-- | MENU_SPEC_r1 "Launch" + rule 10: @--suite <suiteRoot>@ and @--suite-reserve-bottom <px>@ out of argv, given
-- the LAUNCHER's cwd (a relative root resolves against it, not against the exe directory @main@ moves to).
-- Returns (the Suite request, argv without those flags). 'Nothing' = no @--suite@; @Just (Nothing, _)@ = @--suite@
-- with no root (= no menu). A missing or unreadable @<px>@ = 'Nothing' = rule 10's default. A trailing @"@ on the
-- root is dropped: Windows argv turns a quoted root ending in a backslash (@"C:\\x\\"@) into @C:\\x"@.
-- The rest of argv goes on to the launch classifier, so a Suite start without a menu reaches the normal launch
-- screen rather than an automated-launch refusal (any argv at all counts as automated there).
parseSuiteArgs :: FilePath -> [String] -> (Maybe (Maybe FilePath, Maybe Int), [String])
parseSuiteArgs launchCwd = go Nothing Nothing False []
  where
    go root reserve seen acc xs = case xs of
      [] -> (if seen then Just (root, reserve) else Nothing, reverse acc)
      ("--suite" : v : rest) | value v -> go (rootOf v) reserve True acc rest
      ("--suite" : rest) -> go root reserve True acc rest
      ("--suite-reserve-bottom" : v : rest) | value v -> go root (px v) seen acc rest
      ("--suite-reserve-bottom" : rest) -> go root reserve seen acc rest
      (x : rest) -> go root reserve seen (x : acc) rest
    value v = not ("--" `isPrefixOf` v)
    rootOf v = case dropWhileEnd (== '"') v of
      "" -> Nothing
      r -> Just (normalise (launchCwd </> r))
    px v = case reads v of
      [(n, "")] | n >= (0 :: Int) -> Just n
      _ -> Nothing
{-# INLINE parseSuiteArgs #-}

#if !defined(mingw32_HOST_OS)

runSuite :: FilePath -> Maybe Int -> SM.SuiteMenu -> IO ExitCode
runSuite _ _ _ = pure (ExitFailure 1)
{-# INLINE runSuite #-}

#else

------------------------------------------------------------------------------------------------------------
-- State the loop carries (Render reads a 'R.SuiteState' built from it every frame)

-- | A started powershell.exe: its own visible console (@console: true@), or a console with no window ('NoWindow').
data Child = Visible !ProcessHandle | NoWindow !NoWindowProcess

childExitCode :: Child -> IO (Maybe ExitCode)
childExitCode (Visible ph) = getProcessExitCode ph
childExitCode (NoWindow nw) = getNoWindowExitCode nw
{-# INLINE childExitCode #-}

-- | One started script.
data Proc = Proc
  { prRow       :: !Text                -- the row whose run line this is (lpRuns key)
  , prLog       :: !Text                -- the id suite.log names: the row, or the button that pressed it (start_here)
  , prHandle    :: !Child
  , prOutDir    :: !(Maybe FilePath)    -- rule 9: output_dir, substituted when it started
  , prMinimised :: !Bool                -- rule 21 Q3: this start minimised the window
  }

data Loop = Loop
  { lpGates       :: !SM.Gates
  , lpSettings    :: !SM.Settings
  , lpRuns        :: !(Map.Map Text R.RunStatus)
  , lpTicks       :: !(Map.Map Text [Bool])
  , lpProcs       :: ![Proc]
  , lpRefresh     :: !(Maybe Child)                         -- rule 4: start.ps1 -Gates while it runs
  , lpReap        :: ![ProcessHandle]                       -- Explorer windows (Show folder): reaped, never shown
  , lpPress       :: !(Maybe (Double, Text, SM.Row, SM.Action))   -- rule 17a: run at this time as <log id>, pressed until then
  , lpToast       :: !(Maybe (Double, Text))                -- rule 17b: until this time
  , lpNotice      :: !(Maybe Text)
  , lpClaudeOpen  :: !(Maybe SM.ClaudeSession)              -- rule 21 Q6, re-checked every second
  , lpClaudeAt    :: !Double
  , lpPersona     :: !(Map.Map Text (TextureHandle, Word64)) -- by theme id, loaded on first use; (0, 0) = none
  , lpThemeShown  :: !Int                                   -- the engine theme last applied (-1 = none yet)
  }

-- | What never changes while the window is up.
data Env = Env
  { evRoot    :: !FilePath
  , evRootT   :: !Text
  , evReserve :: !(Maybe Int)       -- --suite-reserve-bottom
  , evMenu    :: !SM.SuiteMenu
  , evHwnd    :: !HWND
  }

suiteDir :: Env -> FilePath
suiteDir env = evRoot env </> ".suite"
{-# INLINE suiteDir #-}

------------------------------------------------------------------------------------------------------------
-- The window

suitePhaseCell :: IO (Ptr Int)
suitePhaseCell = do
  p <- mallocBytes (sizeOf (undefined :: Int))
  poke p (70 :: Int)
  pure p
{-# INLINE suitePhaseCell #-}

-- | Open the Suite window maximised on the work area (rule 18), run it until it is closed, then tear it down.
-- Scripts it started keep running.
runSuite :: FilePath -> Maybe Int -> SM.SuiteMenu -> IO ExitCode
{-# INLINE runSuite #-}
runSuite root reserve menu = do
  putStrLn ("[SUITE] window root=" ++ maskUserPath root ++ " reserve=" ++ maybe "default" show reserve)
  hFlush stdout
  setDpiAwareness
  runningRef <- newIORef True
  readyRef <- newIORef False
  hInstance <- getModuleHandle
  cursor <- loadCursor
  wndProcPointer <- mkWndProc (suiteWndProc runningRef readyRef)
  withWideString "OpenGirlSuite" $ \classW ->
    withWideString (T.unpack (SM.smTitle menu)) $ \titleW -> do
      _ <- registerClassExBg (Just 0x00181414) (CS_HREDRAW .|. CS_VREDRAW) wndProcPointer hInstance cursor classW
      hwnd <- createWindowCentered classW titleW 1280 800 hInstance
      if hwnd == nullPtr
        then do
          unregisterClass classW hInstance
          freeHaskellFunPtr wndProcPointer
          failed "The OpenSuite window could not be created."
        else do
          setAppIcon hwnd hInstance
          -- Rule 18: maximised every launch. A launch started minimised turns the first show into a minimise
          -- (Bug 2 r2): restore before Vulkan, then maximise again.
          showWindow hwnd SW_SHOWMAXIMIZED
          updateWindow hwnd
          restoreBeforeVulkanInit hwnd (pump runningRef)
          showWindow hwnd SW_SHOWMAXIMIZED
          pump runningRef
          (_, _, cw, ch) <- getClientRect hwnd
          initialized <- try $ alloca $ \cfg -> do
            poke cfg RendererConfig
              { rcWindowHandle = ptrToWordPtr hwnd, rcWidth = fromIntegral (max 1 cw)
              , rcHeight = fromIntegral (max 1 ch), rcUseExternalSurface = False, rcVkSurfaceKHR = 0 }
            rendererInit cfg
          case (initialized :: Either SomeException ()) of
            Left _ -> do
              destroyWindow hwnd
              unregisterClass classW hInstance
              freeHaskellFunPtr wndProcPointer
              failed "OpenSuite could not start its graphics."
            Right () -> do
              cell <- suitePhaseCell
              rendererRegisterCrashCrumbs cell nullPtr nullPtr 0 0
              writeIORef readyRef True
              rendererSetEnginePanelVisible 0
              let env = Env root (T.pack root) reserve menu hwnd
              (gates, settings) <- readGatesAndSettings env
              now <- getMonotonicTime
              let lp0 = Loop
                    { lpGates = gates, lpSettings = settings, lpRuns = Map.empty, lpTicks = Map.empty
                    , lpProcs = [], lpRefresh = Nothing, lpReap = [], lpPress = Nothing, lpToast = Nothing
                    , lpNotice = Nothing, lpClaudeOpen = Nothing, lpClaudeAt = now - 1, lpPersona = Map.empty
                    , lpThemeShown = -1 }
              lastRef <- newIORef lp0
              let cleanup = do
                    writeIORef readyRef False
                    lastLp <- readIORef lastRef
                    mapM_ (\(h, _) -> when (h /= 0) (rendererDestroyTexture h)) (Map.elems (lpPersona lastLp))
                    rendererShutdown
                    poke cell (71 :: Int)
                    destroyWindow hwnd
                    pump runningRef
                    unregisterClass classW hInstance
                    freeHaskellFunPtr wndProcPointer
              suiteLoop env runningRef lastRef lp0 `finally` cleanup
              putStrLn "[SUITE] window closed"
              hFlush stdout
              dockAtExit env
              pure ExitSuccess
  where
    {-# INLINE failed #-}
    failed msg = do
      putStrLn ("[SUITE] terminal-error: " ++ msg)
      hFlush stdout
      showErrorMessage "OpenSuite could not start" msg
      pure (ExitFailure 1)

suiteWndProc :: IORef Bool -> IORef Bool -> WNDPROC
suiteWndProc runningRef readyRef hwnd message wParam lParam = do
  ready <- readIORef readyRef
  consumed <- if ready then rendererForwardWndProc hwnd message wParam lParam else pure 0
  case message of
    WM_CLOSE -> writeIORef runningRef False >> postQuitMessage >> pure 0
    WM_DESTROY -> writeIORef runningRef False >> postQuitMessage >> pure 0
    WM_SIZE -> do
      let w = loWord lParam
          h = hiWord lParam
      when (ready && w > 0 && h > 0) (rendererNotifyResize w h)
      pure 0
    -- No Esc-to-quit here: a stray Esc must not close the Suite while a script it started runs.
    _ | consumed /= 0 -> pure 0
      | otherwise -> defWindowProc hwnd message wParam lParam

pump :: IORef Bool -> IO ()
pump runningRef = alloca $ \mp -> do
  let go = do
        available <- peekMessage mp
        when available $ do
          m <- peek mp
          when (msgMessage m == WM_QUIT) (writeIORef runningRef False)
          translateMessage mp
          dispatchMessage mp
          go
  go

------------------------------------------------------------------------------------------------------------
-- The loop

suiteLoop :: Env -> IORef Bool -> IORef Loop -> Loop -> IO ()
suiteLoop env runningRef lastRef = go
  where
    go lp0 = do
      pump runningRef
      running <- readIORef runningRef
      writeIORef lastRef lp0
      when running $ do
        now <- getMonotonicTime
        lp1 <- tick env now lp0
        iconic <- isIconic (evHwnd env)
        (_, _, cw, ch) <- getClientRect (evHwnd env)
        if iconic || cw <= 0 || ch <= 0
          then threadDelay 50000 >> go lp1    -- minimised (rule 21 Q3): no frame, processes still watched
          else do
            (lp2, st) <- frameState env now cw ch lp1
            rendererPrepareFrame
            rendererBeginFrame
            rendererClearDraws
            events <- submitUI (R.renderSuite st)
            rendererEndFrame
            lp3 <- foldM (onEvent env) lp2 events
            go lp3

-- | Everything time-driven: finished processes (rules 8, 9, Q3), the Refresh run (rule 4), the pending press
-- (rule 17a), the toast (17b), the Claude Code window check (Q6).
tick :: Env -> Double -> Loop -> IO Loop
tick env now lp0 = do
  lp1 <- reapProcs env lp0
  lp2 <- case lpRefresh lp1 of
    Nothing -> pure lp1
    Just ch -> childExitCode ch >>= \e -> case e of
      Nothing -> pure lp1
      Just code -> do
        (g, s) <- readGatesAndSettings env
        pure lp1 { lpRefresh = Nothing, lpGates = g, lpSettings = s
                 , lpNotice = case code of
                     ExitSuccess -> Nothing
                     ExitFailure n -> Just ("start.ps1 -Gates: exit " <> T.pack (show n)) }
  reaped <- filterM (fmap (not . isJust) . getProcessExitCode) (lpReap lp2)
  let lp3 = lp2 { lpReap = reaped
                , lpToast = case lpToast lp2 of
                    Just (until', _) | now >= until' -> Nothing
                    t -> t }
  lp4 <- case lpPress lp3 of
    Just (at, lid, r, a) | now >= at -> startActionAs env lp3 { lpPress = Nothing } lid r a
    _ -> pure lp3
  if now - lpClaudeAt lp4 < 1
    then pure lp4
    else do
      cs <- claudeSessionLive env
      pure lp4 { lpClaudeOpen = cs, lpClaudeAt = now }

reapProcs :: Env -> Loop -> IO Loop
reapProcs env lp = do
  polled <- forM (lpProcs lp) $ \p -> (,) p <$> childExitCode (prHandle p)
  let still = [p | (p, Nothing) <- polled]
      done = [(p, c) | (p, Just c) <- polled]
  runs <- foldM finish (lpRuns lp) done
  pure lp { lpProcs = still, lpRuns = runs }
  where
    finish runs (p, ec) = do
      let code = case ec of
            ExitSuccess -> 0
            ExitFailure n -> n
          row = SM.findRow (evMenu env) (prRow p)
      summary <- maybe (pure Nothing) (\d -> summaryLine d (row >>= SM.rowSummaryGlob)) (prOutDir p)
      -- Q3: restore the window this start minimised; if the person already restored it, leave it.
      when (prMinimised p) $ do
        iconic <- isIconic (evHwnd env)
        when iconic (showWindow (evHwnd env) SW_RESTORE)
      putStrLn ("[SUITE] row=" ++ T.unpack (prLog p) ++ " exit=" ++ show code)
      hFlush stdout
      -- Rule 9 (SM.quietExit): a clean exit shows nothing unless the row names a meaning for 0 or has an output
      -- folder (the Claude Code rows name only their failures: their script returns once the window is up, rule 14);
      -- any other exit shows its meaning, else "exit N".
      let quiet = SM.quietExit row code
      pure (if quiet then Map.delete (prRow p) runs else Map.insert (prRow p) (R.RunDone code summary) runs)

frameState :: Env -> Double -> Int32 -> Int32 -> Loop -> IO (Loop, R.SuiteState)
frameState env _now cw ch lp0 = do
  let menu = evMenu env
      theme = SM.settingsTheme (SM.smThemePicker menu) (lpSettings lp0)
      engineTheme = SM.themeEngineIndex theme
  when (engineTheme /= lpThemeShown lp0) (rendererApplyTheme (fromIntegral engineTheme :: CInt))
  (persona, lp1) <- personaFor env theme lp0 { lpThemeShown = engineTheme }
  dpi <- getSystemDpiScale
  let reservePx = SM.reserveBottomPx (evReserve env) (fromIntegral ch)
      st = R.SuiteState
        { R.ssMenu = menu, R.ssGates = lpGates lp1, R.ssSettings = lpSettings lp1
        , R.ssClientW = fromIntegral cw, R.ssClientH = fromIntegral ch, R.ssReserve = fromIntegral reservePx
        , R.ssDpi = dpi, R.ssPersonaTex = persona, R.ssRuns = lpRuns lp1, R.ssTicks = lpTicks lp1
        , R.ssPressed = (\(_, _, r, _) -> SM.rowId r) <$> lpPress lp1
        , R.ssClaudeOpen = isJust (lpClaudeOpen lp1)
        , R.ssToast = snd <$> lpToast lp1, R.ssNotice = lpNotice lp1 }
  pure (lp1, st)

------------------------------------------------------------------------------------------------------------
-- Clicks

onEvent :: Env -> Loop -> UIEvent -> IO Loop
onEvent env lp ev = case ev of
  ButtonClicked w -> maybe (pure lp) (onHit env lp) (R.hitFromId (evMenu env) w)
  CheckboxToggled w b -> case R.hitFromId (evMenu env) w of
    Just (R.HitOption r k) ->
      pure lp { lpTicks = Map.alter (Just . setAt k b . fromMaybe []) r (lpTicks lp) }
    _ -> pure lp
  _ -> pure lp
  where
    setAt k b xs = take k (xs ++ repeat False) ++ [b] ++ drop (k + 1) xs

onHit :: Env -> Loop -> R.SuiteHit -> IO Loop
onHit env lp hit = case hit of
  R.HitRow rid -> case SM.findRow menu rid of
    Nothing -> pure lp
    Just r -> case SM.rvAction (SM.rowView (SM.smDefaultGreyed menu) (lpGates lp) r) of
      Nothing -> pure lp                                  -- greyed: nothing to run (rule 3)
      Just a -> startAction env lp r a
  R.HitOption _ _ -> pure lp
  R.HitToggle tid -> case [t | s <- SM.smSections menu, t <- SM.secToggles s, SM.tgId t == tid] of
    (t : _) -> saveSettings env lp (SM.settingsSetToggle tid (not (SM.settingsToggle (lpSettings lp) t)) (lpSettings lp))
    [] -> pure lp
  R.HitTheme oid -> case SM.smThemePicker menu of
    Just p -> saveSettings env lp (SM.settingsSetTheme p oid (lpSettings lp))
    Nothing -> pure lp
  R.HitStartHere -> case SM.smStartHere menu of
    Nothing -> pure lp
    Just sh -> do
      open <- claudeSessionLive env
      now <- getMonotonicTime
      case open of
        Just cs -> do                                     -- rule 17 (b)
          focusClaude cs
          _ <- setClipboardText (T.unpack (SM.shClipboard sh))
          pure lp { lpClaudeOpen = open, lpClaudeAt = now, lpToast = Just (now + 6, SM.shToast sh) }
        Nothing -> case SM.startHereAction menu (lpGates lp) sh of   -- rule 17 (a)
          Just (r, a) | isJust (lpPress lp) -> pure lp { lpClaudeOpen = Nothing }
                      | otherwise ->
                          pure lp { lpClaudeOpen = Nothing, lpClaudeAt = now
                                  , lpPress = Just ( now + fromIntegral (max 0 (SM.shPressMs sh)) / 1000
                                                   , SM.shId sh, r, a ) }
          Nothing -> pure lp
  R.HitShowFolder rid -> do
    se <- substEnv env lp Nothing
    case SM.findRow menu rid >>= SM.rowOutputDir of
      Nothing -> pure lp
      Just raw -> case SM.substitute se raw of
        Left _ -> pure lp
        Right dir -> do
          SafeFile.createDirectoryIfMissing (T.unpack dir)
          started <- try (createProcess (proc "explorer.exe" [T.unpack (winPath dir)]))
          pure $ case started :: Either IOException (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle) of
            Right (_, _, _, ph) -> lp { lpReap = ph : lpReap lp }
            Left _ -> lp
  R.HitRefresh
    | isJust (lpRefresh lp) -> pure lp
    | otherwise -> case SM.scriptArgv (evRootT env) "start.ps1" ["-Gates"] of
        Left why -> pure lp { lpNotice = Just why }
        Right argv -> do
          started <- spawnPowerShell env False argv
          pure $ case started of
            Right ch -> lp { lpRefresh = Just ch }
            Left why -> lp { lpNotice = Just why }
  where
    menu = evMenu env

-- | Rules 5-8 and 21 Q3: pick a file when the row asks (cancel = no run), substitute, refuse or start.
startAction :: Env -> Loop -> SM.Row -> SM.Action -> IO Loop
startAction env lp r = startActionAs env lp (SM.rowId r) r

-- | 'startAction' that names @lid@ in suite.log: rule 17a's "New here?" runs the claude row's action, shows on the
-- claude row, and logs as start_here.
startActionAs :: Env -> Loop -> Text -> SM.Row -> SM.Action -> IO Loop
startActionAs env lp lid r a
  | Map.lookup rid (lpRuns lp) == Just R.RunRunning = pure lp          -- rule 8: disabled while it runs
  | otherwise = do
      picked <- case SM.acPick a of
        Nothing -> pure (Just Nothing)
        Just pk -> do
          se0 <- substEnv env lp Nothing
          let startDir = either (const Nothing) (Just . T.unpack . winPath) . SM.substitute se0 =<< SM.pkStartDir pk
              pat = T.unpack (SM.pkFilter pk)
          chosen <- openFileDialogIn (evHwnd env) (T.unpack (SM.rowLabel r)) (pat ++ "\0" ++ pat ++ "\0") startDir
          pure (Just . T.pack <$> chosen)
      case picked of
        Nothing -> pure lp                                              -- rule 7: cancel = no run
        Just p -> do
          se <- substEnv env lp p
          let ticks = Map.findWithDefault [] rid (lpTicks lp)
          case ( SM.substituteAll se (SM.optionArgs a ticks)
               , traverse (SM.substitute se) (SM.rowOutputDir r) ) of
            (Left name, _) -> refuse (unknown name)
            (_, Left name) -> refuse (unknown name)
            (Right args, Right outDir) -> case SM.scriptArgv (evRootT env) (SM.acScript a) args of
              Left why -> refuse why
              Right argv -> do
                started <- spawnPowerShell env (SM.acConsole a) argv
                case started of
                  Left why -> refuse why
                  Right ph -> do
                    let minimise = SM.rowMinimise r
                    when minimise (showWindow (evHwnd env) swMinimize)
                    putStrLn ("[SUITE] row=" ++ T.unpack lid ++ via ++ " started script=" ++ T.unpack (SM.acScript a))
                    hFlush stdout
                    pure lp { lpRuns = Map.insert rid R.RunRunning (lpRuns lp)
                            , lpProcs = Proc rid lid ph (T.unpack . winPath <$> outDir) minimise : lpProcs lp }
  where
    rid = SM.rowId r
    via = if lid == rid then "" else " (runs row " ++ T.unpack rid ++ ")"
    refuse why = do
      putStrLn ("[SUITE] row=" ++ T.unpack lid ++ via ++ " refused: " ++ T.unpack why)
      hFlush stdout
      pure lp { lpRuns = Map.insert rid (R.RunRefused why) (lpRuns lp) }
    unknown name = "Not started: ${" <> name <> "} has no value yet (press Refresh)."

-- | Rule 5: @powershell.exe@ with the argv list, cwd @<suiteRoot>@; @console: true@ = its own visible console,
-- @false@ = a console with NO window (CREATE_NO_WINDOW, 'spawnNoWindow'): the script runs and nothing flashes.
-- Never DETACHED: a detached powershell.exe exits 0 and runs nothing (the 12-15 button run on the real exe), which
-- is how every console:false row, and Refresh, used to do nothing. suite-nowindow-selftest holds both facts.
spawnPowerShell :: Env -> Bool -> [Text] -> IO (Either Text Child)
spawnPowerShell env console argv
  | console = do
      started <- try (createProcess (proc "powershell.exe" args) { cwd = Just root, create_new_console = True })
      pure $ case started :: Either IOException (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle) of
        Right (_, _, _, ph) -> Right (Visible ph)
        Left e -> Left ("Not started: " <> T.pack (show e))
  | otherwise = do
      started <- try (spawnNoWindow (Just root) "powershell.exe" args)
      pure $ case started :: Either IOException NoWindowProcess of
        Right nw -> Right (NoWindow nw)
        Left e -> Left ("Not started: " <> T.pack (show e))
  where
    root = evRoot env
    args = map T.unpack argv

swMinimize :: Int32
swMinimize = 6
{-# INLINE swMinimize #-}

-- | Forward slashes from the menu's paths ("${suiteRoot}/captures") as Windows separators, for Explorer and the
-- file dialog.
winPath :: Text -> Text
winPath = T.map (\c -> if c == '/' then '\\' else c)
{-# INLINE winPath #-}

------------------------------------------------------------------------------------------------------------
-- Files

-- | Rule 3 + 15 + 16: @gates.json@ and @settings.json@, read at start and on Refresh. Missing = empty.
readGatesAndSettings :: Env -> IO (SM.Gates, SM.Settings)
readGatesAndSettings env = do
  g <- SafeFile.readStrict (suiteDir env </> "gates.json")
  s <- SafeFile.readStrict (suiteDir env </> "settings.json")
  pure (maybe SM.noGates SM.decodeGates g, SM.decodeSettings (fromMaybe BS.empty s))

-- | Rules 15 / 16: the whole object, unknown keys kept, written to @settings.json.tmp@ then renamed over.
saveSettings :: Env -> Loop -> SM.Settings -> IO Loop
saveSettings env lp s = do
  let path = suiteDir env </> "settings.json"
      tmp = path ++ ".tmp"
  r <- try $ do
    SafeFile.createDirectoryIfMissing (suiteDir env)
    SafeFile.writeLazy "suite.settings" tmp (SM.encodeSettings s)
    SafeFile.renameReplace tmp path
  case r :: Either SomeException () of
    Right () -> pure lp { lpSettings = s }
    Left e -> do
      putStrLn ("[SUITE] settings.json not written: " ++ show e)
      hFlush stdout
      pure lp { lpSettings = s }     -- this session still follows the click; the next launch reads the old file

-- | Rules 6 + 11 for this frame (the client rect in screen pixels, the strip height).
substEnv :: Env -> Loop -> Maybe Text -> IO SM.SubstEnv
substEnv env lp picked = do
  (_, _, cw, ch) <- getClientRect (evHwnd env)
  (sx, sy) <- clientOrigin (evHwnd env)
  let reservePx = SM.reserveBottomPx (evReserve env) (fromIntegral ch)
  pure SM.SubstEnv
    { SM.seSuiteRoot = evRootT env, SM.sePicked = picked
    , SM.seWinRect = Just (fromIntegral sx, fromIntegral sy, fromIntegral cw, fromIntegral ch)
    , SM.seReserveBottom = Just reservePx, SM.sePaths = SM.gPaths (lpGates lp) }

-- | Rule 9: the first line of the newest file matching @glob@ under @dir@ (segments split on / or \\; @*@ and
-- @?@ inside a segment). A file that is not text (a capture) gives its name instead of bytes.
summaryLine :: FilePath -> Maybe Text -> IO (Maybe Text)
summaryLine _ Nothing = pure Nothing
summaryLine dir (Just glob) = do
  found <- try (expand dir (filter (not . T.null) (T.split (\c -> c == '/' || c == '\\') glob)))
  case found :: Either IOException [FilePath] of
    Left _ -> pure Nothing
    Right [] -> pure Nothing
    Right paths -> do
      stamped <- forM paths $ \p -> do
        t <- try (getModificationTime p)
        pure (either (const Nothing) Just (t :: Either IOException UTCTime), p)
      case reverse (sortOn fst [(t, p) | (Just t, p) <- stamped]) of
        [] -> pure Nothing
        ((_, newest) : _) -> do
          bytes <- try (withBinaryFile newest ReadMode (`BS.hGetSome` 4096))
          pure $ Just $ case bytes :: Either IOException BS.ByteString of
            Right b | not (BS.elem 0 b), Right t <- TE.decodeUtf8' (BS.take 4000 b)
                    , let l = T.strip (T.takeWhile (\c -> c /= '\n' && c /= '\r') t)
                    , not (T.null l), not (T.any isControl l) -> T.take 200 l
            _ -> T.pack (lastSegment newest)
  where
    expand base [] = pure [base]
    expand base [seg] = do
      names <- listDirectory base
      filterExisting (doesDirectoryExist' False) [base </> n | n <- names, globMatch (T.unpack seg) n]
    expand base (seg : rest) = do
      names <- listDirectory base
      dirs <- filterExisting (doesDirectoryExist' True) [base </> n | n <- names, globMatch (T.unpack seg) n]
      concat <$> mapM (\d -> either (const []) id <$> (try (expand d rest) :: IO (Either IOException [FilePath]))) dirs
    doesDirectoryExist' wantDir p = (== wantDir) <$> doesDirectoryExist p
    filterExisting p xs = concat <$> mapM (\x -> (\ok -> [x | ok]) <$> p x) xs
    lastSegment = reverse . takeWhile (\c -> c /= '\\' && c /= '/') . reverse

globMatch :: String -> String -> Bool
globMatch pat name = go (map lower pat) (map lower name)
  where
    lower c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c
    go [] [] = True
    go ('*' : ps) s = any (go ps) (suffixes s)
    go ('?' : ps) (_ : s) = go ps s
    go (p : ps) (c : s) = p == c && go ps s
    go _ _ = False
    suffixes s = s : case s of
      [] -> []
      (_ : t) -> suffixes t

------------------------------------------------------------------------------------------------------------
-- Persona (rule 21 Q1)

-- | This theme's picture as an ImGui texture id; 0 = none (the frame only). Loaded once per theme.
personaFor :: Env -> Text -> Loop -> IO (Word64, Loop)
personaFor env theme lp = case Map.lookup theme (lpPersona lp) of
  Just (_, tid) -> pure (tid, lp)
  Nothing -> do
    loaded <- case SM.smPersona (evMenu env) >>= lookup theme . SM.psArt of
      Nothing -> pure (0, 0)
      Just rel -> loadTexture (evRoot env </> T.unpack (winPath rel))
    pure (snd loaded, lp { lpPersona = Map.insert theme loaded (lpPersona lp) })

loadTexture :: FilePath -> IO (TextureHandle, Word64)
loadTexture path = do
  exists <- SafeFile.doesFileExist path
  if not exists
    then pure (0, 0)
    else do
      decoded <- readImage path
      case decoded of
        Left _ -> pure (0, 0)
        Right img -> do
          let rgba = convertRGBA8 img
          VS.unsafeWith (imageData rgba) $ \pixels -> do
            h <- rendererCreateTextureUI (fromIntegral (imageWidth rgba)) (fromIntegral (imageHeight rgba))
                   (castPtr pixels)
            tid <- rendererTextureToImGuiId h
            pure (h, tid)

------------------------------------------------------------------------------------------------------------
-- Claude Code window (rule 21 Q6)

-- | Running iff @claude_session.json@ parses AND its pid is alive AND that process started in the same UTC second
-- as @started_utc@ (a crash leaves the file; pid reuse is caught by the start time).
claudeSessionLive :: Env -> IO (Maybe SM.ClaudeSession)
claudeSessionLive env = do
  bytes <- SafeFile.readStrict (suiteDir env </> "claude_session.json")
  case bytes >>= SM.decodeClaudeSession of
    Nothing -> pure Nothing
    Just cs -> do
      started <- processStartUtc (SM.csPid cs)
      pure $ if fmap (T.take 19) started == Just (T.take 19 (SM.csStartedUtc cs)) then Just cs else Nothing

-- | A live process's start time, @yyyy-MM-ddTHH:mm:ssZ@ (UTC, truncated to the second); 'Nothing' if it has exited
-- or cannot be opened.
processStartUtc :: Int -> IO (Maybe Text)
processStartUtc pid
  | pid <= 0 = pure Nothing
  | otherwise = do
      h <- c_OpenProcess 0x1000 0 (fromIntegral pid)          -- PROCESS_QUERY_LIMITED_INFORMATION
      if h == nullPtr
        then pure Nothing
        else (`finally` c_CloseHandle h) $ alloca $ \codeP -> allocaArray 4 $ \times -> do
          okCode <- c_GetExitCodeProcess h codeP
          code <- peek codeP
          okTimes <- c_GetProcessTimes h times (times `plusPtr` 8) (times `plusPtr` 16) (times `plusPtr` 24)
          created <- peek times
          if okCode == 0 || code /= 259 || okTimes == 0          -- 259 = STILL_ACTIVE
            then pure Nothing
            else do
              let secs = fromIntegral (created `div` 10000000) - 11644473600 :: Integer
              pure (Just (T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"
                                    (posixSecondsToUTCTime (fromIntegral secs)))))

-- | Q6 FOCUS: the top window if it still exists, else the console; restore it if minimised; bring it forward.
focusClaude :: SM.ClaudeSession -> IO ()
focusClaude cs = do
  let top = wordPtrToPtr (fromIntegral (SM.csTopHwnd cs))
      console = wordPtrToPtr (fromIntegral (SM.csConsoleHwnd cs))
  topOk <- if SM.csTopHwnd cs == 0 then pure False else (/= 0) <$> c_IsWindow top
  let h = if topOk then top else console
  unless (h == nullPtr) $ do
    iconic <- isIconic h
    when iconic (showWindow h SW_RESTORE)
    _ <- c_SetForegroundWindow h
    pure ()

-- | Closing the Suite (a normal close, after its window is gone): the docked terminal it started. An idle one closes
-- itself; one still running Claude Code would be left as a window of its own, so ask: Yes closes it (the session
-- ends), No (the default) keeps it open, and it closes when Claude Code ends. Both answers are logged.
dockAtExit :: Env -> IO ()
dockAtExit env = do
  bytes <- SafeFile.readStrict (suiteDir env </> "dock.json")
  live <- case bytes >>= SM.decodeDockFile of
    Nothing -> pure Nothing
    Just d -> do
      started <- processStartUtc (SM.dfPid d)
      pure $ if fmap (T.take 19) started == Just (T.take 19 (SM.dfStartedUtc d)) then Just d else Nothing
  case (SM.dockOnExit live, live) of
    (SM.DockAsk, Just d) -> do
      let con = wordPtrToPtr (fromIntegral (SM.dfConsoleHwnd d))
      isWin <- (/= 0) <$> c_IsWindow con
      when isWin $ do
        yes <- askYesNo "OpenSuite: Claude Code is still running"
                 ("Claude Code is still running in the Suite's terminal.\n\n"
                  ++ "Close the terminal too? The Claude Code session ends.\n\n"
                  ++ "Yes: close it.\nNo: keep it open as its own window. It closes when Claude Code ends.")
        if yes
          then do
            _ <- c_PostMessageW con 0x0010 0 0        -- WM_CLOSE: the console closes, with what runs in it
            putStrLn "[SUITE] exit: docked terminal running Claude Code, closed (the person said yes)"
          else putStrLn "[SUITE] exit: docked terminal running Claude Code, left open (the person said no)"
        hFlush stdout
    _ -> pure ()

-- | A Yes/No question with no owner window (the Suite window is already gone), on top; No is the default.
askYesNo :: String -> String -> IO Bool
askYesNo caption body =
  withCWString caption $ \c -> withCWString body $ \b ->
    (== 6) <$> c_MessageBoxW nullPtr b c (0x04 .|. 0x20 .|. 0x100 .|. 0x10000 .|. 0x40000)
    -- MB_YESNO | MB_ICONQUESTION | MB_DEFBUTTON2 | MB_SETFOREGROUND | MB_TOPMOST; 6 = IDYES

-- | The client area's top-left in screen pixels (rule 11 @${winRect}@).
clientOrigin :: HWND -> IO (Int32, Int32)
clientOrigin hwnd = allocaBytes 8 $ \pt -> do
  pokeByteOff pt 0 (0 :: Int32)
  pokeByteOff pt 4 (0 :: Int32)
  _ <- c_ClientToScreen hwnd pt
  (,) <$> peekByteOff pt 0 <*> peekByteOff pt 4

foreign import ccall safe "MessageBoxW"
  c_MessageBoxW :: Ptr () -> CWString -> CWString -> Word32 -> IO Int32

foreign import ccall unsafe "PostMessageW"
  c_PostMessageW :: HWND -> Word32 -> WordPtr -> IntPtr -> IO Int32

foreign import ccall unsafe "OpenProcess"
  c_OpenProcess :: Word32 -> Int32 -> Word32 -> IO (Ptr ())

foreign import ccall unsafe "CloseHandle"
  c_CloseHandle :: Ptr () -> IO Int32

foreign import ccall unsafe "GetExitCodeProcess"
  c_GetExitCodeProcess :: Ptr () -> Ptr Word32 -> IO Int32

foreign import ccall unsafe "GetProcessTimes"
  c_GetProcessTimes :: Ptr () -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> Ptr Word64 -> IO Int32

foreign import ccall unsafe "IsWindow"
  c_IsWindow :: HWND -> IO Int32

foreign import ccall unsafe "SetForegroundWindow"
  c_SetForegroundWindow :: HWND -> IO Int32

foreign import ccall unsafe "ClientToScreen"
  c_ClientToScreen :: HWND -> Ptr () -> IO Int32

#endif
