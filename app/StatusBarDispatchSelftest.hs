{-# LANGUAGE OverloadedStrings, StandaloneDeriving, DeriveDataTypeable #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- CPU dispatcher contract: no renderer initialization, login, or network actions.
module Main where

import qualified OpenGirl.Env
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as BS
import Data.Data (Data, gmapQ)
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Typeable (cast)
import Data.Time.Clock (UTCTime(..))
import Data.Time.Calendar (fromGregorian)
import Data.Word (Word32)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Viewer.GUI.PanelState (GUIState(..), newGUIStateWith)
import qualified Viewer.GUI.PanelState as PS
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.Panels (processUIEvents)
import qualified Viewer.GUI.EventHandlers as EH
import qualified Viewer.SmallFileWriter as SFW
import Renderer.FFI (rendererGetUiFrost)
import Viewer.GUI.StatusBar
import Viewer.GraphicsPrefs (GraphicsKnobs(..), defaultGraphicsKnobs, advancedGraphicsOpenButton, advancedGraphicsPanelBody)
import Viewer.UITypes

-- TEXT BUDGET (K5b, lane-OP 2026-10-20, Envy [a617fd]). Every Text a UICmd carries crosses the FFI in
-- UICmdRaw's char[128]; cmdToRaw cuts anything past uiTextByteBudget with no marker (the Mesh-detail
-- tooltip rendered "...step down fi" on master). These orphan instances exist in this exe only, so the
-- guard reaches every Text field of every constructor without a hand-kept list.
deriving instance Data KitOp
deriving instance Data UICmd

cmdTexts :: UICmd -> [T.Text]
cmdTexts = concat . gmapQ (maybe [] pure . cast)

-- | One line per payload that would not cross the FFI intact: over the byte budget, or a wire
-- payload (the real cmdToRaw) that is not the full text.
textBudgetViolations :: String -> [UICmd] -> [String]
textBudgetViolations ctx cmds =
  [ ctx ++ ": " ++ show n ++ " B > " ++ show uiTextByteBudget ++ " B: " ++ take 60 (T.unpack t)
  | c <- cmds, t <- cmdTexts c, let n = BS.length (TE.encodeUtf8 t), n > uiTextByteBudget ]
  ++ [ ctx ++ ": wire payload is not the full text: " ++ take 60 (T.unpack t)
     | c <- cmds, [t] <- [cmdTexts c], crText (cmdToRaw c) /= TE.encodeUtf8 t ]

-- | The real Advanced Graphics UI for every shadow tier (incl. the "(resolving...)" values either
-- side) x every mesh-detail tier (incl. the clamped values either side).
advancedGraphicsRenders :: [(String, [UICmd])]
advancedGraphicsRenders =
  ("AG open button", advancedGraphicsOpenButton)
  : [ ("AG shadow=" ++ show q ++ " mesh=" ++ show m
      , advancedGraphicsPanelBody q defaultGraphicsKnobs { gkMeshDetail = m })
    | q <- [-1 .. 4], m <- [-3 .. 3] ]

snapshot :: StatusSnapshot
snapshot = StatusSnapshot True "" ""
  (UTCTime (fromGregorian 2026 10 8) 0)
  Nothing Nothing Nothing Nothing Nothing Nothing False False 0 0 0 Nothing Nothing Nothing Nothing Nothing Nothing

-- Convert the production command ID through the actual raw event decoder.
click :: Word32 -> UIEvent
click wid = rawToEvent (UIEventRaw evtButtonClicked wid (0,0,0,0))

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  args <- getArgs
  let legacy = args == ["--legacy-emitter"]
      budgetNeg = args == ["--text-budget-neg"]   -- NEG: plants a 128-byte Tooltip in the real renders; must FAIL
  unless (null args || legacy || budgetNeg) (error "expected no arguments, --legacy-emitter or --text-budget-neg")
  failures <- newIORef ([] :: [String])
  let check ok why = unless ok (modifyIORef' failures (why:))
      commands = statusCommands 1 1440 32 snapshot
  forM_ [("GameMenu","OpenGirl",2029),("Notifications","Alerts",2022)] $
    \(panel,label,expectedClose) -> do
      command <- case [c | c@(Kit KitStatusButton wid _ _ _ _) <- commands,
                          wid == (if panel=="GameMenu" then statusGameMenuAction else statusNotificationsAction)] of
        [c] -> pure c
        _ -> error ("missing or duplicated production status button " ++ T.unpack label)
      closeId <- case PanelSpec.panelWindowCommand panel of
        BeginWindowClose wid _ -> pure wid
        _ -> error "target lost its manifest WindowX close control"
      check (closeId == expectedClose) "manifest X-close identity changed"
      let emitted = crId (cmdToRaw command)
          -- Negative control faithfully replays the rejected 18b emitter IDs.
          -- The actual dispatcher and its unchanged WindowX guard still run.
          action = if legacy then expectedClose else emitted
          other = if panel == "GameMenu" then "Notifications" else "GameMenu"
          initial = Map.insert panel False (Map.insert other True PanelSpec.defaultPanelState)
      when (not legacy) $
        check (emitted /= closeId && PanelSpec.panelNameFromToggleId emitted == Nothing)
              "status opening action aliases a manifest close control"
      gs <- newGUIStateWith initial
      let transition step event expected = do
            processUIEvents gs [event]
            actual <- readIORef (gsPanelOpen gs)
            let expectedMap = Map.insert panel expected initial
            check (actual == expectedMap) (T.unpack panel ++ ": " ++ step)
            putStrLn (T.unpack panel ++ " " ++ step ++ " actual="
                      ++ show (Map.lookup panel actual) ++ " expected=" ++ show expected)
      transition "closed->open" (click action) True
      transition "repeat toggles open->closed" (click action) False
      -- Explicit initial-open control does not depend on the first click passing.
      writeIORef (gsPanelOpen gs) (Map.insert panel True initial)
      transition "already-open->closed" (click action) False
      transition "reopen" (click action) True
      transition "X-close->closed" (click closeId) False
      transition "X-close stays closed" (click closeId) False
      transition "reopen after X-close" (click action) True
  gs<-PS.newGUIStateWith PanelSpec.defaultPanelState
  initialKnown<-readIORef(PS.gsBalanceKnown gs)
  check(not initialKnown) "initial balance zero is unknown"
  PS.guiSetBalance gs 0
  knownZero<-readIORef(PS.gsBalanceKnown gs)
  check knownZero "real balance reply can establish zero"
  PS.guiSetOurAgentId gs "01234567-89ab-cdef-0123-456789abcdef"
  clearedKnown<-readIORef(PS.gsBalanceKnown gs)
  check(not clearedKnown) "new authenticated session clears stale balance proof"
  -- Native CPU test emits this exact wire event from an actual right click.
  writeIORef (gsPanelOpen gs) (Map.insert "Preferences" False PanelSpec.defaultPanelState)
  processUIEvents gs [rawToEvent (UIEventRaw evtButtonRightClicked 7012 (0,0,0,0))]
  soundOpen <- Map.findWithDefault False "Preferences" <$> readIORef (gsPanelOpen gs)
  soundTab <- readIORef (gsPrefsForceAudio gs)
  check (soundOpen && soundTab) "MUSIC right-click opens SOUND preferences/audio"
  processUIEvents gs [click 7012]
  stillOpen <- Map.findWithDefault False "Preferences" <$> readIORef (gsPanelOpen gs)
  check stillOpen "MUSIC left-click does not toggle SOUND"
  processUIEvents gs [rawToEvent (UIEventRaw evtButtonRightClicked 7012 (0,0,0,0))]
  closedSound <- not . Map.findWithDefault False "Preferences" <$> readIORef (gsPanelOpen gs)
  check closedSound "MUSIC second right-click dismisses SOUND"
  forM_ [0,5,10,20,0] $ \amount -> do
    let event=rawToEvent (UIEventRaw evtSliderChanged 19180 (amount,0,0,0))
    -- The real production event handler must not consult any network actions.
    EH.handleUIEvents gs (error "unexpected ViewerActions use in frost binding") "" "" [event]
    loaded <- PS.loadUiFrost
    stored <- readIORef (gsUiFrost gs)
    native <- realToFrac <$> rendererGetUiFrost
    check (loaded == amount && stored == amount && native == amount)
      "actual raw slider event -> production handler -> preferences and DLL percent"
    putStrLn ("FG1 binding amount=" ++ show amount ++ " native=" ++ show (native :: Float))
  -- Owner 12-05 (alpha 5): integer steps. A fractional event lands as the rounded integer everywhere, and the
  -- saved text is an integer.
  EH.handleUIEvents gs (error "unexpected ViewerActions use in frost binding") "" ""
    [rawToEvent (UIEventRaw evtSliderChanged 19180 (7.4,0,0,0))]
  roundedLoaded <- PS.loadUiFrost
  roundedStored <- readIORef (gsUiFrost gs)
  roundedNative <- realToFrac <$> rendererGetUiFrost
  roundedText <- SFW.swReadString "ui_frost.txt"
  check (roundedLoaded == 7 && roundedStored == 7 && (roundedNative :: Float) == 7 && roundedText == Just "7")
    "fractional frost event rounds to an integer in preferences, file text and DLL percent"
  -- [SMALLFILE-WRITER] 2026-11-05: plant the invalid value THROUGH the writer. The slider saves above are queued, so a
  -- direct writeFile could be masked by (read-through) or overwritten by a still-pending save; this way the loader
  -- reads exactly "invalid" (queued or on disk) and the fallback is what is tested.
  SFW.swReplace "ui_frost.txt" SFW.EncLocale SFW.NoMkDir (T.pack "invalid")
  invalid <- PS.loadUiFrost
  check (invalid == 10 && PS.defaultUiFrost == 10) "invalid frost preference falls back to the owner default 10"
  check (PS.clampUiFrost (-1) == 0 && PS.clampUiFrost 21 == 20 && PS.clampUiFrost 7.4 == 7
         && PS.clampUiFrost 10.5 == 11 && PS.clampUiFrost (0/0) == 0) "frost 0..20 integer bounds and nonfinite values"
  PS.saveUiFrost 0
  let planted = Tooltip (T.replicate 128 "x")
      renders = advancedGraphicsRenders ++ [("NEG planted 128 B", [planted]) | budgetNeg]
      payloads = sum [ length (cmdTexts c) | (_, cs) <- renders, c <- cs ]
      violations = concatMap (uncurry textBudgetViolations) renders
      negFired = not (null (textBudgetViolations "neg" [planted]))
  check negFired "text budget: the guard did not fire on a planted 128-byte Tooltip"
  check (null (textBudgetViolations "edge" [Tooltip (T.replicate 127 "x")])) "text budget: the guard fired on exactly 127 bytes"
  check (payloads > 0) "text budget: no text payloads found (vacuous extractor)"
  forM_ violations $ \v -> check False ("text budget: " ++ v)
  putStrLn ("TEXT-BUDGET renders=" ++ show (length renders) ++ " payloads=" ++ show payloads ++ " budget="
            ++ show uiTextByteBudget ++ " violations=" ++ show (length violations) ++ " negFired=" ++ show negFired)
  -- RENDER-RES names (Route B 720p, Envy READ 5C76776A rider R3): the 3 pre-720p names stay byte-identical, so an
  -- older preferences.txt round-trips; every value round-trips; an unknown name is Nothing (the loader keeps Native).
  let allRes = [minBound .. maxBound] :: [PS.RenderResolution]
      oldNames = map PS.renderResolutionName [PS.RenderNative, PS.Render1440p, PS.Render1080p]
  check (oldNames == ["Native", "1440p", "1080p"]) "render-res: a pre-720p persisted name changed"
  check (all (\r -> PS.renderResolutionFromName (PS.renderResolutionName r) == Just r) allRes) "render-res: a name does not round-trip"
  check (PS.renderResolutionFromName "900p" == Nothing) "render-res: an unknown name parsed"
  check (map PS.renderResolutionHeight allRes == [0, 1440, 1080, 720]) "render-res: heights"
  check (all (\r -> PS.renderResolutionFromIndex (PS.renderResolutionIndex r) == r) allRes) "render-res: combo index"
  putStrLn ("RENDER-RES names=" ++ show (map PS.renderResolutionName allRes) ++ " heights="
            ++ show (map PS.renderResolutionHeight allRes))
  failed <- reverse <$> readIORef failures
  if null failed
    then putStrLn "PASS status dispatcher: 14 actual state transitions, emitted command/raw event path, dedicated toggles, preserved X-close and unrelated panel state"
    else do
      mapM_ (putStrLn . ("FAIL " ++)) failed
      exitFailure
