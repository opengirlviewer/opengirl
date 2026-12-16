{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | [CAMGUIDE] The first-launch camera guide (lane-BUG 2026-11-22; the owner by voice 2026-11-23
-- 00:17Z, via Envy: OpenGirl's camera works differently from other viewers, and a new user has to
-- see how it moves at once or "won't be able to play").
--
-- One small window, "Camera controls": a top line, the camera rows ('cameraGuideRows', each checked
-- against our input code at 169a88a29, cites on the rows), a "Show at launch" tickbox and Close.
-- It opens on the first in-world UI build of every launch a person started ('cameraGuideLaunchOnce',
-- called from Viewer.Frame.PanelSubmit; Viewer.LaunchDisposition.launchIsAttended: never in a
-- replay, an agent leg or a TP-resume respawn) until the tickbox is cleared, and at any time from
-- Help > Camera guide.
-- Esc closes it alone (Viewer.WndProc's Esc chain). The F1 controls card is unchanged.
--
-- The tickbox is kept the way the first-launch import keeps its answer (Viewer.ImportApply,
-- importSeen / markImportSeen): one marker file in our folder. No file = show (DEFAULT ON). The
-- error default is the OPPOSITE of the import's (Envy 11-22): a marker that cannot be read = SHOW,
-- and a marker that cannot be written or removed is one log line, never a crash or a hidden guide
-- (the folder may be read-only on some installs).
module Viewer.GUI.CameraGuide
  ( cameraGuideHiddenFile
  , cameraGuideRows
  , cameraGuideCmds
  , renderCameraGuide
  , cameraGuideLaunchOnce
  , openCameraGuide
  , closeCameraGuide
  , setCameraGuideShow
  ) where

import Control.Exception (SomeException, catch)
import Control.Monad (unless, when)
import Data.IORef
import Data.Text (Text)
import System.Directory (doesFileExist)
import System.Environment (getArgs, getEnvironment)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.LaunchDisposition (launchIsAttended)
import Viewer.UITypes (UICmd(..))
import Viewer.GUI.CameraGuideMarker (cameraGuideHiddenFile, cameraGuideMarkerSet)
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.PanelState (GUIState(..))

-- | The camera rows: (what you do, what the camera does). Cites at 169a88a29.
{-# INLINE cameraGuideRows #-}
cameraGuideRows :: [(Text, Text)]
cameraGuideRows =
  -- WndProc.hs:793-812 (right button down = drag tracking), :909-911 (moves count only while
  -- tracking), Camera.hs:352-353 (drag -> camera yaw / pitch, pitch held within 89 degrees).
  [ ("Right-drag (hold it, move the mouse)", "swing the camera around you")
  -- WndProc.hs:756-765: Alt + left button starts the same drag tracking.
  , ("Alt + left-drag", "the same swing")
  -- WndProc.hs:861-871 (middle button drag), OpenGirl.hs:9812-9825 (pan: camera-right, world-up).
  , ("Middle-drag (press the wheel)", "slide the camera sideways, up, down")
  -- WndProc.hs:923-928, Camera.hs:357-359 (each notch scales the distance, 0.1 m to 62 m).
  , ("Mouse wheel", "zoom in / out")
  -- WndProc.hs:925 (WM_MOUSEWHEEL, the wheel row's message). A precision touchpad's two-finger
  -- scroll arrives as that message (public Windows behaviour; UNTESTED on our boxes).
  , ("Trackpad: two-finger scroll", "zoom in / out (as the wheel)")
  -- Camera.hs:349-352: A / D add their turn to the camera yaw; :371-372 turn the avatar.
  , ("A / D", "turn you; the camera turns with you")
  -- WndProc.hs:756-759 (Alt + click), :781-788 (double-click), :833-837 (double right-click);
  -- ObjectPicking.hs:98-99, :168 (orbit centre = the clicked point), :190 (follow the object hit);
  -- OpenGirl.hs:4592-4596 (follow ON by default).
  , ("Alt + click, or double-click", "circle what you clicked (and follow it)")
  -- OpenGirl.hs:11796-11803: moving clears the clicked centre and the slide.
  , ("Any move key (W A S D, Q E)", "the camera comes back to you")
  -- WndProc.hs:359-374: default angle + distance, centre back on you, slide 0, first person off.
  , ("F3", "reset the camera onto you")
  -- WndProc.hs:349-355.
  , ("F2", "first-person view on / off")
  -- WndProc.hs:424-430 (on / off), :232 (Esc leaves), :889-898 (the mouse turns the view).
  , ("F4", "mouselook on / off (Esc leaves)")
  -- WndProc.hs:456-458, Camera.hs:347 (a locked camera does not move).
  , ("F5", "freeze the camera where it is (F5 again)")
  ]

-- | The window. Pure; 'renderCameraGuide' and the offline shot fixture both call it.
{-# INLINE cameraGuideCmds #-}
cameraGuideCmds :: Bool -> [UICmd]
cameraGuideCmds showAtLaunch =
  [ SetWindowPos 340 110
  , SetWindowSizeOnAppearance 660 455
  , PanelSpec.panelWindowCommand "CameraGuide"
  , ColorText "OpenGirl's camera works differently from other viewers. Here is how it moves." 0.9 0.7 0.3
  , Separator
  , TableBegin 0 "##camguide_rows" 2
  ] ++ concat [ [TableNextCol, UIText k, TableNextCol, UIText v] | (k, v) <- cameraGuideRows ] ++
  [ TableEnd
  , Spacer 4
  -- WndProc.hs:745, :795, :863, :924: over a window the mouse and wheel stay with the window.
  , ColorText "Over a window, the mouse and wheel work that window, not the camera." 0.6 0.6 0.6
  , ColorText "See this again: Help > Camera guide. F1 lists every key." 0.6 0.6 0.6
  , Separator
  , Checkbox 7411 "Show at launch" showAtLaunch
  , SameLine
  , Button 7410 "Close"
  , EndWindow
  ]

-- | Once per UI build (Viewer.GUI.Panels.renderAllPanels): the window when it is open.
{-# INLINE renderCameraGuide #-}
renderCameraGuide :: GUIState -> IO [UICmd]
renderCameraGuide gs = do
  open <- readIORef (gsCameraGuideOpen gs)
  if not open then pure [] else cameraGuideCmds <$> readIORef (gsCameraGuideShow gs)

{-# NOINLINE launchDoneRef #-}
launchDoneRef :: IORef Bool
launchDoneRef = unsafePerformIO (newIORef False)

-- | PIN_RENDER (hs-render, the in-world UI build). The first call of the process reads the marker
-- and opens the window unless "Show at launch" was cleared or the launch is unattended (replay,
-- agent leg, TP-resume respawn: 'launchIsAttended'); every later call is one IORef read.
{-# INLINE cameraGuideLaunchOnce #-}
cameraGuideLaunchOnce :: GUIState -> IO ()
cameraGuideLaunchOnce gs = do
  done <- readIORef launchDoneRef
  unless done $ do
    writeIORef launchDoneRef True
    attended <- launchIsAttended <$> getArgs <*> getEnvironment
    hidden <- markerPresent
    writeIORef (gsCameraGuideShow gs) (not hidden)
    when (attended && not hidden) $ writeIORef (gsCameraGuideOpen gs) True
    putStrLn $ "[CAMGUIDE] first in-world UI build: "
      ++ (if not attended then "not shown (unattended launch)"
          else if hidden then "not shown (Show at launch is off, " ++ cameraGuideHiddenFile ++ ")"
          else "shown")

-- | A read error counts as "no marker" = show (the opposite of importSeen's default, on purpose).
markerPresent :: IO Bool
markerPresent = doesFileExist cameraGuideHiddenFile `catch` \(e :: SomeException) -> do
  putStrLn ("[CAMGUIDE] marker check failed (" ++ show e ++ "): showing the guide")
  pure False

{-# INLINE openCameraGuide #-}
openCameraGuide :: GUIState -> IO ()
openCameraGuide gs = writeIORef (gsCameraGuideOpen gs) True

{-# INLINE closeCameraGuide #-}
closeCameraGuide :: GUIState -> IO ()
closeCameraGuide gs = writeIORef (gsCameraGuideOpen gs) False

-- | The tickbox. The window state changes at once; the marker follows, and a failed write or
-- remove is one log line (the tick still holds for this run).
{-# INLINE setCameraGuideShow #-}
setCameraGuideShow :: GUIState -> Bool -> IO ()
setCameraGuideShow gs showIt = do
  writeIORef (gsCameraGuideShow gs) showIt
  -- [FZ-R1 F1] The marker write / delete goes to the SmallFileWriter thread (no file I/O on hs-render): see
  -- Viewer.GUI.CameraGuideMarker (sfw-oracle-selftest runs that call against the old one). The one reader
  -- (markerPresent) runs once per process, at the first in-world UI build, before this tickbox can exist; the next
  -- process starts after this one's final drain (logout / tp-restart / resume-relog).
  let act = cameraGuideMarkerSet cameraGuideHiddenFile showIt
  (act >> putStrLn ("[CAMGUIDE] Show at launch -> " ++ show showIt))
    `catch` \(e :: SomeException) ->
      putStrLn ("[CAMGUIDE] Show at launch -> " ++ show showIt ++ " for this run only; marker not "
                ++ (if showIt then "removed" else "written") ++ " (" ++ show e ++ ")")
