{-# LANGUAGE OverloadedStrings #-}
-- | The panel "MeshUpload": the window "Upload a model" ("Viewer.GUI.UploadWindow") inside the viewer. It keeps what the window
-- remembers, gives it its events, opens the file dialog, and holds the work behind it ("Viewer.Upload.Look") for as long as the
-- window is open.
--
-- PIN_RENDER: everything here runs on the thread that draws the windows. The one exception is the file dialog ('chooseFile'); its
-- thread hands over one finished path and touches nothing else.
module Viewer.GUI.UploadPanel
  ( UploadPanel(..), Worker(..), newUploadPanel
  , renderUploadPanel, uploadPanelEvent, uploadPanelFrame, closeUploadPanel
  , chooseFile, dropFiles
  ) where

import Control.Concurrent (forkOS)
import Control.DeepSeq (force)
import Control.Exception (SomeException, catch, evaluate, finally)
import Control.Monad (forM_, unless, void)
import Data.IORef
import GHC.Clock (getMonotonicTime)
import System.IO (hFlush, stdout)

import Viewer.GUI.UploadWindow
import Viewer.UITypes (UICmd, UIEvent(..))
import Viewer.Upload.Shown
import Viewer.Win32 (HWND, openFileDialogIn)

data UploadPanel = UploadPanel
  { upState  :: !(IORef WindowState)
  , upShown  :: !(IORef Shown)
  , upPrice  :: !(IORef PriceNow)           -- ^ this version has no upload. The part that talks to Second Life will write it
  , upFrame  :: !(IORef (Maybe Frame))      -- ^ where the window was drawn last
  , upWork   :: !(IORef (Maybe Worker))     -- ^ there as long as the window is open
  , upFile   :: !(IORef (Maybe FilePath))   -- ^ a file that waits to be opened: from the dialog, or dropped on the viewer
  , upDialog :: !(IORef Bool)               -- ^ the file dialog is open
  , upOpen   :: !(IORef (Maybe FilePath))   -- ^ the file that the window follows now
  }

-- | The work behind the window. A record of its own, because every program that has panels links this module, and most of them have
-- no use for a reader of model files and a drawing engine ("Viewer.Frame.UploadWork" puts them in).
data Worker = Worker
  { workOpen  :: FilePath -> IO ()          -- ^ from now on, this file
  , workTick  :: Wishes -> IO Shown         -- ^ once in every frame. It never waits
  , workClose :: IO ()                      -- ^ its threads end, and its pictures are gone from the engine
  }

newUploadPanel :: IO UploadPanel
newUploadPanel = UploadPanel <$> newIORef newWindowState <*> newIORef nothingShown <*> newIORef NoUploadYet <*> newIORef Nothing
                             <*> newIORef Nothing <*> newIORef Nothing <*> newIORef False <*> newIORef Nothing
{-# INLINABLE newUploadPanel #-}

-- | The commands of the open window. The clock of the paying button counts here, because here the button is drawn.
renderUploadPanel :: UploadPanel -> Frame -> IO [UICmd]
renderUploadPanel panel frame = do
  now   <- getMonotonicTime
  shown <- readIORef (upShown panel)
  price <- readIORef (upPrice panel)
  modifyIORef' (upState panel) (uploadSeen now shown price)
  frame `seq` writeIORef (upFrame panel) (Just frame)
  st <- readIORef (upState panel)
  pure (uploadWindow frame st shown price)
{-# INLINABLE renderUploadPanel #-}

-- | True = the event was for this window. What it asks for goes to the viewer, one after the other.
uploadPanelEvent :: (Ask -> IO ()) -> UploadPanel -> UIEvent -> IO Bool
uploadPanelEvent answer panel event = case number of
  Just i | i >= 14000 && i < 14100 -> do
    shown <- readIORef (upShown panel)
    price <- readIORef (upPrice panel)
    asks  <- atomicModifyIORef' (upState panel) (\st -> uploadEvent event st shown price)
    mapM_ answer asks
    pure True
  _ -> pure False
  where number = case event of
          ButtonClicked i         -> Just i
          ButtonDoubleClicked i   -> Just i
          ButtonRightClicked i _ _ -> Just i
          SliderChanged i _       -> Just i
          CheckboxToggled i _     -> Just i
          DragAreaMoved i _ _ _ _ -> Just i
          _                       -> Nothing
{-# INLINABLE uploadPanelEvent #-}

-- | Once in every frame, whether the windows are drawn anew in it or not: a finished picture is handed to the engine in here. The
-- work begins when the window opens and ends when it closes; while it is closed this costs one look.
uploadPanelFrame :: IO Worker -> Bool -> UploadPanel -> IO ()
uploadPanelFrame start open panel = readIORef (upWork panel) >>= \work -> case work of
  Just w | open    -> goOn w
         | otherwise -> closeUploadPanel panel
  Nothing | open -> do
    w <- start
    writeIORef (upWork panel) (Just w)
    goOn w
  Nothing -> pure ()
  where
    goOn w = do
      file <- atomicModifyIORef' (upFile panel) (\f -> (Nothing, f))
      forM_ file $ \path -> do
        same <- (== Just path) <$> readIORef (upOpen panel)
        -- Somebody opens the same file again after he has exported it. What he has turned and chosen still belongs to it.
        modifyIORef' (upState panel) (if same then \st -> st { stStranger = Nothing } else anotherFile)
        writeIORef (upOpen panel) (Just path)
        workOpen w path
      frame  <- readIORef (upFrame panel)
      st     <- readIORef (upState panel)
      before <- readIORef (upShown panel)
      shown  <- workTick w (maybe (stWishes st) (\f -> uploadWishes f st before) frame)
      writeIORef (upShown panel) $! shown
      modifyIORef' (upState panel) (versionCame before shown)
{-# INLINABLE uploadPanelFrame #-}

-- | The window was closed, or the viewer ends. Everything is forgotten.
closeUploadPanel :: UploadPanel -> IO ()
closeUploadPanel panel = do
  work <- atomicModifyIORef' (upWork panel) (\w -> (Nothing, w))
  forM_ work $ \w -> do
    workClose w
    writeIORef (upState panel) newWindowState
    writeIORef (upShown panel) nothingShown
    writeIORef (upFrame panel) Nothing
    writeIORef (upFile panel) Nothing
    writeIORef (upOpen panel) Nothing
{-# INLINABLE closeUploadPanel #-}

-- | The file dialog of Windows, on a thread of its own: somebody may look for his file for minutes, and meanwhile the world goes on.
-- The viewer's window owns it, so that it lies in front, and a second one cannot be opened. A bound thread, because the dialog
-- belongs to the thread that opened it.
chooseFile :: UploadPanel -> HWND -> IO ()
chooseFile panel owner = do
  busy <- atomicModifyIORef' (upDialog panel) (\b -> (True, b))
  unless busy $ void (forkOS (ask `finally` atomicWriteIORef (upDialog panel) False))
  where
    ask = (openFileDialogIn owner "Open a model" kinds Nothing >>= evaluate . force >>= mapM_ (atomicWriteIORef (upFile panel) . Just))
          `catch` \e -> putStrLn ("[UPLOAD] the file dialog failed: " ++ take 200 (show (e :: SomeException))) >> hFlush stdout
    kinds = "Models (*.glb, *.gltf)\0*.glb;*.gltf\0All files (*.*)\0*.*\0"

-- | Files were dropped on the viewer: the first one that is a model is opened. If there is none, the window says what it can read.
dropFiles :: UploadPanel -> [FilePath] -> IO ()
dropFiles panel paths = case (filter isModelFile paths, paths) of
  (path : _, _) -> atomicWriteIORef (upFile panel) (Just path)
  ([], path : _) -> modifyIORef' (upState panel) (strangerDropped path)
  ([], [])       -> pure ()
{-# INLINABLE dropFiles #-}
