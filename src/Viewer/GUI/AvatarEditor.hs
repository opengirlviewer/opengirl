{-# LANGUAGE OverloadedStrings #-}
-- | Viewer.GUI.AvatarEditor (lane-AVATAR, 2026-12-22): the window "My avatar" in the viewer. Its sliders move the avatar
-- you stand beside, only for you, until you save. What it shows and what a click does is Viewer.GUI.AvatarWindow's; the
-- ways out (the picture, the camera, a save) are in Viewer.Avatar.Live.
--
-- Unsaved changes are never lost without a word: they outlive a teleport and a closed window, closing it asks, the
-- window counts them when it is opened again, and 'keepUp' keeps them in a file for the next login.
--
-- PIN_RENDER: everything here runs on hs-render, except that the file is read and written on a thread of its own. What
-- goes to that thread and what comes back is evaluated first.
module Viewer.GUI.AvatarEditor
  ( AvatarEditorState
  , newAvatarEditorState
  , renderAvatarEditor
  , handleAvatarEditorEvent
  , aeSetFromBytes
  , aeSaveView
  , saveHoldsQuit
  , waitForSave
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (evaluate)
import Control.Monad (forM_, void, when)
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Text as T
import Data.Word (Word8)
import GHC.Clock (getMonotonicTime)
import System.IO (hFlush, stdout)

import Viewer.Avatar.Live
import Viewer.Avatar.SaveShape (Saver, SaveEffects(..), SaveView(..), forgetSave, newSaver, startSave, stepText, viewSave
                               , wornShapes)
import Viewer.Avatar.ShapeEdit (previewBytes, previewSerial)
import Viewer.Avatar.UnsavedShape (Keeper(..), Stand(..), Task(..), Unsaved(..), fileSays, forceUnsaved, keeps, newKeeper
                                  , nextTask, readUnsaved, unsettled, wish, writeUnsaved)
import Viewer.GUI.AvatarWindow
import Viewer.GUI.PanelState (GUIState(..), guiAddToast)
import Viewer.StrictPublish (atomicModifyIORefForced, atomicWriteIORefForced)
import Viewer.UIFFI (getInputBuf, setInputBuf)
import Viewer.UiHidden (showUi)
import Viewer.UITypes

data AvatarEditorState = AvatarEditorState
  { aeWin     :: !(IORef Win)
  , aeSaver   :: !Saver
  , aeWornAsk :: !(IORef (Maybe Worn))      -- ^ An answer to 'LookAtWorn', put here by its thread.
  , aeDrawn   :: !(IORef (Int, Bool))       -- ^ The 'previewSerial' on screen, and whether the avatar differs from the server's.
  , aeWasOpen :: !(IORef Bool)
  , aeKeeper  :: !(IORef Keeper)            -- ^ Where the file of the unsaved changes stands.
  , aeFileSaid :: !(IORef (Maybe (Either String [Unsaved])))
    -- ^ How the last read or write of that file has ended, put here by its thread. Right = this is in it.
  , aeTouched :: !(IORef Bool)              -- ^ The changes may be others than when the file was last thought of.
  , aeQuitAt  :: !(IORef (Maybe Double))    -- ^ When the person quit while a save was writing ('saveHoldsQuit'), in seconds.
  }

newAvatarEditorState :: IO AvatarEditorState
newAvatarEditorState =
  AvatarEditorState <$> newIORef newWin <*> newSaver <*> newIORef Nothing <*> newIORef (0, False) <*> newIORef False
                    <*> newIORef newKeeper <*> newIORef Nothing <*> newIORef False <*> newIORef Nothing

-- | The server's bytes for our own avatar. The receive thread has just drawn us with them, so our changes go on again.
aeSetFromBytes :: AvatarEditorState -> [Word8] -> IO ()
aeSetFromBytes st bytes = do
  modifyIORef' (aeWin st) (fromServer bytes)
  modifyIORef' (aeDrawn st) (\(_, off) -> (-1, off))
  writeIORef (aeTouched st) True

-- | Where the save stands (the dev tool Viewer.LiveScript waits for its end).
aeSaveView :: AvatarEditorState -> IO SaveView
aeSaveView = viewSave . aeSaver

-- | When the numbers changed, work out how tall our shape is with them and draw our avatar with them.
preview :: AvatarEditorState -> IO ()
preview st = do
  w <- readIORef (aeWin st)
  (drawn, off) <- readIORef (aeDrawn st)
  forM_ (wEdit w) $ \e -> when (previewSerial e /= drawn) $ do
    let bytes = previewBytes e (wBytes w)
        differs = bytes /= wBytes w
    when (differs || off) $ readIORef previewHookRef >>= ($ previewShape bytes (wBytes w))
    writeIORef (aeDrawn st) (previewSerial e, differs)
    writeIORef (aeWin st) $! measured w

-- | Keep the file of the unsaved changes in step with the window: once per panel build, and at the end of the program.
-- It is read once, as soon as we know whose it is, and written when 'nextTask' says so. True = there is still something to
-- wait for. When nothing has happened this costs a few reads.
keepUp :: AvatarEditorState -> Bool -> IO Bool
keepUp st ending = readIORef unsavedFileRef >>= \known -> case known of
  Nothing   -> pure False
  Just file -> do
    said <- atomicModifyIORefForced (aeFileSaid st) (\s -> (Nothing, s))
    touched <- readIORef (aeTouched st)
    before <- readIORef (aeKeeper st)
    if not (isJust said || touched || unsettled before) then pure False else do
      now <- getMonotonicTime
      forM_ said $ \r -> do
        forM_ (keepLine before r) $ \line -> putStrLn ("[AVKEEP] " ++ line) >> hFlush stdout
        case (krStand before, r) of
          (Reading, Right us) -> modifyIORef' (aeWin st) (noteKept us)
          _                   -> pure ()
      w <- readIORef (aeWin st)
      let heard = maybe before (\r -> fileSays now r before) said
          wished = if touched || isJust said then wish now (wantedFile w) heard else heard
          (task, after) = maybe (Nothing, wished) (\(t, k) -> (Just t, k)) (nextTask ending now wished)
      writeIORef (aeTouched st) False
      writeIORef (aeKeeper st) $! after
      writeIORef (aeWin st) $! w { wKeeps = keeps after }
      forM_ task $ \t -> case t of
        ReadIt     -> onThread (readUnsaved file)
        WriteIt us -> evaluate (forceUnsaved us) >> onThread ((us <$) <$> writeUnsaved file us)
      pure (unsettled after)
  where
    onThread act = void $ forkIO $ do
      r <- act
      _ <- evaluate (either (foldr seq ()) forceUnsaved r)
      atomicWriteIORefForced (aeFileSaid st) (Just r)

-- | What the log says about the end of a read or a write. A write that goes wrong again and again is told once.
keepLine :: Keeper -> Either String [Unsaved] -> Maybe String
keepLine before said = case (krStand before, said) of
  (Reading, Right us) -> Just ("read " ++ amount us)
  (Reading, Left why) -> Just ("the file can't be read; it stays as it is, and nothing is kept in this session: " ++ why)
  (_, Right [])       -> Just "taken away"
  (_, Right us)       -> Just ("wrote " ++ amount us)
  (_, Left why)       -> if krFailed before then Nothing else Just ("could not write: " ++ why)
  where amount us = show (sum (map (IM.size . unChanges) us)) ++ " changes, shapes: " ++ show (length us)

-- | Let the window take a step, and do what it wants done.
stepWin :: GUIState -> AvatarEditorState -> (Win -> (Win, [Act])) -> IO ()
stepWin gs st f = do
  (w, acts) <- f <$> readIORef (aeWin st)
  writeIORef (aeWin st) $! w
  writeIORef (aeTouched st) True
  mapM_ (perform gs st) acts

-- | Once per panel build, with the window open or closed: keep the avatar on screen in step with the numbers, and give
-- back the window's commands when it is open.
renderAvatarEditor :: GUIState -> AvatarEditorState -> Bool -> IO [UICmd]
renderAvatarEditor gs st openNow = do
  can <- isJust <$> readIORef saveHookRef
  save <- viewSave (aeSaver st)
  answer <- atomicModifyIORefForced (aeWornAsk st) (\a -> (Nothing, a))
  old <- readIORef (aeWin st)
  when (isJust answer || save /= wSave old) $ writeIORef (aeTouched st) True
  forM_ (endUnseen openNow save old) $ \told -> readIORef (gsToastDuration gs) >>= notice gs told . max 20
  writeIORef (aeWin st) $! maybe id noteWorn answer (noteSave save old { wCanSave = can })
  _ <- keepUp st False
  wasOpen <- readIORef (aeWasOpen st)
  -- Somebody closed it. It can want to stay open for a question, and then this build draws the question.
  open <- if wasOpen && not openNow
    then stepWin gs st windowClosed >> Map.findWithDefault False "AvatarEditor" <$> readIORef (gsPanelOpen gs)
    else pure openNow
  writeIORef (aeWasOpen st) open
  now <- readIORef (aeWin st)
  when (open && not wasOpen) $ perform gs st (Camera (if wTab now == BodyTab then CamBody else CamFace))
  -- Which shape we wear is asked when the window opens, and again when another one was put on while it is open: that
  -- one can be locked by its creator.
  let unknown = case wWorn now of { WornUnknown -> True; _ -> False }
  when (open && can && (unknown || not wasOpen)) $ do
    when unknown $ writeIORef (aeWin st) $! noteWorn WornAsked now
    perform gs st LookAtWorn
  preview st
  if not open then pure [] else do
    scale <- readIORef (gsUiScale gs)
    w <- readIORef (aeWin st)
    pure (windowPlace scale w ++ view scale w)

-- | One line on the screen, for so many seconds.
notice :: GUIState -> T.Text -> Float -> IO ()
notice gs told secs = void (guiAddToast gs "My avatar" told [] B.empty secs)

-- | The person quits. True = a save still writes ('quitWaits'), and the program goes on with its pictures until that is
-- through, because a picture that stands still looks like a hang. To be asked in every frame from then on; the first
-- time it says so on the screen.
saveHoldsQuit :: GUIState -> AvatarEditorState -> IO Bool
saveHoldsQuit gs st = do
  now <- getMonotonicTime
  save <- viewSave (aeSaver st)
  began <- readIORef (aeQuitAt st)
  let holds = quitWaits save (maybe 0 (now -) began)
  when (holds && isNothing began) $ do
    writeIORef (aeQuitAt st) (Just now)
    writeIORef (gsLogoutConfirmOpen gs) False      -- that question is answered
    notice gs "OpenGirl is saving your shape. It closes by itself right after." (realToFrac quitWaitSecs)
    void (showUi "the viewer closes after a save")   -- [UIHIDDEN] nobody would see that line
  pure holds

-- | At the end of the program. The unsaved changes that are not in their file yet go into it, for 2 seconds at most. With
-- @waits@ it also waits for a save that still writes, as far as 'saveHoldsQuit' has not done so already, and what that
-- has put into the shape comes out of the file again. @pump@ keeps the program's window alive.
waitForSave :: AvatarEditorState -> Bool -> IO () -> IO ()
waitForSave st waits pump = do
  lastWrite 40
  when waits $ do
    now <- getMonotonicTime
    readIORef (aeQuitAt st) >>= go . fromMaybe now
    lastWrite 40
  where
    lastWrite :: Int -> IO ()
    lastWrite n = do
      save <- viewSave (aeSaver st)
      modifyIORef' (aeWin st) (noteSave save)
      writeIORef (aeTouched st) True
      more <- keepUp st True
      when (more && n > 0) $ pump >> threadDelay 50000 >> lastWrite (n - 1)
    go began = do
      save <- viewSave (aeSaver st)
      waited <- subtract began <$> getMonotonicTime
      if quitWaits save waited
        then pump >> threadDelay 100000 >> go began
        else when (waited >= 0.1) $ putStrLn ("[AVSAVE] the end of the program waited " ++ show (round waited :: Int)
               ++ " s for a save: " ++ (case save of { SaveRunning s -> stepText s; _ -> "it is through" }))

handleAvatarEditorEvent :: GUIState -> AvatarEditorState -> UIEvent -> IO ()
handleAvatarEditorEvent gs st ev = case ev of
  SliderChanged i _ | mine i -> go
  ButtonClicked i   | mine i || i == idClose -> go
  _ -> pure ()
  where
    mine i = i >= 50000 && i < 60000
    go = do
      now <- getMonotonicTime
      typed <- T.pack <$> getInputBuf idName
      stepWin gs st (onEvent now typed ev)

perform :: GUIState -> AvatarEditorState -> Act -> IO ()
perform gs st act = case act of
  CloseWindow   -> setOpen False
  KeepOpen      -> setOpen True
  NameBox t     -> setInputBuf idName (T.unpack t)
  ForgetEnd     -> forgetSave (aeSaver st)
  Camera ask    -> readIORef cameraHookRef >>= ($ ask)
  StartSave job madeOn -> readIORef saveHookRef >>= mapM_ (\fx -> startSave (aeSaver st) fx madeOn job)
  LookAtWorn    -> readIORef saveHookRef >>= mapM_ (\fx -> void $ forkIO $ do
    r <- fxReadOutfit fx
    let worn = case wornShapes <$> r of
          Right [it]        -> WornIs it
          Right (_ : _ : _) -> WornTwo
          _                 -> WornUnread
    worn `seq` atomicWriteIORefForced (aeWornAsk st) (Just worn))
  where setOpen v = modifyIORef' (gsPanelOpen gs) (Map.insert "AvatarEditor" v)
