-- | "UI hidden": the picture keys (F6, F7, F10) take the whole user interface off the screen, the worn HUDs with it, for a
-- clean picture (F11 saves it). F5, F3 or Esc bring it back.
--
-- One state, 'uiHiddenRef', only ever SET by 'hideUi' and 'showUi' (nothing flips it). What of the UI goes to the screen is
-- decided in one place, where a frame's list of UI commands is sent (Viewer.Frame.PanelSubmit), by the rule 'uiRule'.
-- Shown at every start, never saved.
--
-- Nothing that wants an answer may stay unseen: a question, money, a permission, the teleport screen, a consent page, a
-- window or a note with buttons that was not there when the UI went away brings the whole UI back.
module Viewer.UiHidden
  ( UiHidden(..)
  , UiSeen(..)
  , UiPart(..)
  , uiHiddenRef
  , uiIsHidden
  , hideUi
  , hideUiFor
  , showUi
  , uiSeenNow
  , uiRule
  , uiPartNow
  , uiBuild
  , uiListBuilt
  , keepOpen
  , toggleObjectText
  , uiHiddenHint
  , keyNeedsUi
  ) where

import Control.Monad (filterM, when)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust, isNothing)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import GHC.Clock (getMonotonicTime)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import Renderer.FFI (getViewCentralRect, rendererGetEnginePanelVisible, rendererSetEnginePanelVisible, rendererSetHovertextVisible)
import Viewer.Ellie.Types (EllieState(..))
import Viewer.GUI.PanelState
import Viewer.HudVisibility (objectTextHiddenRef, toggleObjectTextHidden)
import Viewer.UIFFI (getWorkAreaTop, keepBand, keptBandUsed)
import Viewer.UITypes (UICmd(..))

-- | What is up at one moment, as far as the rule cares.
data UiSeen = UiSeen
  { usQuestions :: ![Text]            -- ^ what wants an answer (names for the log)
  , usWindows   :: !(Set.Set Text)    -- ^ open windows
  , usNotes     :: !(Set.Set Word32)  -- ^ notes with buttons
  } deriving (Eq, Show)

data UiHidden = UiHidden
  { uhSince       :: !Double   -- ^ seconds ('getMonotonicTime')
  , uhThere       :: !UiSeen   -- ^ what was up when the UI went away
  , uhEngineWasOn :: !Bool     -- ^ the engine's numbers window goes and comes back with the rest
  , uhGiveBack    :: IO ()     -- ^ [PICFREE] done when the UI comes back, whatever brings it back
  }

data UiPart
  = UiAll        -- ^ everything, as always
  | UiHint       -- ^ only the line that says how to get it back
  | UiNothing
  | UiBack !Text -- ^ everything again, because of this
  deriving (Eq, Show)

{-# NOINLINE uiHiddenRef #-}
uiHiddenRef :: IORef (Maybe UiHidden)
uiHiddenRef = unsafePerformIO (newIORef Nothing)

-- | The last list that was sent was not the whole UI: the next whole one has to be sent anew, not repeated.
{-# NOINLINE uiPartSentRef #-}
uiPartSentRef :: IORef Bool
uiPartSentRef = unsafePerformIO (newIORef False)

-- | The notes in the last list that was built. A note that came after it was on no screen yet when the UI went away.
{-# NOINLINE uiNotesBuiltRef #-}
uiNotesBuiltRef :: IORef (Set.Set Word32)
uiNotesBuiltRef = unsafePerformIO (newIORef Set.empty)

-- | hs-render, after every list of the panels.
uiListBuilt :: GUIState -> IO ()
uiListBuilt gs = do
  toasts <- readIORef (gsToasts gs)
  writeIORef uiNotesBuiltRef $! Set.fromList (map tnId toasts)
  keptBandUsed
{-# INLINE uiListBuilt #-}

uiIsHidden :: IO Bool
uiIsHidden = isJust <$> readIORef uiHiddenRef
{-# INLINE uiIsHidden #-}

-- | Takes the UI away. A second picture key while it is away changes nothing. The two right-click menus close: they
-- belong to a click, and one that opens later has to bring the UI back.
hideUi :: GUIState -> IO ()
hideUi = hideUiFor (pure ())
{-# INLINE hideUi #-}

-- | [PICFREE] The same with something to give back: a picture key pins the camera, and every way back ('showUi': Esc, F5, F3,
-- a key that opens something, a question, a teleport) has to free it. All of it on hs-render, like the camera itself.
hideUiFor :: IO () -> GUIState -> IO ()
hideUiFor giveBack gs = do
  shown <- isNothing <$> readIORef uiHiddenRef
  when shown $ do
    writeIORef (gsContextMenu gs) Nothing
    writeIORef (gsInvContextMenu gs) Nothing
    top <- getWorkAreaTop
    rect <- getViewCentralRect
    keepBand top rect =<< readIORef (gsWindowSize gs)   -- [KEEPPLACE] the size of the last list's window
    now <- getMonotonicTime
    built <- readIORef uiNotesBuiltRef
    there <- (\s -> s { usNotes = usNotes s `Set.intersection` built }) <$> uiSeenNow gs
    engineOn <- (/= 0) <$> rendererGetEnginePanelVisible
    when engineOn $ rendererSetEnginePanelVisible 0
    rendererSetHovertextVisible 0
    writeIORef uiHiddenRef (Just (UiHidden now there engineOn giveBack))
    putStrLn "[UIHIDDEN] the UI is hidden, F5 or Esc brings it back"
    hFlush stdout
{-# INLINE hideUiFor #-}

-- | Brings the UI back; says whether it was away. The word is for the log.
showUi :: String -> IO Bool
showUi why = do
  was <- atomicModifyIORef' uiHiddenRef (\h -> (Nothing, h))
  case was of
    Nothing -> pure False
    Just h -> do
      when (uhEngineWasOn h) $ rendererSetEnginePanelVisible 1
      textHidden <- readIORef objectTextHiddenRef
      rendererSetHovertextVisible (if textHidden then 0 else 1)
      uhGiveBack h
      putStrLn ("[UIHIDDEN] the UI is back (" ++ why ++ ")")
      hFlush stdout
      pure True
{-# INLINE showUi #-}

-- | Does a key's job when that key has just brought the UI back: nothing that was open closes. F1 or Ctrl + H would close
-- the very window it should show, and Ctrl + W one that nobody saw.
keepOpen :: GUIState -> IO a -> IO a
keepOpen gs job = do
  panels <- readIORef (gsPanelOpen gs)
  help <- readIORef (gsCommandsOpen gs)
  prefs <- readIORef (gsPrefsCenteredOpen gs)
  result <- job
  modifyIORef' (gsPanelOpen gs) (\now -> Map.unionWith (||) now panels)
  when help $ writeIORef (gsCommandsOpen gs) True
  when prefs $ writeIORef (gsPrefsCenteredOpen gs) True
  pure result

-- | F8, the text over objects; says whether it is hidden now. With the UI hidden the picture stays clean: the choice counts
-- from the moment the UI is back ('showUi').
toggleObjectText :: IO Bool
toggleObjectText = do
  toggleObjectTextHidden
  away <- uiIsHidden
  when away $ rendererSetHovertextVisible 0
  readIORef objectTextHiddenRef

uiSeenNow :: GUIState -> IO UiSeen
uiSeenNow gs = do
  panels <- readIORef (gsPanelOpen gs)
  let ellie :: (EllieState -> IORef (Maybe a)) -> IO Bool
      ellie ref = isJust <$> readIORef (ref (gsEllie gs))
  asks <- filterM snd
    [ ("a script's menu", isJust <$> readIORef (gsScriptDialog gs)), ("a script's web page", isJust <$> readIORef (gsLoadURLPrompt gs))
    , ("a script's teleport", isJust <$> readIORef (gsScriptTpPrompt gs)), ("a payment", isJust <$> readIORef (gsPayDialog gs))
    , ("an offer", isJust <$> readIORef (gsActiveModal gs)), ("the log-out question", readIORef (gsLogoutConfirmOpen gs))
    , ("a menu", isJust <$> readIORef (gsContextMenu gs)), ("a menu", isJust <$> readIORef (gsInvContextMenu gs))
    , ("the yes for a script that takes L$", isJust <$> readIORef (gsDebitAsk gs))
    , ("a group's fee", isJust <$> readIORef (gsGroupJoinAsk gs))
    -- Set when the person opens one (Ctrl + double-click on somebody), cleared by the next list, which shows it.
    , ("a conversation", readIORef (gsIMTabForceSelect gs))
    -- A command she wants to run, or the notice before the first question to a company. Both are asked in her window.
    , ("Ellie", if Map.findWithDefault False (T.pack "Ellie") panels then (||) <$> ellie elliePending <*> ellie ellieHeld else pure False) ]
  help <- readIORef (gsCommandsOpen gs)
  prefs <- readIORef (gsPrefsCenteredOpen gs)
  toasts <- readIORef (gsToasts gs)
  restart <- readIORef (gsRegionRestart gs)
  wallClock <- getCurrentTime
  pure UiSeen
    { usQuestions = map (T.pack . fst) asks
    , usWindows = Set.fromList ([T.pack "Help" | help] ++ [T.pack "Preferences (Ctrl+P)" | prefs]
        -- its window stands in the last minute only (renderRestartWarning)
        ++ [T.pack "The region restarts" | Just at <- [restart], let left = diffUTCTime at wallClock, left > 0, left <= 60]
        ++ Map.keys (Map.filter id panels))
    , usNotes = Set.fromList [tnId t | t <- toasts, not (null (tnActions t))]
    }
{-# INLINABLE uiSeenNow #-}

-- | The rule. @covered@ = the teleport screen or a consent page is in this frame's list.
uiRule :: Double -> Bool -> UiSeen -> UiHidden -> UiPart
uiRule now covered seen h
  | covered = UiBack (T.pack "the teleport screen or a consent page")
  | (q : _) <- usQuestions seen = UiBack q
  | (w : _) <- Set.toList (usWindows seen `Set.difference` usWindows (uhThere h)) = UiBack (T.pack "window " <> w)
  | not (usNotes seen `Set.isSubsetOf` usNotes (uhThere h)) = UiBack (T.pack "a note with buttons")
  | now - uhSince h < 2 = UiHint
  | otherwise = UiNothing

-- | Which part of the UI this frame sends; True = the list has to be sent anew even if nothing in it changed. hs-render,
-- once a frame.
uiPartNow :: GUIState -> Bool -> IO (UiPart, Bool)
uiPartNow gs covered = readIORef uiHiddenRef >>= \hidden -> case hidden of
  Nothing -> whole
  Just h -> do
    now <- getMonotonicTime
    seen <- uiSeenNow gs
    case uiRule now covered seen h of
      UiBack why -> showUi (T.unpack why) >> whole
      part -> writeIORef uiPartSentRef True >> pure (part, True)
 where
  whole = do
    anew <- readIORef uiPartSentRef
    when anew $ writeIORef uiPartSentRef False
    pure (UiAll, anew)
{-# INLINABLE uiPartNow #-}

-- | What a frame builds: the whole list of the panels, or, while the UI is hidden, only what "My avatar" does without its
-- window (Viewer.Frame.PanelSubmit). @due@ = it is time for a new list, @anew@ = the next list has to be sent anew.
uiBuild :: UiPart -> Bool -> Bool -> (Bool, Bool)
uiBuild part due anew
  | part `elem` [UiHint, UiNothing] = (False, due)
  | otherwise = (due || anew, False)

-- | The one line at the start: in the lower middle, no window, so nothing takes the mouse or the keyboard.
uiHiddenHint :: Int -> Int -> [UICmd]
uiHiddenHint w h = [DrawTextAt (fromIntegral w / 2) (fromIntegral h * 0.85) 0 (T.pack "UI hidden, F5 or Esc brings it back")]

-- | Keys that open something or type into it: F1, Enter, Tab and Ctrl + letter (AltGr = Ctrl + Alt types a letter, so not
-- with Alt). They bring the UI back first and then do their job.
keyNeedsUi :: Bool -> Bool -> Word -> Bool
keyNeedsUi ctrl alt key = key `elem` [0x70, 0x0D, 0x09] || (ctrl && not alt && key >= 0x41 && key <= 0x5A)
