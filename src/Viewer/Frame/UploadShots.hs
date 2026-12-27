{-# LANGUAGE OverloadedStrings #-}
-- | Pictures of the window "Upload a model", and how long it takes, without a login: the real window, the work behind it and the
-- engine, led by a small text file. It is one more of the offline pictures of the login menu ("Viewer.PreSession"):
--
-- > opengirl.exe --login-menu-replay-shot upload steps.txt
--
-- Nothing is sent, nothing is written, and what a mouse does is thrown away. One step in each line:
--
-- > room 0 60 1280 620     left, top, width, height: what the bars of a viewer with 1280 x 720 leave free
-- > scale 1.25             the UI scale; without this step the saved one
-- > theme 1                0 OpenGirl, 1 Cottage, 2 Goth; without this step the saved one
-- > open C:\models\tree.glb
-- > rest                   wait until the model and its pictures are there, then print what the window knows
-- > click 14031            as if somebody had clicked on the button with this number
-- > wait 2                 seconds
-- > shot tree_lighter      the engine writes the next picture into a file (engine/blink_catcher.h, only in a build for developers)
--
-- After the last step the program ends. tools/capture_upload_window.ps1 starts it and gives the pictures these names.
--
-- PIN_RENDER: all of it runs on the thread that draws the login menu.
module Viewer.Frame.UploadShots
  ( Step(..), readSteps
  , uploadShots
  ) where

import Data.Char (isAlphaNum, isAscii, isPrint, isSpace)
import Data.IORef
import Data.List (dropWhileEnd)
import Data.Maybe (isJust)
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTime)
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)

import Renderer.FFI (rendererApplyTheme, rendererBlinkFrame, rendererSetUiScale)
import Viewer.Frame.UploadWork (startUploadWork)
import Viewer.GUI.PanelState (loadUiScale)
import Viewer.GUI.UploadPanel
import Viewer.GUI.UploadWindow (Frame(..))
import Viewer.UITypes (UICmd(..), UIEvent(..))
import Viewer.Upload.Model (Finding(..))
import Viewer.Upload.Shown
import Viewer.Win32 (postQuitMessage)

data Step
  = Room !Float !Float !Float !Float
  | Scale !Float
  | Theme !Int
  | Open !FilePath
  | Rest
  | Click !Word32
  | Wait !Double
  | Shot !String
  deriving (Show, Eq)

-- | An empty line and one that begins with # count for nothing. Left = the first line that is none of the steps.
readSteps :: String -> Either String [Step]
readSteps text = sequence
  [ maybe (Left ("line " ++ show n ++ " is no step: " ++ take 100 line)) Right (stepOf line)
  | (n, line) <- zip [1 :: Int ..] (map trim (lines text)), not (null line), take 1 line /= "#" ]

stepOf :: String -> Maybe Step
stepOf line = case (word, numbers) of
  ("room", Just [left, top, wide, high]) | wide > 0, high > 0 -> Just (Room left top wide high)
  ("scale", Just [s]) | s >= 0.5, s <= 3                      -> Just (Scale s)
  ("theme", Just [n]) | n `elem` [0, 1, 2]                    -> Just (Theme (round n))
  ("click", Just [n]) | n >= 14000, n < 14100                 -> Just (Click (round n))
  ("wait", Just [s]) | s >= 0, s <= 600                       -> Just (Wait (realToFrac s))
  ("rest", Just [])                                           -> Just Rest
  ("open", _) | not (null rest)                               -> Just (Open rest)
  ("shot", _) | not (null rest), all inName rest              -> Just (Shot rest)
  _                                                           -> Nothing
  where
    (word, after) = break isSpace line
    rest          = trim after
    numbers       = traverse readMaybe (words after) :: Maybe [Float]
    inName c      = isAscii c && (isAlphaNum c || c `elem` ("-_" :: String))   -- it becomes the name of a file

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

data Now = Now
  { nowSteps   :: ![Step]     -- ^ the first one is being done
  , nowRoom    :: !Frame
  , nowSince   :: !Double     -- ^ the clock when this step began
  , nowAsked   :: !Double     -- ^ the clock at the last file or click: the time that is printed begins here
  , nowShown   :: !Shown      -- ^ what was there in the frame before ...
  , nowSame    :: !Int        -- ^ ... and in how many frames before that
  , nowDrawn   :: !Double     -- ^ the clock at the frame before
  , nowLongest :: !Double     -- ^ seconds: the longest time between two frames since then
  , nowOver    :: !Bool
  }

-- | What the login menu draws over itself in each frame.
uploadShots :: FilePath -> IO (IO [UICmd])
uploadShots file = do
  steps <- either (ioError . userError) pure . readSteps =<< readFile file
  scale <- loadUiScale
  start <- getMonotonicTime
  panel <- newUploadPanel
  ref   <- newIORef (Now steps (Frame scale 0 60 1280 620) start start nothingShown 0 start 0 False)
  say ("steps=" ++ show (length steps))
  pure $ do
    now <- readIORef ref
    if nowOver now then pure [] else do
      clock <- getMonotonicTime
      uploadPanelFrame startUploadWork True panel
      shown <- readIORef (upShown panel)
      rendererBlinkFrame usualFrame
      next  <- oneStep panel clock now
        { nowShown = shown, nowSame = if shown == nowShown now then nowSame now + 1 else 0
        , nowDrawn = clock, nowLongest = max (nowLongest now) (clock - nowDrawn now) }
      writeIORef ref $! next
      if nowOver next then pure [] else map always <$> renderUploadPanel panel (nowRoom next)
  where
    -- A place that somebody has given the window before does not count here.
    always (SetWindowPos x y) = SetWindowPosAlways x y
    always command            = command
{-# INLINABLE uploadShots #-}

-- | One step at most in each frame, so that every one of them is drawn.
oneStep :: UploadPanel -> Double -> Now -> IO Now
oneStep panel clock now = case nowSteps now of
  [] -> do
    closeUploadPanel panel
    say "END"
    postQuitMessage
    pure now { nowOver = True }
  step : later ->
    let on n    = pure n { nowSteps = later, nowSince = clock }
        asked n = n { nowAsked = clock, nowSame = 0, nowLongest = 0 }
        room    = nowRoom now
    in case step of
      Room left top wide high -> on now { nowRoom = room { frameLeft = left, frameTop = top, frameWide = wide, frameHigh = high } }
      Scale s    -> rendererSetUiScale (realToFrac s) >> on now { nowRoom = room { frameScale = s } }
      Theme n    -> rendererApplyTheme (fromIntegral n) >> on now
      Open path  -> say ("open " ++ path) >> dropFiles panel [path] >> on (asked now)
      Click i    -> say ("click " ++ show i) >> uploadPanelEvent (const (pure ())) panel (ButtonClicked i) >> on (asked now)
      Wait s | clock - nowSince now >= s -> on now
             | otherwise                 -> pure now
      Rest | atRest now                       -> say (told clock now) >> on now
           | clock - nowSince now >= restLimit -> say "FAILED: it never came to rest" >> pure now { nowSteps = [] }
           | otherwise                        -> pure now
      -- The engine looks at the number when the next frame begins, and writes that one. Then it needs a moment: it writes one
      -- picture at a time, each into a folder that has the second of the clock in its name.
      Shot name  -> say ("shot " ++ name) >> rendererBlinkFrame shotFrame >> pure now { nowSteps = Wait 2 : later, nowSince = clock }
  where restLimit = 180

-- | The numbers of frames that the engine is told: the one that it writes (OPENGIRL_BLINK_TEST_DUMP_AT), and all the others.
shotFrame, usualFrame :: Word64
shotFrame  = 240
usualFrame = 60

-- | Nothing has changed for about a second, and nothing is being worked on.
atRest :: Now -> Bool
atRest now = nowSame now >= 40 && case shownFile (nowShown now) of
  NoFile        -> False
  ReadingFile _ -> False
  FileIsRead _  -> not (shownDrawing (nowShown now) || shownMaking (nowShown now)) && maybe True numbersThere (shownModel (nowShown now))
  _             -> True

-- | Each of the three buttons says what the land impact would be. Where there are no buttons there is nothing to wait for.
numbersThere :: ShownModel -> Bool
numbersThere m = not (mayBeLighter m) || all (isJust . lightImpact m) [minBound .. maxBound]

told :: Double -> Now -> String
told clock now = "rest after " ++ show (tenths (clock - nowAsked now)) ++ " s, longest time between two frames "
  ++ show (tenths (1000 * nowLongest now)) ++ " ms: " ++ case (shownFile shown, shownModel shown) of
    (FileNotRead name f, _)  -> "cannot read " ++ T.unpack name ++ ": " ++ T.unpack (findingText f)
    (NewerNotRead name f, _) -> "cannot read the new " ++ T.unpack name ++ ": " ++ T.unpack (findingText f)
    (_, Just m)  -> T.unpack (modelName m) ++ ", about " ++ show (impactAbout (modelImpact m)) ++ " land impact, triangles "
                    ++ unwords (map (show . detailTriangles) (modelDetails m)) ++ ", with each look "
                    ++ unwords [ maybe "?" (maybe "none" (show . impactAbout)) (lightImpact m l) | l <- [minBound .. maxBound] ]
                    ++ ", pictures " ++ show (length (shownFilled shown))
                    ++ ", findings " ++ show (length (modelFindings m))
    (_, Nothing) -> "no model"
  where shown    = nowShown now
        tenths x = fromIntegral (round (10 * x) :: Int) / 10 :: Double

-- | Our lines are read by a script, and a letter that the console does not know would end the program.
say :: String -> IO ()
say line = putStrLn ("[UPLOAD-SHOT] " ++ map (\c -> if isAscii c && isPrint c then c else '?') line) >> hFlush stdout
