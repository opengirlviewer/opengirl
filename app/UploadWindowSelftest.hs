{-# LANGUAGE OverloadedStrings #-}
-- | The window "Upload a model" (Viewer.GUI.UploadWindow), without the engine and without a file.
--
-- 1. Every state of the file, the model and the price, in eight sizes of the viewer's window: the commands are played the way
--    ImGui plays them ('obey'), and then nothing may lie outside of its window or on top of something else, no text may be longer
--    than its place, no picture may be stretched or lie in something that scrolls, no number may be used twice, and the large
--    button stays where it is whatever the price does.
-- 2. The words that somebody has to read before he pays, for each state of the price, and that the right side says them in full in all
--    eight sizes. The buttons for lighter levels: when they are there, what a click does, and that nothing moves while other levels are made.
-- 3. 20,000 random stories of a creator who clicks too fast, a file that changes and a price that comes late. The window may ask
--    to pay only with a price for exactly this model and shape, a tick made for exactly this price, nothing left to fix, and
--    0.7 s after the button first showed the price; once for each price. When nobody knows whether an upload went through it
--    offers no second one.
-- 4. This version cannot upload ('NoUploadYet'): whatever is clicked, ticked, pulled or typed, in whatever state the window is, it
--    asks for nothing but a file, and it has no button for a price, none that pays and no box to tick. That nothing else in the
--    viewer can upload either is shown by the gate (test/Gate/NoUpload.hs).
-- 5. --neg-tick-stays, --neg-no-wait, --neg-retry-button, --neg-too-early, --neg-early-button: a window with a planted mistake,
--    which must FAIL by the rule named after it. A good run tries all five.
module Main (main) where

import Control.Monad (foldM, forM_, unless, when)
import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import Data.List (nub, sortOn, (\\))
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hSetEncoding, stdout, utf8)

import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.GUI.UploadWindow
import Viewer.UITypes (KitOp(..), UICmd(..), UIEvent(..))
import Viewer.Upload.Model (Finding(..), Kind(..), Level(..), Vec3(..))
import Viewer.Upload.Shown
import Viewer.Upload.Words (readerSays)

main :: IO ()
main = do
  hSetEncoding stdout utf8
  args <- getArgs
  case [ judged rule bent | (name, rule, bent) <- bentWindows, name `elem` args ] of
    result : _ -> case result of
      Left why -> failed (T.unpack why)
      Right _  -> putStrLn "no rule has noticed the planted mistake"
    [] -> do
      let wrongDrawings = concatMap faultsOf cases
          wrongWords    = concatMap missing sayings ++ smallFacts
          told          = tellStories real
          tooEarly      = either (: []) (const []) (early real)
          bentPasses    = [ name | (name, rule, bent) <- bentWindows, not (failsBy rule (judged rule bent)) ]
      forM_ (take 15 wrongDrawings) (say . ("drawing: " ++))
      forM_ wrongWords (say . ("words: " ++))
      forM_ tooEarly (say . T.unpack)
      forM_ bentPasses (\name -> say ("bent: " ++ name ++ " does not fail by its own rule"))
      paid <- case told of
        Left why   -> say (T.unpack why) >> pure 0
        Right paid -> pure paid
      when (paid < 1000) (say ("stories: only " ++ show paid ++ " of them came to paying, so they prove little"))
      unless (null wrongDrawings && null wrongWords && null tooEarly && null bentPasses && paid >= 1000) exitFailure
      putStrLn ("UPLOAD_WINDOW_SELFTEST PASS drawings=" ++ show (length cases) ++ " stories=" ++ show storyCount ++ " paid=" ++ show paid
                ++ " bent=" ++ show (length bentWindows))
  where
    say why    = putStrLn ("UPLOAD_WINDOW_SELFTEST FAIL " ++ why)
    failed why = say why >> exitFailure
    failsBy rule = either ((rule <> ":") `T.isPrefixOf`) (const False)

-- ------------------------------------------------------------------------------------------------ what the engine does with the commands

-- | Pixels, from the corner of the window.
data Rect = Rect !Float !Float !Float !Float      -- left, top, wide, high

instance Show Rect where
  show (Rect x y w h) = unwords [ show (round n :: Int) | n <- [x, y, w, h] ]

-- | A window or a child of it, while its things are being put into it.
data Inside = Inside
  { inName   :: !Text
  , inRoom   :: !Rect                      -- ^ where its things may lie
  , inCorner :: !(Float, Float)
  , inWide   :: !Float
  , inStart  :: !Float                     -- ^ where a line begins, from its corner
  , inRight  :: !Float                     -- ^ where a text is broken
  , inGap    :: !Float                     -- ^ between two lines
  , inFonts  :: !Int                       -- ^ how many fonts were pushed when it began
  , inCursor :: !(Float, Float)
  , inLast   :: !(Float, Float, Float)     -- ^ of the last thing: its right end, its top, and how high its line is
  , inLine   :: !Float                     -- ^ how high the line is so far
  }

data Thing = Thing
  { thingIn   :: ![Text]                   -- ^ the windows around it, the nearest first
  , thingRoom :: !Rect
  , thingWhat :: !UICmd
  , thingRect :: !Rect
  }

data Engine = Engine
  { enInside :: ![Inside]                  -- ^ the innermost first
  , enFonts  :: ![Float]                   -- ^ how high, in pixels
  , enKit    :: !Float
  , enSize   :: !(Float, Float)
  , enThings :: ![Thing]                   -- ^ the last one first
  , enDone   :: !Bool
  , enSuite  :: !Int                       -- ^ how deep the child is that has the look of the suite now, 0 = none has it
  }

play :: Float -> [UICmd] -> Either String ([Thing], (Float, Float))
play s cmds = do
  end <- foldM (obey s) (Engine [] [] 1 (0, 0) [] False 0) cmds
  unless (enDone end) (Left "the window has no end")
  pure (reverse (enThings end), enSize end)

-- | The sizes of the style: engine/overlay_system.cpp:886-904, x 1.5 x the scale, cut to whole pixels.
style :: Float -> Float -> Float
style s x = fromIntegral (truncate (1.5 * s * x) :: Int)

rounded' :: Float -> Float
rounded' x = fromIntegral (floor (x + 0.5) :: Int)

titleHigh :: Float -> Float
titleHigh s = rounded' (20 * s) + 2 * style s 3

scrolling :: [Text]
scrolling = ["##upload_findings", "##upload_why", "##upload_message", "##upload_rights"]

obey :: Float -> Engine -> UICmd -> Either String Engine
obey s en cmd = case cmd of
  SetWindowPos _ _ | outside        -> Right en
  SetWindowSizeAlways w h | outside -> Right en { enSize = (w, h) }
  BeginWindowClose _ name | outside, not (enDone en) ->
    let (w, h) = enSize en
        first  = (style s 10, titleHigh s + style s 8)
    in Right en { enInside = [ Inside name (Rect (fst first) (titleHigh s) (w - 2 * fst first) (h - titleHigh s - style s 8)) (0, 0) w (fst first)
                                 (w - fst first) (style s 4) (length (enFonts en)) first (fst first, snd first, 0) 0 ] }
  _ | outside -> Left ("outside of the window: " ++ brief)
  EndWindow -> case enInside en of
    [ here ] | inFonts here == length (enFonts en), enSuite en == 0 -> Right en { enInside = [], enDone = True }
    _ -> Left "the window ends inside a child, or with a font or a look that was not taken back"
  BeginChild name w h _         -> child name w h (style s 4)
  BeginChildSpaced name w h _ f -> child name w h (style s 4 * f)
  EndChild -> case enInside en of
    here : rest@(_ : _) | inFonts here == length (enFonts en), enSuite en < length (enInside en) ->
      let Rect _ _ w h = inRoom here in put (BeginChild (inName here) w h False) w h en { enInside = rest }
    _ -> Left "a child ends that has not begun, or with a font or a look that was not taken back"
  PushFont size _ -> Right en { enFonts = rounded' (size * s) : enFonts en }
  PopFont -> case (enFonts en, enInside en) of
    (_ : fonts, here : _) | length fonts >= inFonts here -> Right en { enFonts = fonts }
    _ -> Left "a font is taken back that was not pushed here"
  SetCursorPos x y -> change (\here -> here { inCursor = (x, y) })
  SameLine         -> change (\here -> let (x, y, h) = inLast here in here { inCursor = (x + style s 6, y), inLine = h })
  SameLineAt x     -> change (\here -> let (_, y, h) = inLast here in here { inCursor = (x, y), inLine = h })
  Spacer h         -> put cmd 0 h en
  UIText t           -> text t
  ColorText t _ _ _  -> text t
  TextButton _ t _ _ _ -> put cmd (textWidth font (visible t)) font en
  ButtonToolbar _ t _  -> put cmd (textWidth font (visible t) + 2 * style s 8) (font + 2 * style s 3) en
  ButtonSized _ t w h
    | textWidth font (visible t) + 2 * style s 8 > w -> Left ("the button is too small for its words: " ++ T.unpack t)
    | font + 2 * style s 3 > h -> Left ("the words hang out of the button, it is " ++ show h ++ " high: " ++ T.unpack t)
    | otherwise -> put cmd w h en
  Checkbox _ t _ -> put cmd (font + 2 * style s 3 + style s 6 + textWidth font (visible t)) (font + 2 * style s 3) en
  SliderFloatMetres _ _ v low high
    | low <= 0 || low >= high || v < low || v > high -> Left ("a slider that cannot be: " ++ brief)
    | otherwise -> put cmd (maybe 0 (\here -> fromIntegral (truncate (0.65 * inWide here) :: Int)) (listToMaybe (enInside en))) (font + 2 * style s 3) en
  Picture _ w h           -> put cmd w h en
  PictureButton _ _ w h _ -> put cmd w h en
  DragArea _ w h          -> put cmd w h en
  Kit KitStyleBegin _ _ k _ _        -> Right en { enKit = k }
  Kit KitStyleEnd _ _ _ _ _          -> Right en
  Kit KitSuiteBegin _ _ _ _ _ | enSuite en == 0                    -> Right en { enSuite = length (enInside en) }
  Kit KitSuiteEnd _ _ _ _ _   | enSuite en == length (enInside en) -> Right en { enSuite = 0 }
  Kit KitSuiteCardIcon _ _ size _ _  -> put cmd size size en
  Kit KitSuiteCaption _ t w _ _
    | textWidth font (T.filter (/= '\x1E') t) > w + 1 -> Left ("longer than the place it stands in the middle of: " ++ T.unpack t)
    | otherwise -> put cmd w font en
  Kit op _ t _ w h | op `elem` [KitButton, KitDisabledButton] ->
    -- Its font is 14 px high as a browser counts them (UiKit::fontPixels). That is 17 px of ImGui's for Inter, the widest one.
    if textWidth (17 * s) t + 24 * enKit en > w * enKit en then Left ("the button is too small for its words: " ++ T.unpack t) else put cmd (w * enKit en) (h * enKit en) en
  _ -> Left ("this window should not need it: " ++ brief)
  where
    outside = null (enInside en)
    brief   = take 90 (show cmd)
    font    = case enFonts en of { f : _ -> f; [] -> rounded' (20 * s) }
    visible = fst . T.breakOn "##"
    change f = case enInside en of
      here : rest -> Right en { enInside = f here : rest }
      []          -> Left ("outside of the window: " ++ brief)
    child name w h gap = case enInside en of
      here : _ | w >= 1 && h >= 1 ->
        let (x, y) = inCursor here
            corner = (fst (inCorner here) + x, snd (inCorner here) + y)
            bar    = if name `elem` scrolling then style s 12 else 0
        in Right en { enInside = Inside name (Rect (fst corner) (snd corner) w h) corner w 0 (w - bar) gap (length (enFonts en)) (0, 0) (0, 0, 0) 0 : enInside en }
      _ -> Left ("a child without a size: " ++ brief)
    text t = case enInside en of
      here : _ | room >= font -> let n = rowsOf font room t in put cmd (if n == 1 then min room (textWidth font t) else room) (fromIntegral n * font) en
        where room = inRight here - fst (inCursor here)
      _ -> Left ("no room for a text: " ++ T.unpack t)

put :: UICmd -> Float -> Float -> Engine -> Either String Engine
put cmd w h en = case enInside en of
  []          -> Left "outside of the window"
  here : rest ->
    let (x, y) = inCursor here
        row    = max (inLine here) h
        thing  = Thing (map inName (here : rest)) (inRoom here) cmd (Rect (fst (inCorner here) + x) (snd (inCorner here) + y) w h)
    in Right en { enInside = here { inCursor = (inStart here, y + row + inGap here), inLast = (x + w, y, row), inLine = 0 } : rest
                , enThings = thing : enThings en }

-- | How many rows a text needs: word by word, and inside a word that is too long for a row of its own.
rowsOf :: Float -> Float -> Text -> Int
rowsOf size room = sum . map (go 1 0 . T.splitOn " ") . T.splitOn "\n"
  where
    space = textWidth size " "
    go :: Int -> Float -> [Text] -> Int
    go n _ [] = n
    go n x (w : ws)
      | x > 0 && x + space + long <= room = go n (x + space + long) ws
      | otherwise = go (n + (if x > 0 then 1 else 0) + extra) (long - fromIntegral extra * room) ws
      where long  = textWidth size w
            extra = max 0 (ceiling (long / room) - 1)

-- ------------------------------------------------------------------------------------------------ 1. the drawings

data Case = Case
  { caseName  :: String
  , caseFrame :: Frame
  , caseState :: WindowState
  , caseShown :: Shown
  , casePrice :: PriceNow
  }

faultsOf :: Case -> [String]
faultsOf c = map (\why -> caseName c ++ ": " ++ why) $ case play s cmds of
  Left why -> [why]
  Right (things, (w, h)) -> concat
    [ [ "the window is " ++ show (w, h) ++ ", there is room for " ++ show (frameWide frame, frameHigh frame) | w > frameWide frame || h > frameHigh frame ]
    , [ "the window is " ++ show (w, h) ++ " at scale 1" | s == 1, w > 1240 || h > 640 ]
    , [ "the window has another name" | length (filter (== panelWindowCommand "MeshUpload") cmds) /= 1 ]
    , [ "the number " ++ show i ++ " twice" | i <- nub (ids \\ nub ids) ]
    , [ "the number " ++ show i ++ " belongs to somebody else" | i <- ids, i < 14000 || i > 14099 ]
    , [ "the name " ++ show n ++ " twice in the same window" | let ns = [ (thingIn t, n') | t <- things, Just n' <- [labelOf (thingWhat t)] ], (_, n) <- nub (ns \\ nub ns) ]
    , [ "cut off after 127 bytes: " ++ T.unpack n | t <- things, Just n <- [labelOf (thingWhat t)], BS.length (TE.encodeUtf8 n) > 127 ]
    , [ "outside of " ++ T.unpack (T.unwords (take 1 (thingIn t))) ++ " (" ++ show (thingRoom t) ++ "): " ++ told t | t <- things, sticksOut t ]
    , [ "one on top of the other: " ++ told a ++ " | " ++ told b | (n, a) <- zip [1 ..] things, not (meant a), not (scrolls a), b <- drop n things, not (meant b), thingIn a == thingIn b, covers a b ]
    , [ "a picture that scrolls: " ++ told t | t <- things, isPicture (thingWhat t), any (`elem` scrolling) (thingIn t) ]
    , [ "a picture between two pixels: " ++ told t | t <- things, isPicture (thingWhat t), let Rect x y a b = thingRect t, any (\n -> n /= rounded' n) [x, y, a, b] ]
    , [ "a picture of another size than was asked for, or one that is not there: " ++ told t | t <- things, not (asWished (thingWhat t)) ]
    , [ "the card with the price ends at " ++ show (y + high) | t <- things, BeginChild "##upload_price" _ _ _ <- [thingWhat t]
                                                             , let Rect _ y _ high = thingRect t, abs (y + high + style s 8 - h) > 1 ]
    , [ "the large button does not stay in its place: " ++ show b | Just usual <- [usualPlace c], Just b <- [largeButton things], show b /= usual ] ]
  where
    frame = caseFrame c
    s     = frameScale frame
    cmds  = uploadWindow frame (caseState c) (caseShown c) (casePrice c)
    ids   = concatMap idsOf cmds
    wants = uploadWishes frame (caseState c) (caseShown c)
    told t = take 70 (show (thingWhat t)) ++ " at " ++ show (thingRect t)
    sticksOut t = x < x' - 0.5 || x + w > x' + w' + 0.5 || y < y' - 0.5 || (y + h > y' + h' + 0.5 && not (scrolls t))
      where Rect x y w h     = thingRect t
            Rect x' y' w' h' = thingRoom t
    scrolls t = any (`elem` scrolling) (take 1 (thingIn t))
    covers a b = min (x + w) (x' + w') - max x x' > 1 && min (y + h) (y' + h') - max y y' > 1
      where Rect x y w h     = thingRect a
            Rect x' y' w' h' = thingRect b
    -- The area that turns the large picture lies on it, and so do the words that stand in for a picture.
    meant t = case thingWhat t of
      DragArea _ _ _ -> True
      Picture _ _ _  -> True
      _              -> False
    isPicture cmd = case cmd of
      Picture _ _ _           -> True
      PictureButton _ _ _ _ _ -> True
      DragArea _ _ _          -> True
      _                       -> False
    asWished cmd = case cmd of
      Picture slot w h           -> slot == there bigSlot && (w, h) == size (wishBig wants)
      DragArea _ w h             -> (w, h) == size (wishBig wants)
      PictureButton i slot w h _ -> Just slot == (there <$> lookup i slots) && (w, h) == size (if i < solidId minBound then wishSmall wants else wishSolids wants)
      _                          -> True
    slots   = [ (levelId n, detailSlot n) | n <- [0 .. 3] ] ++ [ (solidId solid, solidSlot solid) | solid <- [minBound .. maxBound] ]
    -- The engine keeps the picture of the file before. So what is not there yet has to be a plain box.
    there slot = fromIntegral (if slot `elem` shownFilled (caseShown c) then slot else emptySlot)
    size (a, b) = (fromIntegral a, fromIntegral b)

-- | Where the large button is while a price is asked for. It has to be there in every other state too.
usualPlace :: Case -> Maybe String
usualPlace c = case casePrice c of
  NoUploadYet -> Nothing
  _ | isJust (shownModel (caseShown c)) -> either (const Nothing) (fmap show . largeButton . fst)
        (play (frameScale (caseFrame c)) (uploadWindow (caseFrame c) newWindowState (caseShown c) AskingPrice))
    | otherwise -> Nothing

largeButton :: [Thing] -> Maybe Rect
largeButton things = listToMaybe [ thingRect t | t <- things, take 1 (thingIn t) == ["##upload_price"], Kit op i _ _ _ _ <- [thingWhat t]
                                               , op `elem` [KitButton, KitDisabledButton], i /= askId ]

idsOf :: UICmd -> [Word32]
idsOf cmd = case cmd of
  TextButton i _ _ _ _            -> [i]
  ButtonSized i _ _ _             -> [i]
  ButtonToolbar i _ _             -> [i]
  Checkbox i _ _                  -> [i]
  SliderFloatMetres i _ _ _ _     -> [i]
  PictureButton i _ _ _ _         -> [i]
  DragArea i _ _                  -> [i]
  Kit KitButton i _ _ _ _         -> [i]
  Kit KitDisabledButton i _ _ _ _ -> [i]
  _                               -> []

-- | What ImGui tells two things apart by. These are cut off after 127 bytes, other texts are not.
labelOf :: UICmd -> Maybe Text
labelOf cmd = case cmd of
  BeginChild n _ _ _              -> Just n
  TextButton _ n _ _ _            -> Just n
  ButtonSized _ n _ _             -> Just n
  ButtonToolbar _ n _             -> Just n
  Checkbox _ n _                  -> Just n
  SliderFloatMetres _ n _ _ _     -> Just n
  Kit KitButton _ n _ _ _         -> Just n
  Kit KitDisabledButton _ n _ _ _ -> Just n
  _                               -> Nothing

cases :: [Case]
cases =
  [ Case (unwords [frameName, fileName, modelSays, priceName, stateName]) frame state shown price
  | (frameName, frame) <- frames, (n, (fileName, file)) <- zip [0 :: Int ..] files, (modelSays, model, heavy) <- models
  , let shown = Shown file model (if heavy then [] else [ s | s <- allSlots, n == 0 || (s + n) `mod` 3 /= 0 ]) False heavy (modelSays == beingMade)     -- some are not there yet
  , (priceName, price) <- prices, (stateName, state) <- states shown price ]

-- | What is left between the bars (Viewer.GUI.Panels.dockBand): menu, status and toolbar.
frames :: [(String, Frame)]
frames = [ (show (round w :: Int) ++ "x" ++ show (round h :: Int) ++ "@" ++ show s, between s w h)
         | (s, w, h) <- [(1, 1280, 720), (1.25, 1280, 720), (1, 1920, 1080), (1.5, 3840, 2160), (2, 1920, 1080), (1.5, 1280, 720), (2, 1280, 720), (0.5, 1366, 768)] ]

between :: Float -> Float -> Float -> Frame
between s w h = Frame s 0 above w (h - above - up (34.5 * s))
  where above = titleHigh s + up (30 * s)
        up x  = fromIntegral (ceiling x :: Int)

files :: [(String, FileNow)]
files =
  [ ("no file", NoFile), ("read", FileIsRead "Armchair.glb"), ("reading", ReadingFile longName), ("long name", FileIsRead longName)
  , ("broken", FileNotRead "Armchair.glb" (readerSays CompressedModel [])), ("newer broken", NewerNotRead longName (readerSays FileCutOff []))
  , ("strange", FileNotRead "\x6905\x5B50\x6905\x5B50.glb" (readerSays StrangeText [])) ]
  where longName = T.replicate 80 "W" <> ".glb"

models :: [(String, Maybe ShownModel, Bool)]
models =
  [ ("nothing", Nothing, False)
  , ("chair", Just chair, False)
  , ("chair with advice", Just chair { modelFindings = [noLevels, readerSays MovedPicture ["Wood"]] }, False)
  , ("chair with our levels", Just ourChair, False)
  , (beingMade, Just ourChair, False)
  , ("set of chairs", Just chair { modelObjects = 1234, modelName = T.replicate 60 "Wm", modelSolids = [FromFile, OneBox, OneWrap, LooseParts], modelSolid = FromFile
                                 , modelImpact = Impact 617 1.62 (Just 0.36) }, False)
  , ("coat", Just chair { modelName = "Coat", modelWorn = True, modelSolids = [OneWrap] }, False)
  , ("broken chair", Just chair { modelFindings = [mustFix, noLevels] }, False)
  , ("nothing of it can be sent", Just cannotGo, False)
  , ("heavy", Just chair { modelObjects = 3000, modelImpact = Impact 1500 1250.4 Nothing }, True)
  , ("tree", Just chair { modelName = "Tree", modelImpact = Impact 137 136.5 (Just 0.36), modelLeaves = True }, False)
  , ("lighter tree", Just ourChair { modelName = "Tree", modelImpact = Impact 1234 1234.5 Nothing, modelFindings = [noLevels], modelLeaves = True, modelLight = Lighter
                                   , modelLights = [(AsItLooks, [(OneWrap, Impact 12345 12345.6 Nothing)]), (Lightest, [])] }, False)
  , ("everything", Just chair { modelFindings = sortOn findingLevel (concat [ [readerSays k [T.replicate 50 "W", "", "a b"], Finding k MustFix [T.replicate 80 "W"] "" [T.replicate 200 "W"]] | k <- [minBound .. maxBound] ]) }, False)
  , ("ring", Just chair { modelName = "", modelSize = Vec3 0.021 0.021 0.0006, modelDetails = far [0.05, 0.19, 0.36], modelAway = 0.03, modelReach = (0.015, 0.5) }, False)
  , ("house", Just chair { modelSize = Vec3 38.25 21.5 11, modelDetails = far [98.4, 370, 690], modelAway = 60, modelReach = (30, 966), modelImpact = Impact 96 95.7 (Just 12.3) }, False) ]

chair :: ShownModel
chair = ShownModel
  { modelNumber = 1, modelName = "Armchair", modelSize = Vec3 0.85 0.8 0.95, modelWorn = False, modelObjects = 1, modelFindings = []
  , modelDetails = far [3.06, 11.6, 21.8], modelSolids = [OneWrap, OneBox, LooseParts, ExactTriangles], modelSolid = OneWrap
  , modelAway = 2.4, modelReach = (1.2, 30.5), modelImpact = Impact 2 1.62 (Just 0.36), modelLeaves = False, modelLight = AsItLooks, modelLights = [] }

-- | A tree: with the true look it costs seven times as much as with the lightest one.
threePrices :: ShownModel
threePrices = ourChair { modelName = "Tree", modelLeaves = True, modelImpact = Impact 166 165.8 (Just 2.1)
                       , modelLights = [(Lighter, [(OneBox, Impact 7 6.8 (Just 0.3)), (OneWrap, Impact 39 39.1 (Just 2.1))]), (Lightest, [(OneWrap, Impact 21 21 (Just 2.1))])] }

-- | The same chair, but its file brings no lower levels, so we have made them.
ourChair :: ShownModel
ourChair = chair { modelDetails = zipWith (\ours d -> d { detailMade = ours, detailOwn = detailOwn d && not ours }) [False, True, True, True] (far [3.06, 11.6, 21.8]) }

-- | It has nine materials, so nothing of it can be written: no level and no weight. This is what the reader makes of an empty plan.
cannotGo :: ShownModel
cannotGo = chair { modelName = "Swatches", modelObjects = 0, modelFindings = [mustFix], modelDetails = replicate 4 (Detail 0 0 False False 0)
                 , modelSolids = [OneWrap], modelImpact = Impact 1 0 (Just 0) }

-- | The name of the one whose levels are just being made anew.
beingMade :: String
beingMade = "chair that gets lighter levels"

far :: [Double] -> [Detail]
far changes = [ Detail from triangles own False 0.25 | (from, triangles, own) <- zip3 (0 : changes) [3592, 1240, 420, 207000] [True, True, True, False] ]

mustFix, noLevels :: Finding
mustFix  = Finding TooLarge MustFix ["Seat"] "1 object is longer than 64 m (70 m). That is the largest size in Second Life." ["In Blender: press S, type 0.1 and press Enter."]
noLevels = Finding NoLowerLevels ShouldFix ["Armchair"] "1 object has no lower levels of detail. Second Life then shows the full model from any distance, and that raises the land impact." ["In Blender: duplicate the object once for each level."]

twentyThree :: Price
twentyThree = Price 23 (Just 1204) 2

prices :: [(String, PriceNow)]
prices =
  [ ("no upload yet", NoUploadYet), ("not asked", NotAsked), ("asking", AskingPrice), ("no price", NoPrice "Second Life did not answer." ["Try again in a minute."])
  , ("price", Priced twentyThree), ("price too high", Priced (Price 1234567 (Just 12) 1250)), ("price without balance", Priced (Price 10 Nothing 1))
  , ("sending", Sending twentyThree), ("uploaded", Uploaded (T.replicate 80 "W") 1234567), ("refused", Refused (T.replicate 40 "Many words. ") [T.replicate 300 "W", "Try another shape."])
  , ("not known", NotKnown "Armchair") ]

-- | A window that was just opened, one that somebody has worked with, and one with a price that can be paid.
states :: Shown -> PriceNow -> [(String, WindowState)]
states shown price =
  [ ("new", uploadSeen 100 shown price newWindowState)
  , ("used", clicks [ ButtonClicked (stepsId 0), ButtonClicked (pageId InsideOutPage), SliderChanged awayId 12, ButtonClicked (solidId ExactTriangles) ]
               (strangerDropped (replicate 200 'W') newWindowState))
  , ("ticked", payReady shown price) ]
  where clicks events st = foldl (\w e -> fst (uploadEvent e w shown price)) st events

payReady :: Shown -> PriceNow -> WindowState
payReady shown price = fst (uploadEvent (CheckboxToggled tickId True) looked shown price)
  where looked = foldl (\st now -> uploadSeen now shown price st) newWindowState [100, 100.25, 100.5, 100.75, 101]

-- ------------------------------------------------------------------------------------------------ 2. the words, and small things

-- | What has to stand in the window, and what must not.
data Saying = Saying String Shown PriceNow (Shown -> PriceNow -> WindowState) [Text] [Text]

sayings :: [Saying]
sayings =
  [ Saying "nothing open" nothingShown NoUploadYet new
      [ "Drop a model here, or open one.", "This version looks at your model and checks it. It cannot upload yet.", "Open a file..."
      , "From Blender: File > Export > glTF 2.0 (.glb or .gltf).", "There, tick Include > Visible Objects and Data > Mesh > Apply Modifiers." ] []
  , Saying "nothing open, in a version that uploads" nothingShown NotAsked new ["Drop a model here, or open one.", "Open a file..."] ["cannot upload"]
  , Saying "reading" nothingShown { shownFile = ReadingFile "Armchair.glb" } NoUploadYet new ["Reading Armchair.glb ..."] []
  , Saying "cannot be read" nothingShown { shownFile = FileNotRead "Armchair.glb" mustFix } NoUploadYet new
      ["We cannot read Armchair.glb yet.", findingText mustFix, T.unwords (findingFix mustFix), "Fix it and export again: this window follows by itself."] ["open the new file"]
  , Saying "a file of another kind" nothingShown { shownFile = FileNotRead "chair.dae" mustFix } NoUploadYet new
      ["We cannot read chair.dae yet.", "Then open the new file, or drop it here."] ["this window follows by itself"]
  , Saying "another file dropped" nothingShown NoUploadYet (\_ _ -> strangerDropped "wood.png" newWindowState) ["We cannot read wood.png. It has to be a .glb or .gltf file."] []
  , Saying "ready" ready NoUploadYet new
      [ "Your model is ready", "Armchair.glb", "85 cm wide, 80 cm deep, 95 cm high", "You stand 2.4 m away", "pull to walk back", "What people see from where they stand"
      , "Up to 3 m", "3 to 12 m", "12 to 22 m", "Further", "3,592 triangles", "from your file", "not in your file", "about 2", "Our estimate. Shape 2, physics under 1; the larger one counts."
      , "As if foil were put around it.", "This version looks at your model and checks it. It cannot upload yet.", "Change it in Blender and export again: this window follows by itself." ]
      ["Upload for", "I made this", "Nothing is charged", "Ask for the price", "True to the look", "Lightest", "Making them"]
  , Saying "our levels" (ours ourChair) NoUploadYet new ["What people see", "True to the look", "Lighter", "Lightest", "made for you", "Lightest: for things in the background"] ["from where they stand", "distances for this size", "Making them"]
  , Saying "our levels are being made" (ours ourChair) { shownMaking = True } NoUploadYet new ["What people see", "Making them ...", "True to the look", "Lighter", "Lightest"] []
  , Saying "leaves without levels of ours" (leaves chair) NoUploadYet new ["True to the look", "Lighter", "Lightest"] []
  , Saying "our levels, and somebody wears another part" (ours ourChair { modelWorn = True, modelSolids = [OneWrap] }) NoUploadYet new ["What people see from where they stand", "distances for this size, at the usual detail setting"] ["True to the look", "Lightest"]
  , Saying "our levels in the file before" (ours ourChair) { shownFile = FileNotRead "Vase.glb" mustFix } NoUploadYet new ["What people see from where they stand"] ["True to the look", "Lightest"]
  , Saying "only Second Life knows the physics" (ours ourChair { modelImpact = Impact 2 1.62 Nothing }) NoUploadYet new ["Our estimate. Shape 2. Only Second Life knows what the physics weighs."] []
  -- A half is rounded up, as in the land impact itself.
  , Saying "a half" (ours ourChair { modelImpact = Impact 3 2.5 (Just 0.5) }) NoUploadYet new ["about 3", "Our estimate. Shape 3, physics 1; the larger one counts."] []
  , Saying "ten pebbles" (ours pebbles) NoUploadYet new
      ["about 5", "Our estimate. Shape 1, physics 2, and every object counts at least a half."] ["the larger one counts"]
  , Saying "ten pebbles, and only Second Life knows the physics" (ours pebbles { modelImpact = Impact 5 1.2 Nothing }) NoUploadYet new
      ["about 5", "Our estimate. Shape 1, and every object counts at least a half. Only Second Life knows what the physics weighs."] []
  , Saying "ten pebbles, and a price is asked for" (ours pebbles) NotAsked new ["about 5", "a half for each object"] ["shape 1"]
  , Saying "one chair, and a price is asked for" ready NotAsked new ["about 2", "shape 2, physics under 1"] ["a half for each object"]
  , Saying "one pebble" (ours ourChair { modelImpact = Impact 1 0.1 (Just 0.2) }) NoUploadYet new
      ["about 1", "Our estimate. Shape under 1, physics under 1; no model counts less than 1."] ["at least a half", "the larger one counts"]
  , Saying "one pebble, and only Second Life knows the physics" (ours ourChair { modelImpact = Impact 1 0.1 Nothing }) NoUploadYet new
      ["about 1", "Our estimate. Shape under 1; no model counts less than 1. Only Second Life knows what the physics weighs."] ["at least a half"]
  -- One click comes before Blender, but only where it helps, and only once: it is about the whole model.
  , Saying "a tree without a lowest level" (ours threePrices { modelFindings = [noLevels] }) NoUploadYet new
      [findingText noLevels <> "\nOne click on Lighter makes it about 39 instead of 166.", "How to fix it in Blender"] []
  , Saying "a tree without a lowest level, a bush with heavy ones, and something else" (ours threePrices { modelFindings = [noLevels, stillHeavy, moved] }) NoUploadYet new
      [findingText noLevels <> "\nOne click on Lighter makes it about 39 instead of 166.", findingText stillHeavy, findingText moved]
      [findingText stillHeavy <> "\nOne click", findingText moved <> "\nOne click"]
  , Saying "a tree without a lowest level, before the numbers are there" (ours threePrices { modelFindings = [noLevels], modelLights = [] }) NoUploadYet new
      [findingText noLevels <> "\nOne click on Lighter makes it about ... instead of 166."] []
  -- Only the shape gets lighter. Where something else is as much as the whole, nothing is promised before the number is there.
  , Saying "a tree with heavy physics, before the numbers are there" (ours threePrices { modelFindings = [noLevels], modelImpact = Impact 300 165.8 (Just 299.6), modelLights = [] }) NoUploadYet new
      ["about 300", findingText noLevels] ["One click"]
  , Saying "forty small trees, before the numbers are there" (ours threePrices { modelFindings = [noLevels], modelObjects = 40, modelImpact = Impact 20 5.2 (Just 2.1), modelLights = [] }) NoUploadYet new
      ["about 20", findingText noLevels] ["One click"]
  , Saying "a tree that Lighter does not help" (ours threePrices { modelFindings = [noLevels], modelLights = [(Lighter, [(OneWrap, Impact 166 165.6 (Just 2.1))]), (Lightest, [])] }) NoUploadYet new
      [findingText noLevels] ["One click"]
  , Saying "a tree without lighter levels" (ours threePrices { modelFindings = [noLevels], modelLights = [(Lighter, []), (Lightest, [])] }) NoUploadYet new [findingText noLevels] ["One click"]
  , Saying "a tree that is lighter already" (ours threePrices { modelFindings = [noLevels], modelLight = Lightest }) NoUploadYet new [findingText noLevels] ["One click"]
  , Saying "a tree with something else to fix first" (ours threePrices { modelFindings = [mustFix, noLevels] }) NoUploadYet new [findingText noLevels] ["One click"]
  , Saying "levels of its own, but not the lowest" (with [noLevels]) NoUploadYet new [findingText noLevels] ["One click"]
  -- Only one line at a time: that levels are missing cannot be true here ('modelLeaves'), though heavy ones have the same finding.
  , Saying "loose leaves" (leaves chair) NoUploadYet new [loose, "the larger one counts.", "This version looks at your model and checks it. It cannot upload yet."] []
  , Saying "loose leaves and a price" (leaves chair { modelFindings = [noLevels] }) (Priced twentyThree) payReady [loose, "Upload for L$ 23"] ["Lower levels of detail are missing"]
  , Saying "loose leaves and something to fix" (leaves chair { modelFindings = [mustFix] }) (Priced twentyThree) payReady ["First fix what stands in red above."] [loose]
  , Saying "loose leaves on the body" (leaves chair { modelWorn = True, modelSolids = [OneWrap] }) NoUploadYet new ["No land impact"] [loose]
  , Saying "loose leaves on the body and a price" (leaves chair { modelWorn = True, modelSolids = [OneWrap] }) (Priced twentyThree) payReady ["No land impact"] [loose]
  , Saying "no loose leaves" ready NoUploadYet new ["the larger one counts."] ["loose leaves"]
  -- Nobody should have to click to learn that one look costs seven times as much as another.
  , Saying "a number on each button" ready { shownModel = Just threePrices } NoUploadYet new ["Land impact:", "True to the look 166", "Lighter 39", "Lightest 21", "Our estimate. Shape 166, physics 2; the larger one counts."] ["One click"]
  , Saying "the number is the one with the shape of now" ready { shownModel = Just threePrices { modelSolid = OneBox } } NoUploadYet new ["Lighter 7", "Lightest"] ["Lighter 39", "Lightest 21"]
  , Saying "the numbers are not there yet" ready { shownModel = Just ourChair } NoUploadYet new ["True to the look 2", "Lighter ...", "Lightest ..."] []
  , Saying "there are no lighter levels" ready { shownModel = Just ourChair { modelLights = [(Lighter, []), (Lightest, [])] } } NoUploadYet new ["Lighter", "Lightest"] ["Lighter ...", "Lightest ..."]
  -- Heavy levels have the finding about missing ones. With leaves that would be wrong, also when they are lighter already.
  , Saying "lighter leaves" (leaves ourChair { modelLight = Lighter }) NoUploadYet new ["the larger one counts.", "Lightest"] ["loose leaves"]
  , Saying "lighter leaves and a price" (leaves ourChair { modelLight = Lightest, modelFindings = [noLevels] }) (Priced twentyThree) payReady ["Upload for L$ 23"] ["loose leaves", "Lower levels of detail are missing"]
  , Saying "one to fix" (with [mustFix, noLevels]) NoUploadYet new
      ["One thing has to be fixed first", "How to fix it in Blender", findingText noLevels, "No land impact yet", redAbove, "3,592 triangles"] ["Your model is ready", "about 2", "Our estimate"]
  -- What cannot be written has no weight yet, so no number may be named that leaves it out.
  , Saying "one to fix, and our levels" (ours threePrices { modelFindings = [mustFix] }) NoUploadYet new
      ["No land impact yet", redAbove, "True to the look", "Lighter", "Lightest"] ["about 166", "True to the look 166", "Lighter 39", "Lightest 21", "Land impact:", loose]
  , Saying "one to fix, and a price is asked for" (with [mustFix]) NotAsked new ["No land impact yet", redAbove] ["about 2", "shape 2"]
  , Saying "nothing of it can be sent" (ours cannotGo) NoUploadYet new
      ["One thing has to be fixed first", "No land impact yet", redAbove, "First fix what stands in red on the right.", "What people see from where they stand"]
      ["triangle", "in your file", "Up to", "Further", "about 1", "One wrap", "distances for this size"]
  , Saying "another file cannot be read, and the one before had something to fix" (with [mustFix, noLevels]) { shownFile = FileNotRead "draco.glb" (readerSays CompressedModel []) } NoUploadYet new
      ["One thing has to be fixed first", "This is the model from before. We cannot read draco.glb", findingText (readerSays CompressedModel [])] [findingText mustFix, findingText noLevels, "The rest is advice"]
  , Saying "three to fix" (with [mustFix, mustFix, noLevels, mustFix]) NoUploadYet new ["3 things have to be fixed first"] ["Your model is ready"]
  , Saying "advice only" (with [noLevels]) NoUploadYet new ["Your model is ready"] ["fixed first"]
  , Saying "newer file is broken" ready { shownFile = NewerNotRead "Armchair.glb" mustFix } NoUploadYet new ["The file has changed, but we cannot read it yet: ", "Your model is ready"] []
  , Saying "too heavy" ready { shownHeavy = True, shownFilled = [] } NoUploadYet new ["This model is too heavy to draw here. Everything else still works."] ["Drag the picture"]
  , Saying "worn, on the page Physics" ready { shownModel = Just chair { modelWorn = True, modelSolids = [OneWrap] } } NoUploadYet (\_ _ -> newWindowState { stWishes = usualWishes { wishPage = SolidPage } })
      ["Armchair, worn on the body", "It is worn on the body, so nobody bumps into it.", "No land impact"] ["People bump into", "about 2", "One wrap"]
  , Saying "not asked" ready NotAsked new ["Ask for the price", nothingYet, "about 2"] ["Upload for", "I made this"]
  , Saying "a price" ready (Priced twentyThree) payReady ["L$ 23", "you have L$ 1,204, then L$ 1,181", "Upload for L$ 23", nothingYet, rightsNotice, "I made this, or I have the right to upload it."] ["about 2", "First tick"]
  , Saying "a price, nothing ticked" ready (Priced twentyThree) new ["L$ 23", "Upload for L$ 23", nothingYet, "I made this, or I have the right to upload it.", "First tick the line above. Then the button works."] ["about 2"]
  , Saying "a price without lower levels" (with [noLevels]) (Priced twentyThree) payReady ["Upload for L$ 23", "Lower levels of detail are missing"] []
  , Saying "sending" ready (Sending twentyThree) new ["Sending it to Second Life ...", "Sending ...", "We send it once."] ["%", "Upload for", "Nothing is charged"]
  , Saying "uploaded" ready (Uploaded "Armchair" 23) new ["You paid L$ 23.", "Show in inventory"] ["Upload for", "Ask"]
  , Saying "refused" ready (Refused "The name is too long." ["Give it a shorter one."]) new ["The name is too long.", "Give it a shorter one.", "Nothing was charged."] ["Upload for"]
  , Saying "no price" ready (NoPrice "Second Life did not answer." []) new ["Second Life did not answer.", "Nothing was charged.", "Ask again"] ["Upload for"]
  , Saying "not known" ready (NotKnown "Armchair") new ["We don't know yet if it went through. Look in your inventory first.", "Open the inventory", "Armchair"] ["Upload for", "Ask", "Try", "charged"] ]
  where
    new shown price = uploadSeen 100 shown price newWindowState
    ready      = Shown (FileIsRead "Armchair.glb") (Just chair) allSlots False False False
    with fs    = ready { shownModel = Just chair { modelFindings = fs } }
    leaves m   = ready { shownModel = Just m { modelLeaves = True } }
    ours m     = ready { shownModel = Just m }
    loose      = "Many loose leaves: Lighter costs much less."
    pebbles    = ourChair { modelObjects = 10, modelImpact = Impact 5 1.2 (Just 2.0) }
    stillHeavy = noLevels { findingWhere = ["Bush"], findingText = "1 object has so many loose parts that the lower levels of detail we have made are still heavy. That raises the land impact." }
    moved      = readerSays MovedPicture ["Wood"]
    redAbove   = "First fix what stands in red above."
    nothingYet = "Nothing is charged before you press this. We send it once."

missing :: Saying -> [String]
missing (Saying name shown price state wanted unwanted) =
  [ name ++ ": not a word of " ++ show w | w <- wanted, not (w `T.isInfixOf` said) ] ++ [ name ++ ": it says " ++ show w | w <- unwanted, w `T.isInfixOf` said ]
  ++ [ name ++ ": at " ++ window ++ " the right side says " ++ show (here \\ usual) ++ " instead of " ++ show (usual \\ here)
     | (window, frame) <- frames, let here = rightSide frame, here /= usual ]
  where
    said        = T.unlines (concatMap wordsOf (drawn (between 1 1920 1080)))
    usual       = rightSide (between 1 1920 1080)
    -- Only the left side has shorter words for a small window. What stands on the right can be read in full in every window.
    rightSide   = concatMap wordsOf . dropWhile (\cmd -> case cmd of { BeginChild "##upload_status" _ _ _ -> False; _ -> True }) . drawn
    drawn frame = uploadWindow frame (state shown price) shown price

wordsOf :: UICmd -> [Text]
wordsOf cmd = case cmd of
  UIText t                  -> [t]
  ColorText t _ _ _         -> [t]
  Kit KitSuiteCaption _ t _ _ _ -> [T.filter (/= '\x1E') t]
  _ -> maybe [] (\n -> [fst (T.breakOn "##" n)]) (labelOf cmd)

smallFacts :: [String]
smallFacts = [ name | (name, False) <-
  [ ("a pull to the right turns the model to the right: the eye goes to the left", wishYaw (wishes [DragAreaMoved turnId 100 0 0 0]) < -0.5)
  , ("a pull down looks from higher up, and stops before the top", let p = wishPitch (wishes (replicate 50 (DragAreaMoved turnId 0 40 0 1))) in p > 1 && p < 1.25)
  , ("the wheel comes closer", wishZoom (wishes [DragAreaMoved turnId 0 0 2 0]) > 1.2)
  , ("a double click goes back to the start", (wishes [DragAreaMoved turnId 90 70 3 0, SliderChanged awayId 9, ButtonDoubleClicked turnId]) == usualWishes)
  , ("the slider moves the eye", wishAway (wishes [SliderChanged awayId 9.5]) == Just 9.5)
  , ("a click on a level goes there", wishAway (wishes [ButtonClicked (levelId 2)]) == Just 11.6)
  , ("a click on the near level goes back to the usual place", isNothing' (wishAway (wishes [SliderChanged awayId 9, ButtonClicked (levelId 0)])))
  , ("and nearer than that where the usual place shows the next level already", wishAway (stWishes (fst (uploadEvent (ButtonClicked (levelId 0)) newWindowState vase NoUploadYet))) == Just 1.17)
  , ("a shape that is not offered cannot be chosen", isNothing' (wishSolid (wishes [ButtonClicked (solidId FromFile)])))
  , ("another file starts from the usual view, on the same page", stWishes (anotherFile (after [ButtonClicked (pageId SolidPage), DragAreaMoved turnId 9 9 9 0, ButtonClicked (solidId OneBox)]))
                                                                    == usualWishes { wishPage = SolidPage })
  , ("a click on Lighter wishes lighter levels", map (wishLight . stWishes) [lighter ourShown, lighter shown] == [Lighter, AsItLooks])
  , ("another file starts with the true look", wishLight (stWishes (anotherFile (lighter ourShown))) == AsItLooks)
  , ("the button of the levels that are shown is pressed, and while others are made the one that was clicked",
       [ pressed (lighter ourShown) s | s <- [ourShown, making, ourShown { shownModel = Just ourChair { modelLight = Lightest } }] ] == [[AsItLooks], [Lighter], [Lightest]])
  , ("levels that cannot be made put the button back, but not while they are made or another file is read",
       [ wishLight (stWishes (versionCame ourShown s (lighter ourShown))) | s <- [ourShown, ourShown { shownFile = NewerNotRead "Armchair.glb" mustFix }, making, ourShown { shownFile = ReadingFile "Vase.glb" }, ourShown { shownFile = FileNotRead "Vase.glb" mustFix }] ]
         == [AsItLooks, AsItLooks, Lighter, Lighter, Lighter])
  , ("a click on other levels takes the tick away, one on the same levels does not, and while they are made nobody can pay",
       let paying = payReady ourShown (Priced twentyThree)
           after' i = fst (uploadEvent (ButtonClicked i) paying ourShown (Priced twentyThree))
           can st s = isJust (payable st s (Priced twentyThree))
       in [can paying ourShown, can (after' (lightId AsItLooks)) ourShown, can (after' (lightId Lighter)) ourShown, can paying making] == [True, True, False, False])
  , ("nothing moves while other levels are made", and
       [ still ourShown == still making
       | (_, frame) <- frames
       , let still s = [ show (thingWhat t) ++ show (thingRect t) | Right (things, _) <- [play (frameScale frame) (uploadWindow frame (lighter ourShown) s NoUploadYet)], t <- things, not (heading t), not (button t) ]
             heading t = any (`T.isInfixOf` T.unlines (wordsOf (thingWhat t))) ["What people see", "Making them", "Land impact:"]
             -- The pressed one is another. Where the three stand is the next fact.
             button t = case thingWhat t of { ButtonToolbar _ _ _ -> True; _ -> False } ])
  , ("nothing moves when a tree gets lighter", and
       [ cardsOf AsItLooks == cardsOf Lighter
       | (_, frame) <- frames, price <- [NoUploadYet, NotAsked]
       , let cardsOf light = [ show (thingRect t) | Right (things, _) <- [play (frameScale frame) (uploadWindow frame newWindowState ourShown { shownModel = Just ourChair { modelLeaves = True, modelLight = light } } price)]
                                                  , t@Thing { thingWhat = BeginChild n _ _ _ } <- things, n /= "##upload_warning" ] ])
  , ("the three buttons stand in one row on the right side of the pictures, and they are there in every window", and
       [ length places == 3 && maximum tops == minimum tops && abs (maximum ends - wideEnd) <= 5
       | (_, frame) <- frames, s <- [ourShown, making]
       , Right (things, _) <- [play (frameScale frame) (uploadWindow frame newWindowState s NoUploadYet)]
       , let places  = [ thingRect t | t <- things, ButtonToolbar i _ _ <- [thingWhat t], i `elem` map lightId [minBound .. maxBound] ]
             tops    = [ y | Rect _ y _ _ <- places ]
             ends    = [ x + w | Rect x _ w _ <- places ]
             wideEnd = maximum [ x + w | t <- things, PictureButton i _ _ _ _ <- [thingWhat t], i == levelId 3, let Rect x _ w _ = thingRect t ] ])
  , ("the three buttons stay where they are when the numbers come", and
       [ (size == "large letters" || length (at before) == 3) && at before == at after'
       | (size, frame) <- frames ++ [ ("large letters", between s w h) | (s, w, h) <- [(1.5, 1366, 768), (2, 1366, 768), (3, 1920, 1080), (3, 1280, 720)] ]
       , (before, after') <- numbersCome
       , let at s = [ x | Right (things, _) <- [play (frameScale frame) (uploadWindow frame newWindowState s NoUploadYet)], t <- things, ButtonToolbar i _ _ <- [thingWhat t], i `elem` map lightId [minBound .. maxBound], let Rect x _ _ _ = thingRect t ] ])
  , ("for the engine the three buttons are the same ones when the numbers come, and no two of them are the same", and
       [ length (names before) == 3 && nub (names before) == names before && names before == names after'
       | (_, frame) <- frames, (before, after') <- numbersCome
       , let names s = [ snd (T.breakOnEnd "###" t) | ButtonToolbar i t _ <- uploadWindow frame newWindowState s NoUploadYet, i `elem` map lightId [minBound .. maxBound] ] ])
  , ("the rows below a finding stay where they are when the number of Lighter comes", and
       [ length (at before) == 1 && at before == at after'
       | (_, frame) <- frames, (before, after') <- numbersCome
       , let at s = [ y | Right (things, _) <- [play (frameScale frame) (uploadWindow frame newWindowState (lacking s) NoUploadYet)], t <- things, TextButton {} <- [thingWhat t], let Rect _ y _ _ = thingRect t ] ])
  , ("the advice names Lighter only where that button is: with very large letters a small window has no room for it",
       [ (or [ i == lightId Lighter | ButtonToolbar i _ _ <- cmds ], any ("One click on Lighter" `T.isPrefixOf`) (concatMap wordsOf cmds))
       | size <- [2, 3], let cmds = uploadWindow (between size 1280 720) newWindowState (lacking ourShown { shownModel = Just threePrices }) NoUploadYet ]
         == [(True, True), (False, False)])
  , ("what the lightest look is for stands under its button, in every window", and
       -- The room of a button is a few pixels more or less than its words with spaces behind them.
       [ [ abs (x + w - bx - bw) <= 5 && y >= by + bh - 1 | t <- things, "Lightest: for things in the background" `elem` wordsOf (thingWhat t), let Rect x y w _ = thingRect t
                                                          , b <- things, ButtonToolbar i _ _ <- [thingWhat b], i == lightId Lightest, let Rect bx by bw bh = thingRect b ] == [True]
       | (_, frame) <- frames, s <- map fst numbersCome ++ map snd numbersCome
       , Right (things, _) <- [play (frameScale frame) (uploadWindow frame newWindowState s NoUploadYet)] ])
  , ("the word about a wrong file stays until the next version is there, and no longer",
       let wrong = strangerDropped "wood.png" newWindowState
           next  = shown { shownModel = Just chair { modelNumber = 2 } }
       in versionCame shown shown wrong == wrong && isNothing' (stStranger (versionCame shown next wrong)))
  , ("the steps unfold and fold", isJust (stSteps (after [ButtonClicked (stepsId 0)])) && isNothing' (stSteps (after [ButtonClicked (stepsId 0), ButtonClicked (stepsId 0)])))
  , ("the events of other windows do nothing", after [ButtonClicked 13999, ButtonClicked 14100, CheckboxToggled 2013 True, TextChanged turnId] == newWindowState)
  , ("which files are models", map isModelFile ["C:\\a b\\Chair.glb", "Chair.GLTF", "glb", "Chair.glb.exe", "Chair", "", "C:\\x.glb\\wood.png"] == [True, True, False, False, False, False, False])
  , ("a wrong file is called by its name, a whole drive by its letter",
       map (\p -> stStranger (strangerDropped p newWindowState)) ["D:\\", "C:\\a b\\wood.png", "C:\\models"] == [Just "D:\\", Just "wood.png", Just "models"])
  , ("the short size has one unit where it can", map sizeShort [Vec3 0.85 0.8 0.95, Vec3 38.25 21.5 11, Vec3 0.021 0.021 0.0006]
                                                  == ["85 x 80 x 95 cm", "38.25 x 21.5 x 11 m", "2.1 cm x 2.1 cm x 0.6 mm"])
  , ("the size of the model can be read in full in every window", and
       [ any (`elem` ["85 cm wide, 80 cm deep, 95 cm high", "85 x 80 x 95 cm"]) (concatMap wordsOf (uploadWindow frame newWindowState shown NoUploadYet))
       | (_, frame) <- frames ++ [ ("large letters", between s w h) | (s, w, h) <- [(1.5, 1366, 768), (2, 1366, 768), (3, 1920, 1080), (3, 1280, 720)] ] ])
  -- A text in one row is as wide as its letters are at the height it has.
  , ("the line about loose leaves stands there once and in one row, in every window", and
       [ [ abs (textWidth high t - wide) < 1 | Right (things, _) <- [play (frameScale frame) (uploadWindow frame newWindowState shown { shownModel = Just chair { modelLeaves = True } } price)]
                                             , Thing { thingWhat = UIText t, thingRect = Rect _ _ wide high } <- things, "Many loose leaves" `T.isPrefixOf` t ] == [True]
       | (_, frame) <- frames, price <- [NoUploadYet, NotAsked] ])
  , ("shorten keeps what fits", shorten 20 500 "Armchair" == "Armchair")
  , ("shorten fits", and [ textWidth 20 (shorten 20 (fromIntegral w) t) <= max 15 (fromIntegral w) | w <- [1 :: Int, 7 .. 400], t <- ["Armchair with a very long name", T.replicate 900 "W", "\x6905\x5B50\x6905\x5B50"] ]) ] ]
  where
    after events = foldl (\st e -> fst (uploadEvent e st shown NoUploadYet)) newWindowState events
    wishes       = stWishes . after
    shown        = Shown (FileIsRead "Armchair.glb") (Just chair { modelFindings = [mustFix] }) allSlots False False False
    vase         = Shown (FileIsRead "Vase.glb") (Just chair { modelDetails = far [1.3, 4.9, 9.2], modelAway = 2.7, modelReach = (1.17, 12.9) }) allSlots False False False
    ourShown     = shown { shownModel = Just ourChair }
    making       = ourShown { shownMaking = True }
    -- Before and after: a tree, one with three digits in both numbers, and something so heavy that its numbers have four.
    numbersCome  = [ (ourShown { shownModel = Just m { modelLights = [] } }, ourShown { shownModel = Just m }) | m <- [threePrices, hundreds, heavy] ]
    hundreds     = threePrices { modelImpact = Impact 202 201.8 (Just 2.1), modelLights = [(Lighter, [(OneWrap, Impact 120 119.8 (Just 2.1))]), (Lightest, [(OneWrap, Impact 21 21 (Just 2.1))])] }
    heavy        = threePrices { modelImpact = Impact 5000 4999.8 (Just 2.1), modelLights = [(Lighter, [(OneWrap, Impact 1500 1499.6 (Just 2.1))]), (Lightest, [(OneWrap, Impact 21 21 (Just 2.1))])] }
    lacking s    = s { shownModel = (\m -> m { modelFindings = [noLevels] }) <$> shownModel s }
    lighter s    = fst (uploadEvent (ButtonClicked (lightId Lighter)) newWindowState s NoUploadYet)
    pressed st s = [ l | ButtonToolbar i _ True <- uploadWindow (between 1 1280 720) st s NoUploadYet, l <- [minBound .. maxBound], i == lightId l ]
    isNothing' m = not (isJust m)

-- ------------------------------------------------------------------------------------------------ 3. the stories

-- | A window to tell the stories about: the real one, or one with a planted mistake.
data Window = Window
  { seeing   :: Double -> Shown -> PriceNow -> WindowState -> WindowState
  , clicking :: UIEvent -> WindowState -> Shown -> PriceNow -> (WindowState, [Ask])
  , drawing  :: Frame -> WindowState -> Shown -> PriceNow -> [UICmd]
  }

real :: Window
real = Window uploadSeen uploadEvent uploadWindow

-- | The switch, the rule that has to notice it, and the window.
bentWindows :: [(String, Text, Window)]
bentWindows =
  [ ("--neg-tick-stays", "tick", real { seeing = \now shown price st -> stays st (uploadSeen now shown price st)
                                      , clicking = \event st shown price -> case event of
                                          CheckboxToggled _ _ -> uploadEvent event st shown price
                                          _                   -> let (new, asks) = uploadEvent event st shown price in (stays st new, asks) })
  , ("--neg-no-wait", "wait", real { seeing = \now shown price st -> (uploadSeen now shown price st) { stLooked = Just 10 } })
  , ("--neg-retry-button", "retry", real { drawing = \frame st shown price -> case price of
                                             NotKnown _ -> Kit KitButton payId "Try again" 0 100 36 : uploadWindow frame st shown price
                                             _          -> uploadWindow frame st shown price })
  , ("--neg-too-early", "early", real { clicking = \event st shown price -> uploadEvent event st shown (sooner price) })
  , ("--neg-early-button", "early", real { drawing = \frame st shown price -> uploadWindow frame st shown (sooner price) }) ]
  where
    stays old new = new { stTicked = stTicked new || stTicked old }
    sooner price  = case price of { NoUploadYet -> NotAsked; _ -> price }

-- | The window under one rule: "early" goes through all its states, the others are looked for in the stories.
judged :: Text -> Window -> Either Text Int
judged rule window = if rule == "early" then 0 <$ early window else tellStories window

-- | A version that cannot upload has to behave like one, also in a state that is left from a price: every kind of event with every number of
-- this window, and what is drawn.
early :: Window -> Either Text ()
early window = case [ T.pack name <> ": " <> why | Case name frame st shown _ <- cases, frame == here, why <- asked st shown ++ drawn st shown ] of
  why : _ -> Left ("early: " <> why)
  []      -> Right ()
  where
    here = between 1 1280 720
    asked st shown = [ "it answers " <> said event <> " with " <> said ask | event <- events, ask <- snd (clicking window event st shown NoUploadYet), ask /= WantFile ]
    drawn st shown = [ "it draws number " <> said i | cmd <- drawing window here st shown NoUploadYet, i <- idsOf cmd, i `elem` [askId, tickId, payId, itemId, inventoryId] ]
    said x = T.take 200 (T.pack (show x))
    events = concat [ [ ButtonClicked i, ButtonDoubleClicked i, ButtonRightClicked i 9 9, CheckboxToggled i True, CheckboxToggled i False, SliderChanged i 9
                      , DragAreaMoved i 9 9 1 0, TreeToggled i True, TextChanged i, ComboSelected i 0, MenuItemClicked i, TabChanged i 0, TabClosed i
                      , MapDoubleClicked i 0.5 0.5, MapScrolled i 1, SplitterDragged i 9, PanelDroppedOnCorner i 0 ] | i <- [14000 .. 14099] ]

data World = World
  { wNow    :: !Double
  , wWindow :: !WindowState
  , wShown  :: !Shown
  , wPrice  :: !PriceNow
  , wFor    :: !(Int, Solidity)      -- ^ what the last price was asked for
  , wSerial :: !Int                  -- ^ how many prices have come
  , wPaid   :: ![Int]                -- ^ those that the window asked to pay
  , wTick   :: !Bool                 -- ^ the test's own note: what the creator did with the box since this model, this shape and this price are there
  , wFirst  :: !(Maybe Double)       -- ^ since when the button shows this price for this model and this shape
  , wBox    :: !Bool                 -- ^ the box was drawn the last time
  , wStale  :: !Bool                 -- ^ something has changed since the window was drawn the last time
  }

storyCount :: Int
storyCount = 20000

-- | How often they came to paying, or the first rule that was broken.
tellStories :: Window -> Either Text Int
tellStories window = go 0 [1 .. storyCount]
  where
    go paid []         = Right paid
    go paid (n : more) = case story window n of
      Left why -> Left (why <> " (story " <> T.pack (show n) <> ")")
      Right k  -> let paid' = paid + k in paid' `seq` go paid' more

story :: Window -> Int -> Either Text Int
story window n = length . wPaid <$> go (80 :: Int) [] begin (dice (fromIntegral n))
  where
    begin = World 0 newWindowState (Shown (FileIsRead "Armchair.glb") (Just chair) allSlots False False False) NotAsked (0, OneWrap) 0 [] False Nothing False False
    go left before w (a : b : c : more) | left > 0 = case act window w (a `mod` 100) b c of
      Left why -> Left (why <> ". Before that: " <> T.intercalate ", " (reverse (take 16 (now : before))))
      Right w' -> go (left - 1) (now <> stands w' : before) w' more
      where now = called w (a `mod` 100) b c
    go _ _ w _ = Right w

-- | How things stand, for the same message: the price, for what it is, what is shown and wished, since when the test and the
-- window count, and the box as the test and the window know it.
stands :: World -> Text
stands w = " [" <> T.unwords [ cost, thing (wFor w), thing (onScreen w), maybe "-" (T.pack . show . fromEnum) (wishSolid (stWishes (wWindow w)))
                             , maybe "-" (\since -> short (wNow w - since)) (wFirst w), maybe "-" short (stLooked (wWindow w)), yes (wTick w) <> yes (stTicked (wWindow w)) ] <> "]"
  where
    cost = case wPrice w of { Priced p -> "L$" <> T.pack (show (priceLinden p)); AskingPrice -> "asking"; Sending _ -> "sending"; NotAsked -> "none"; _ -> "other" }
    thing (n, solid) = T.pack (show n) <> "/" <> T.pack (show (fromEnum solid))
    short :: Double -> Text
    short x = T.pack (show (fromIntegral (round (x * 1000) :: Int) / 1000 :: Double))
    yes on = if on then "y" else "n"

-- | What happens in 'act', for the message when a rule is broken.
called :: World -> Int -> Int -> Int -> Text
called w what b c
  | what < 48         = "drawn"
  | what < 60, wBox w = if c `mod` 5 /= 0 then "tick" else "no tick"
  | what < 72         = "pay"
  | what < 78         = "ask"
  | what < 81         = "shape " <> T.pack (show (b `mod` 5))
  | what < 83         = "another button"
  | what < 86         = "newer model" <> late
  | what < 90         = "shape made" <> late
  | what < 98         = "price goes on"
  | otherwise         = "file " <> T.pack (show (b `mod` 3))
  where late = if c `mod` 4 == 0 then " (price late)" else ""

-- | Numbers from 0 to a billion, always the same ones for the same story.
dice :: Word64 -> [Int]
dice = map (\x -> fromIntegral (x `shiftR` 34)) . drop 3 . iterate (\x -> x * 6364136223846793005 + 1442695040888963407)

-- | One thing happens. The window is drawn between two changes of what it shows: a shape, a model or a price takes longer than
-- a frame. Any number of clicks can come after ONE change that the creator has not seen yet: that is the race worth testing.
act :: Window -> World -> Int -> Int -> Int -> Either Text World
act window w what b c
  | wStale w, what >= 83 = look window w 0.016 >>= \seen -> act window seen what b c
  | what < 48            = look window w (case b `mod` 7 of { 0 -> 0.3; 1 -> 0.2; 2 -> 2.5; 3 -> 0.016; _ -> 0.083 })
  | what < 60, wBox w    = click window w (CheckboxToggled tickId (c `mod` 5 /= 0))
  | what < 72            = click window w (ButtonClicked payId)
  | what < 78            = stale <$> click window w (ButtonClicked askId)
  | what < 81            = stale <$> click window w (ButtonClicked (solidId (toEnum (b `mod` 5))))
  | what < 83            = click window w (ButtonClicked (14000 + fromIntegral (b `mod` 100)))
  | what < 86            = Right (stale (changed (w { wShown = (wShown w) { shownModel = Just newer, shownFile = FileIsRead "Armchair.glb" } }) (c `mod` 4 == 0)))
  | what < 90            = Right (stale (shapeIsMade w (c `mod` 4 == 0)))
  | what < 98            = Right (stale (priceGoesOn w b))
  | otherwise            = Right w { wStale = True, wShown = (wShown w) { shownFile = case b `mod` 3 of { 0 -> ReadingFile "Armchair.glb"; 1 -> NewerNotRead "Armchair.glb" mustFix; _ -> FileIsRead "Armchair.glb" } } }
  where
    stale x = x { wStale = True }
    newer = chair { modelNumber = 1 + maybe 0 modelNumber (shownModel (wShown w)), modelFindings = case b `mod` 4 of { 0 -> [mustFix, noLevels]; 1 -> [noLevels]; _ -> [] } }

-- | Another model or another shape is shown. The part that knows the price notices it at once, or a little later.
changed :: World -> Bool -> World
changed w late = w { wTick = False, wFirst = Nothing, wPrice = case wPrice w of
  Sending p   -> Sending p
  p | late    -> p
  _           -> NotAsked }

shapeIsMade :: World -> Bool -> World
shapeIsMade w late = case (shownModel (wShown w), wishSolid (stWishes (wWindow w))) of
  (Just m, Just s) | s /= modelSolid m, s `elem` modelSolids m -> changed w { wShown = (wShown w) { shownModel = Just m { modelSolid = s } } } late
  _ -> w

priceGoesOn :: World -> Int -> World
priceGoesOn w b = case wPrice w of
  AskingPrice
    | wFor w /= onScreen w -> w { wPrice = NotAsked }
    | b `mod` 4 == 0       -> w { wPrice = NoPrice "Second Life did not answer." [] }
    | otherwise            -> w { wPrice = Priced (Price (20 + b `mod` 3) (Just 1204) 2), wSerial = wSerial w + 1, wTick = False, wFirst = Nothing }
  Priced p
    | wSerial w `elem` wPaid w -> w { wPrice = Sending p }
    | wFor w /= onScreen w     -> w { wPrice = NotAsked }
  Sending p -> w { wPrice = case b `mod` 3 of { 0 -> Uploaded "Armchair" (priceLinden p); 1 -> Refused "The name is too long." []; _ -> NotKnown "Armchair" } }
  _ -> w

onScreen :: World -> (Int, Solidity)
onScreen w = maybe (0, OneBox) (\m -> (modelNumber m, modelSolid m)) (shownModel (wShown w))

-- | The window is drawn, so many seconds after the last time.
look :: Window -> World -> Double -> Either Text World
look window w seconds
  | or ticks && not (wTick w) = Left "tick: the rights box is ticked, but nobody ticked it for this model and this price"
  | NotKnown _ <- wPrice w, not (null sends) = Left ("retry: nobody knows whether it went through, and the window has a button \"" <> T.unwords sends <> "\"")
  | otherwise = Right w { wNow = now, wWindow = st, wBox = not (null ticks), wStale = False, wFirst = if priced then Just (fromMaybe now (wFirst w)) else wFirst w }
  where
    now   = wNow w + seconds
    st    = seeing window now (wShown w) (wPrice w) (wWindow w)
    cmds  = drawing window (between 1 1280 720) st (wShown w) (wPrice w)
    ticks = [ on | Checkbox i _ on <- cmds, i == tickId ]
    priced = or [ "Upload for L$ " `T.isPrefixOf` label | Kit op i label _ _ _ <- cmds, op `elem` [KitButton, KitDisabledButton], i == payId ]
    sends = [ label | Kit KitButton i label _ _ _ <- cmds, i == payId ] ++ [ label | ButtonSized i label _ _ <- cmds, i == askId ]

click :: Window -> World -> UIEvent -> Either Text World
click window w event = foldM answer w { wWindow = st, wTick = case event of { CheckboxToggled _ on -> on; _ -> wTick w } } asks
  where (st, asks) = clicking window event (wWindow w) (wShown w) (wPrice w)

-- | What the window asks for, and whether it may.
answer :: World -> Ask -> Either Text World
answer w ask = case ask of
  WantPrice -> case wPrice w of
    NotKnown _  -> Left "retry: it asks for another price while nobody knows whether it went through"
    AskingPrice -> Left "retry: it asks for a price twice"
    Sending _   -> Left "retry: it asks for a price while it sends"
    _           -> Right w { wPrice = AskingPrice, wFor = onScreen w, wTick = False, wFirst = Nothing }
  WantUpload o
    | not (isPrice (offerPrice o))                       -> Left "price: it pays without a price, or another one than the last"
    | wFor w /= onScreen w || (offerModel o, offerSolid o) /= onScreen w -> Left "price: it pays with the price of another model or another shape"
    | any ((== MustFix) . findingLevel) (maybe [] modelFindings (shownModel (wShown w))) -> Left "fix: it pays for a model that Second Life would refuse"
    | not (wTick w)                                      -> Left "tick: it pays without a tick for this model and this price"
    | wSerial w `elem` wPaid w                           -> Left "twice: it pays twice for one price"
    | maybe True (\since -> wNow w - since < 0.6999) (wFirst w) -> Left "wait: it pays before the price has been on the button for 0.7 s"
    | otherwise -> Right w { wPaid = wSerial w : wPaid w }
  WantItem _    -> case wPrice w of { Uploaded _ _ -> Right w; _ -> Left "item: it shows an item that is not there" }
  WantInventory -> Right w
  WantFile      -> Right w
  where isPrice p = case wPrice w of { Priced p' -> p == p'; _ -> False }
