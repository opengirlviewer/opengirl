{-# LANGUAGE OverloadedStrings #-}
-- | The window "Upload a model": what it looks like ('uploadWindow') and what a click in it means ('uploadEvent'). Pure. It
-- reads no file, asks no server and never waits: "Viewer.Upload.Shown" says what there is to show, and an 'Ask' says what the
-- creator would like to have done ("Viewer.GUI.UploadPanel" does it).
--
-- Three rules that hold it together:
--
-- * Everything has its place in whole pixels, worked out here ('placesOf'). Nothing moves when a price or a picture arrives, and
--   no text is longer than its place, whichever of the viewer's fonts is there ('textWidth').
-- * No picture lies in something that scrolls, and each is drawn in the size it was asked for ('uploadWishes').
-- * Colours come from the theme: the few that stand here are the ones that the engine turns into the inks of each theme
--   (UiPick::TextColor in ui_pick_theme.h).
module Viewer.GUI.UploadWindow
  ( -- * The window
    Frame(..), WindowState(..), newWindowState
  , uploadWindow, uploadWishes
    -- * What happens in it
  , Ask(..), Offer(..)
  , uploadEvent, uploadSeen, anotherFile, isModelFile, strangerDropped, versionCame
    -- * The button that costs money
  , payable, mayAsk, readingTime
    -- * Words, and how wide they are
  , rightsNotice, sizeShort, textWidth, shorten
    -- * Its numbers
  , openId, turnId, awayId, askId, tickId, payId, itemId, inventoryId, pageId, levelId, solidId, lightId, stepsId, mostFindings
  ) where

import Control.Monad (guard)
import Data.Char (ord, toLower)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word32)
import GHC.Float (double2Float, float2Double)
import System.FilePath (takeExtension, takeFileName)

import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.UITypes (KitOp(..), UICmd(..), UIEvent(..))
import Viewer.Upload.Model (Finding(..), Kind(..), Level(..), Vec3(..))
import Viewer.Upload.Shown
import Viewer.Upload.Words (counted, metres, tidy)

-- ------------------------------------------------------------------------------------------------ what it remembers

-- | The place it can have, in pixels: what lies between the bars of the viewer's window.
data Frame = Frame
  { frameScale :: !Float    -- ^ the UI scale of the viewer: its font is 20 px high at 1
  , frameLeft  :: !Float
  , frameTop   :: !Float
  , frameWide  :: !Float
  , frameHigh  :: !Float
  } deriving (Show, Eq)

data WindowState = WindowState
  { stWishes   :: !Wishes                 -- ^ without the sizes, 'uploadWishes' fills them in
  , stSteps    :: !(Maybe (Kind, Int))    -- ^ the finding whose steps are unfolded: its kind, and how many of this kind stand before it
  , stStranger :: !(Maybe Text)           -- ^ the name of a file that was dropped here and is no model
  , stAsked    :: !(Maybe (Int, Solidity))   -- ^ the model and the shape that were shown when somebody asked for a price
  , stOffer    :: !(Maybe Offer)          -- ^ the price on the button
  , stLooked   :: !(Maybe Double)         -- ^ seconds that this price has been on it. Nothing = the last drawing did not show it there
  , stDrawn    :: !Double                 -- ^ when it was drawn last (monotonic seconds)
  , stTicked   :: !Bool                   -- ^ the rights box. Only for this price
  , stPressed  :: !Bool                   -- ^ Upload was pressed for this price. Never a second time
  } deriving (Show, Eq)

newWindowState :: WindowState
newWindowState = WindowState usualWishes Nothing Nothing Nothing Nothing Nothing 0 False False

-- | A file is opened. What was turned, walked away from or chosen belonged to the last one; only the page stays.
anotherFile :: WindowState -> WindowState
anotherFile st = newWindowState { stWishes = usualWishes { wishPage = wishPage (stWishes st) } }
{-# INLINABLE anotherFile #-}

-- | What the window can read. Only by its ending; the reader looks into it.
isModelFile :: FilePath -> Bool
isModelFile path = map toLower (takeExtension path) `elem` [".glb", ".gltf"]
{-# INLINABLE isModelFile #-}

-- | Something was dropped on the viewer that is none of them. A whole drive has no name, so its letter is said.
strangerDropped :: FilePath -> WindowState -> WindowState
strangerDropped path st = st { stStranger = Just (tidy 80 (T.pack (if null name then path else name))) }
  where name = takeFileName path
{-# INLINABLE strangerDropped #-}

-- | Once in every frame, with what was shown before it and what is shown now, as the answer to the wishes of this state. When the next
-- version of the model is there, the word about a wrong file has done its work. Without this it would stand above the findings for the
-- rest of the day. And when lighter levels could not be made, the buttons go back to those that are there, so another click tries it again.
versionCame :: Shown -> Shown -> WindowState -> WindowState
versionCame before now st = st
  { stStranger = if number before /= number now then Nothing else stStranger st
  , stWishes   = (stWishes st) { wishLight = fromMaybe (wishLight (stWishes st)) given } }
  where
    number = fmap modelNumber . shownModel
    -- While a file is read, the model can still be the one of the file before.
    given  = case shownFile now of
      FileIsRead _ | not (shownMaking now)     -> modelLight <$> shownModel now
      NewerNotRead _ _ | not (shownMaking now) -> modelLight <$> shownModel now
      _                                        -> Nothing
{-# INLINABLE versionCame #-}

-- | What the window would like to have done.
data Ask
  = WantFile               -- ^ let the creator choose a file
  | WantPrice              -- ^ of the model and the shape that are shown
  | WantUpload !Offer      -- ^ for exactly this price, exactly this model with this shape. It costs money
  | WantItem !Text         -- ^ show this item in the inventory
  | WantInventory
  deriving (Show, Eq)

-- | A price, and the model and the shape that it was asked for.
data Offer = Offer
  { offerModel :: !Int         -- ^ 'modelNumber'
  , offerSolid :: !Solidity
  , offerPrice :: !Price
  } deriving (Show, Eq)

-- | Everything of this window lies in 14000-14099.
openId, turnId, awayId, askId, tickId, payId, itemId, inventoryId :: Word32
openId      = 14000   -- open a file
turnId      = 14001   -- the area over the large picture
awayId      = 14002   -- the slider
askId       = 14003   -- ask for the price
tickId      = 14004   -- the rights box
payId       = 14005   -- Upload for L$ ...
itemId      = 14006   -- show in inventory
inventoryId = 14007   -- open the inventory

pageId :: Page -> Word32
pageId page = 14010 + fromIntegral (fromEnum page)

-- | For level 0 (near) to 3 (far).
levelId :: Int -> Word32
levelId level = 14016 + fromIntegral level

solidId :: Solidity -> Word32
solidId solid = 14020 + fromIntegral (fromEnum solid)

lightId :: Lightness -> Word32
lightId light = 14030 + fromIntegral (fromEnum light)

-- | "How to fix it in Blender" of the n-th finding, below 'mostFindings'.
stepsId :: Int -> Word32
stepsId n = 14040 + fromIntegral n

mostFindings :: Int
mostFindings = 60

-- ------------------------------------------------------------------------------------------------ what a click means

uploadEvent :: UIEvent -> WindowState -> Shown -> PriceNow -> (WindowState, [Ask])
uploadEvent event st shown price = case event of
  DragAreaMoved i dx dy wheel _ | i == turnId -> wish (\w -> w
    { wishYaw   = aroundOnce (wishYaw w - turned dx)
    , wishPitch = within (-1.7) 1.1 (wishPitch w + turned dy)
    , wishZoom  = within 0.25 8 (wishZoom w * 1.15 ** float2Double wheel) })
  ButtonDoubleClicked i | i == turnId -> wish (\w -> w { wishAway = Nothing, wishYaw = 0, wishPitch = 0, wishZoom = 1 })
  SliderChanged i away | i == awayId -> wish (\w -> w { wishAway = Just (float2Double away) })
  CheckboxToggled i on | i == tickId -> (st { stTicked = on && isJust (fitting st shown price) }, [])
  ButtonClicked i
    | i == openId -> (st, [WantFile])
    | Just page <- lookup i [ (pageId p, p) | p <- pages ] -> wish (\w -> w { wishPage = page })
    | Just away <- lookup i (maybe [] levelPlaces (shownModel shown)) -> wish (\w -> w { wishAway = away })
    | Just m <- shownModel shown, Just solid <- lookup i [ (solidId s, s) | s <- choices m ] ->
        let same = solid == pickedSolid st m   -- another shape needs another tick, also when somebody comes back to the first one
        in (st { stWishes = (stWishes st) { wishSolid = Just solid }, stTicked = stTicked st && same, stLooked = if same then stLooked st else Nothing }, [])
    | Just m <- shownModel shown, canBeLighter shown m, Just light <- lookup i [ (lightId l, l) | l <- lights ] ->
        let same = light == wishLight (stWishes st)   -- with other levels it is another model, and that needs another tick
        in (st { stWishes = (stWishes st) { wishLight = light }, stTicked = stTicked st && same, stLooked = if same then stLooked st else Nothing }, [])
    | Just key <- lookup i (zip (map stepsId [0 ..]) (map fst (keyed (findings shown)))) ->
        (st { stSteps = if stSteps st == Just key then Nothing else Just key }, [])
    | i == askId, mayAsk st shown price -> ((noOffer st) { stAsked = onScreen <$> shownModel shown }, [WantPrice])
    | i == payId, Just offer <- payable st shown price -> (st { stPressed = True }, [WantUpload offer])
    | i == itemId, Uploaded name _ <- price -> (st, [WantItem name])
    | i == inventoryId, NotKnown _ <- price -> (st, [WantInventory])
  _ -> (st, [])
  where
    wish change = (st { stWishes = change (stWishes st) }, [])
    -- A pull across the whole picture is one turn. The model goes with the mouse, so the eye goes the other way: to the left
    -- (its yaw grows to the right, 'Viewer.Upload.Preview.viewYaw') and up. The usual view is 0.32 above the ground, so it stops
    -- just before straight above and straight below.
    turned pixels = 0.009 * float2Double pixels
    aroundOnce a = a - 2 * pi * fromIntegral (round (a / (2 * pi)) :: Int)
{-# INLINABLE uploadEvent #-}

pages :: [Page]
pages = [minBound .. maxBound]

lights :: [Lightness]
lights = [minBound .. maxBound]

-- | Can the creator have lighter levels? Only what we have made gets lighter, never a level of the file. Of loose leaves we can make some even
-- where the true look has none. What people wear has no levels of ours, and a model that is left from the file before cannot be changed any more.
canBeLighter :: Shown -> ShownModel -> Bool
canBeLighter shown m = mayBeLighter m && case shownFile shown of
  FileNotRead _ _ -> False
  _               -> True

-- | Where a click on the picture of a level leads: to the place from which people begin to see it. The first picture leads to
-- the usual place, or to the nearest one when the next level begins before the usual place. That is never less than twice as
-- far away as the nearest one ('modelReach').
levelPlaces :: ShownModel -> [(Word32, Maybe Double)]
levelPlaces m = [ (levelId n, if n == 0 then near else Just (detailFrom d)) | (n, d) <- levels m ]
  where
    nearest = fst (modelReach m)
    near    = case map detailFrom (drop 1 (modelDetails m)) of
      from : _ | from > 0, from <= 2.0002 * nearest -> Just nearest
      _                                             -> Nothing

-- | The slot of a picture as soon as the picture belongs to the model that is shown. Before that a plain box.
slotNow :: Shown -> Slot -> Word32
slotNow shown slot = fromIntegral (if slot `elem` shownFilled shown then slot else emptySlot)

levels :: ShownModel -> [(Int, Detail)]
levels m = zip [0 .. 3] (modelDetails m)

-- | The shapes one can choose from. Nobody bumps into clothes.
choices :: ShownModel -> [Solidity]
choices m = if modelWorn m then [] else take 4 (modelSolids m)

-- | Second Life would refuse this model as it is. An object that cannot be written has no levels and no weight yet, so the numbers do not count
-- it. Then the window names no land impact.
refused :: ShownModel -> Bool
refused m = any ((== MustFix) . findingLevel) (modelFindings m)

-- | Nothing of this model can be written as it is. Then there is nothing to show but the model itself.
nothingToSend :: ShownModel -> Bool
nothingToSend m = modelObjects m == 0

-- | All findings in the order of the list, the worst first. When another file cannot be read, the list is about that file alone: what was wrong with
-- the model from before does not help anybody to repair this one.
findings :: Shown -> [Finding]
findings shown = case shownFile shown of
  FileNotRead _ f  -> [f]
  NewerNotRead _ f -> f : older
  _                -> older
  where older = maybe [] modelFindings (shownModel shown)

-- | The first ones ('mostFindings'), each with a name that lasts while the creator repairs one after the other and exports again.
keyed :: [Finding] -> [((Kind, Int), Finding)]
keyed fs = [ ((findingKind f, length (filter ((== findingKind f) . findingKind) (take n fs))), f) | (n, f) <- zip [0 .. mostFindings - 1] fs ]

-- ------------------------------------------------------------------------------------------------ the button that costs money

-- | The rule for a button that costs L$ (lane-GUI: guiPayDrawn, guiPayArmed and payCounts in "Viewer.GUI.PanelState", commit
-- 2f17f4cd6, not on master yet): a click counts only when the button has been on the screen for 0.7 s with this price, and one
-- frame adds at most 0.25 s, so that a freeze is not reading time. The time begins with the first drawing that shows the price:
-- before that the button was grey, however long the frame took. When their rule is on master, 'stLooked' and 'stDrawn' can go:
-- call guiPayDrawn where the panel calls this, and ask guiPayArmed in 'payable'.
--
-- To be called each time before the window is drawn, with the monotonic clock. It also keeps the promise that the rights box
-- is empty for every new model, every new shape and every new price.
uploadSeen :: Double -> Shown -> PriceNow -> WindowState -> WindowState
uploadSeen now shown price st = case (price, shownModel shown) of
  (Priced p, Just m) -> case stOffer st of
    Just o | offerPrice o == p, fits st shown m o -> st { stLooked = Just $! maybe 0 (+ within 0 0.25 (now - stDrawn st)) (stLooked st), stDrawn = now }
           | offerPrice o == p              -> st { stLooked = Nothing, stDrawn = now, stTicked = False }   -- the price of something else
    -- A new price. It can come in the same moment as another model, so what counts is what was shown when it was asked for.
    _ -> let (number, solid) = fromMaybe (onScreen m) (stAsked st)
             offer           = Offer number solid p
         in (noOffer st) { stOffer = Just offer, stLooked = if fits st shown m offer then Just 0 else Nothing, stDrawn = now }
  _ -> noOffer st
{-# INLINABLE uploadSeen #-}

readingTime :: Double
readingTime = 0.7

noOffer :: WindowState -> WindowState
noOffer st = st { stOffer = Nothing, stLooked = Nothing, stTicked = False, stPressed = False }

onScreen :: ShownModel -> (Int, Solidity)
onScreen m = (modelNumber m, modelSolid m)

-- | Is this price for what is on the screen? Not while the shape or the levels that were clicked are still being made.
fits :: WindowState -> Shown -> ShownModel -> Offer -> Bool
fits st shown m o = (offerModel o, offerSolid o) == onScreen m && pickedSolid st m == modelSolid m && not (shownMaking shown)

-- | The price on the button, if it is for exactly the model and the shape that are shown.
fitting :: WindowState -> Shown -> PriceNow -> Maybe Offer
fitting st shown price = case (price, shownModel shown, stOffer st) of
  (Priced p, Just m, Just o) | offerPrice o == p, fits st shown m o -> Just o
  _ -> Nothing

-- | What a press of the button pays for now. Nothing = it is grey and does nothing.
payable :: WindowState -> Shown -> PriceNow -> Maybe Offer
payable st shown price
  | stTicked st && not (stPressed st) && maybe False (>= readingTime) (stLooked st) && null (toBeFixed shown) && not (isReading shown) = fitting st shown price
  | otherwise = Nothing
{-# INLINABLE payable #-}

-- | Can one ask for a price now? Never while an answer is on its way, and never when nobody knows what became of the last upload.
mayAsk :: WindowState -> Shown -> PriceNow -> Bool
mayAsk st shown price = isJust (shownModel shown) && case price of
  NotAsked     -> True
  NoPrice _ _  -> True
  Refused _ _  -> True
  Priced _     -> isNothing (fitting st shown price) && not (stPressed st)
  _            -> False
{-# INLINABLE mayAsk #-}

-- | Only these stop an upload. A newer file that cannot be read does not: the model that is shown is still a good one.
toBeFixed :: Shown -> [Finding]
toBeFixed shown = filter ((== MustFix) . findingLevel) $ case shownFile shown of
  NewerNotRead _ _ -> maybe [] modelFindings (shownModel shown)
  _                -> findings shown

isReading :: Shown -> Bool
isReading shown = case shownFile shown of
  ReadingFile _ -> True
  _             -> False

-- | The one that was clicked, also while it is still being made.
pickedSolid :: WindowState -> ShownModel -> Solidity
pickedSolid st m = case wishSolid (stWishes st) of
  Just s | s `elem` modelSolids m -> s
  _                               -> modelSolid m

-- | Where the slider stands. A distance that this model does not reach was meant for another one.
standing :: WindowState -> ShownModel -> Double
standing st m = case wishAway (stWishes st) of
  Just away | away >= low, away <= high -> away
  _                                     -> modelAway m
  where (low, high) = modelReach m

-- ------------------------------------------------------------------------------------------------ places

-- | Where things stand, in whole pixels from the top left corner of the window. A size that is written as a number in this module
-- is in pixels at scale 1 ('units').
data Places = Places
  { plScale   :: !Float           -- ^ what this window is drawn with: the scale of the viewer, or less where it would not fit
  , plFont    :: !Float           -- ^ the same against the scale of the viewer, which the engine multiplies every font with
  , plFrame   :: !Float           -- ^ how high a button of the engine, a tick box and a slider are
  , plFrameX  :: !Float           -- ^ what such a button has left and right of its words
  , plGapX    :: !Float           -- ^ between two things in one line
  , plPadX    :: !Float           -- ^ the margin of the window, as every window of the viewer has it
  , plWide, plHigh :: !Float      -- ^ the window
  , plTop, plTall  :: !Float      -- ^ what lies under its title
  , plLeftW   :: !Float
  , plRightX, plRightW :: !Float
  , plTabs, plWalk :: !Float      -- ^ how high the rows above and below the large picture are
  , plBig, plSmall, plSolid :: !(Int, Int)
  }

-- | At scale 1 the window is 1240 x 640. Where there is less room the large picture gives way first, then everything gets smaller.
placesOf :: Frame -> Places
placesOf frame = Places
  { plScale = k, plFont = k / s, plFrame = frameH, plFrameX = style 12, plGapX = style 9, plPadX = padX
  , plWide = wide + 2 * padX, plHigh = tall + title + 2 * padY, plTop = title + padY, plTall = tall
  , plLeftW = leftW, plRightX = padX + leftW + gap, plRightW = rightW
  , plTabs = tabs, plWalk = walk
  , plBig = (truncate leftW, truncate (tall - tabs - u 4 - walk - u 4 - frameH - u 17 - u 3 - tileH - u 3 - u 18 - u 17 - u 17))
  , plSmall = (truncate ((leftW - 3 * u 9) / 4), truncate tileH)
  , plSolid = (truncate ((rightW - 2 * u 14 - 3 * u 10) / 4), truncate (u 66)) }
  where
    s = within 0.5 3 (frameScale frame)                         -- as OverlaySystem_SetUiScale
    -- The engine's margins (overlay_system.cpp:886-904, x 1.5) x the scale of the viewer, cut to whole pixels like ImGui's.
    style x = fromIntegral (truncate (x * s) :: Int)
    padX   = style 15
    padY   = style 12
    padF   = style 4.5
    title  = whole (20 * s) + 2 * padF
    roomW  = frameWide frame - 2 * padX
    roomH  = frameHigh frame - title - 2 * padY
    -- The three cards of the right side need 554, the left side with a picture 180 high needs 463.
    k      = max 0.5 (minimum [s, roomW / 1090, (roomH - 2 * padF) / 554, (roomH - 6 * padF) / 463])
    u      = whole . (* k)
    wide   = fromIntegral (floor (min (u 1210) roomW) :: Int)
    tall   = fromIntegral (floor (min (u 588) roomH) :: Int)
    gap    = u 10
    rightW = u 500
    leftW  = wide - gap - rightW
    frameH = u 20 + 2 * padF
    tileH  = u 94
    tabs   = max frameH (u 18 + u 17)
    walk   = max (u 7 + u 18 + u 17 + u 7) (u 6 + frameH + u 3 + u 17 + u 5)
{-# INLINABLE placesOf #-}

whole :: Float -> Float
whole x = fromIntegral (floor (x + 0.5) :: Int)
{-# INLINE whole #-}

-- | So many pixels at scale 1.
units :: Places -> Float -> Float
units pl = whole . (* plScale pl)

-- | How wide a button of the engine has to be: where the window is smaller than the viewer's scale asks for, the letters
-- shrink with it, but the room beside them does not.
roomFor :: Places -> Float -> Float -> Text -> Float
roomFor pl font least label = max (units pl least) (whole (textWidth (units pl font) label + 2 * plFrameX pl))
{-# INLINE units #-}

-- | A button so high at the height y, and where it ends. Above and below its words the engine leaves a margin that grows with the text size of the
-- viewer, and on a small screen this window does not grow with it. Where the words would hang out at the bottom, the button gets higher at both ends.
buttonIn :: Places -> Float -> Float -> Float -> Bool -> Word32 -> Text -> Float -> Float -> (Float, [UICmd])
buttonIn pl x y font bold i label wide high = (top + tall, SetCursorPos x top : written pl font bold [ ButtonSized i label wide tall ])
  where
    tall = max high (units pl font + plFrame pl - units pl 20)
    top  = max 1 (y + whole ((high - tall) / 2))

-- | The margin inside a card, and what is left between the margins of one on the right side.
edge, inner :: Places -> Float
edge pl = units pl 14
inner pl = plRightW pl - 2 * edge pl

physicsHigh :: Places -> Float
physicsHigh pl = sum (map (units pl) [8, 20, 6, 66, 3, 18, 4, 17, 17, 10])

-- | The same for all states of a price, so that nothing moves when it arrives.
priceHigh :: Places -> PriceNow -> ShownModel -> Float
priceHigh pl price m = case price of
  NoUploadYet -> sum (map (units pl) ([8, 28, 4, 17, 17] ++ [ 17 | leafy m ] ++ [6, 17, 17, 10]))
  _           -> plFrame pl + sum (map (units pl) [8, 54, 3, 51, 3, 3, 17, 17, 3, 36, 4, 17, 9])

-- | Does the estimate of the land impact have room for the line about loose leaves? What people wear has no estimate.
leafy :: ShownModel -> Bool
leafy m = modelLeaves m && not (modelWorn m)

-- | The line itself. Whoever has pressed Lighter knows it already. Its room stays, so nothing moves by that.
aboutLeaves :: ShownModel -> Text
aboutLeaves m = if modelLight m == AsItLooks then "Many loose leaves: Lighter costs much less." else ""

-- | What the work behind the window should know: what was chosen, and how large the pictures are on the screen.
uploadWishes :: Frame -> WindowState -> Shown -> Wishes
uploadWishes frame st shown = (stWishes st)
  { wishBig = plBig pl, wishSmall = plSmall pl, wishSolids = if maybe False modelWorn (shownModel shown) then (0, 0) else plSolid pl }
  where pl = placesOf frame
{-# INLINABLE uploadWishes #-}

-- ------------------------------------------------------------------------------------------------ the window

uploadWindow :: Frame -> WindowState -> Shown -> PriceNow -> [UICmd]
uploadWindow frame st shown price =
  [ SetWindowPos (whole (frameLeft frame + (frameWide frame - plWide pl) / 2)) (whole (frameTop frame + (frameHigh frame - plHigh pl) / 2))
  , SetWindowSizeAlways (plWide pl) (plHigh pl)
  , panelWindowCommand "MeshUpload"
    -- These two draw nothing. They tell the engine the scale of the one button that can be grey (KitButton, KitDisabledButton).
  , Kit KitStyleBegin 0 "" (plScale pl) 0 0, Kit KitStyleEnd 0 "" 0 0 0 ]
  ++ written pl 20 False (maybe (startPage pl st shown price) (modelPage pl st shown price) (shownModel shown))
  ++ [ EndWindow ]
  where pl = placesOf frame
{-# INLINABLE uploadWindow #-}

-- | As long as there is no model: what to do, or what went wrong.
startPage :: Places -> WindowState -> Shown -> PriceNow -> [UICmd]
startPage pl st shown price =
  [ SetCursorPos (plPadX pl) (plTop pl), BeginChild "##upload_start" wide (plTall pl) False ] ++ content ++ [ EndChild ]
  where
    wide = plWide pl - 2 * plPadX pl
    u    = units pl
    content = case shownFile shown of
      ReadingFile name ->
        centred 236 26 True ("Reading " <> shorten (u 26) (wide - u 240) name <> " ...") ++ centred 272 18 False "Large models take a few seconds."
      FileNotRead name f  -> notRead name f
      NewerNotRead name f -> notRead name f
      _ ->
        -- Who came to upload has to know it before a file is chosen.
        (case price of { NoUploadYet -> title 166 ++ centred 206 18 False noUploadYet; _ -> title 200 })
        ++ button 246 "Open a file..."
        ++ centred 306 18 False "From Blender: File > Export > glTF 2.0 (.glb or .gltf)."
        -- Blender leaves both out by itself: then half a mirrored chair arrives, and hidden old versions come along.
        ++ centred 332 18 False "There, tick Include > Visible Objects and Data > Mesh > Apply Modifiers."
        ++ maybe [] (centred 368 18 False . inTitleInk . strangerSays . shorten (u 18) (u 420)) (stStranger st)
    notRead name f =
      centred 60 26 True ("We cannot read " <> shorten (u 26) (wide - u 360) name <> " yet.")
      ++ [ SetCursorPos (whole ((wide - u 760) / 2)) (u 108), BeginChild "##upload_why" (u 760) (u 290) False ]
      ++ (UIText (findingText f) : Spacer (u 6) : concat [ step pl 0 n t | (n, t) <- zip [1 ..] (findingFix f) ])
      ++ [ EndChild ]
      ++ button 412 "Open another file..."
      -- The export of a chair.dae is a new file beside it, and nobody follows that one.
      ++ centred 468 18 False (if isModelFile (T.unpack name) then "Fix it and export again: this window follows by itself." else "Then open the new file, or drop it here.")
    title y = centred y 26 True "Drop a model here, or open one."
    centred y size bold text = SetCursorPos 0 (u y) : written pl size bold [ caption wide text ]
    button y label = let w = roomFor pl 20 220 label in snd (buttonIn pl (whole ((wide - w) / 2)) (u y) 20 True openId label w (u 40))

-- | In a version that looks and checks only: on the start page and beside every model. The menu says "(check only)" (Panels.hs).
noUploadYet :: Text
noUploadYet = "This version looks at your model and checks it. It cannot upload yet."

strangerSays :: Text -> Text
-- On the empty page the engine cuts it after 127 letters, and 56 of them are left beside the longest name.
strangerSays name = "We cannot read " <> name <> ". It has to be a .glb or .gltf file."

modelPage :: Places -> WindowState -> Shown -> PriceNow -> ShownModel -> [UICmd]
modelPage pl st shown price m = lookingSide pl st shown m
  ++ card "##upload_status" (plTop pl) statusHigh (status pl st shown statusHigh)
  ++ card "##upload_physics" (plTop pl + statusHigh + gap) (physicsHigh pl) (physics pl st shown m)
  ++ card "##upload_price" (plTop pl + plTall pl - cardHigh) cardHigh (priceCard pl st shown price m)
  where
    gap        = units pl 8
    cardHigh   = priceHigh pl price m
    statusHigh = plTall pl - 2 * gap - physicsHigh pl - cardHigh
    card name y high cmds = [ SetCursorPos (plRightX pl) y, BeginChild name (plRightW pl) high False ] ++ cmds ++ [ EndChild ]

-- ------------------------------------------------------------------------------------------------ the left side: pictures

lookingSide :: Places -> WindowState -> Shown -> ShownModel -> [UICmd]
lookingSide pl st shown m = tabs ++ title ++ view ++ heading ++ (if nothingToSend m then [] else concatMap tile (levels m))
  where
    u     = units pl
    left  = plPadX pl
    wide  = plLeftW pl
    page  = wishPage (stWishes st)
    away  = standing st m
    here  = length (takeWhile ((<= away) . detailFrom) (drop 1 (modelDetails m)))   -- the level that is seen from there
    (bigW, bigH) = both (plBig pl)
    viewY = plTop pl + plTabs pl + u 4
    headY = viewY + bigH + plWalk pl + u 4
    textY = headY + whole ((plFrame pl - u 20) / 2)
    underY = headY + plFrame pl
    tileY  = underY + u 17 + u 3

    tabs = SetCursorPos left (plTop pl + whole ((plTabs pl - plFrame pl) / 2))
         : drop 1 (concat [ [ SameLine, ButtonToolbar (pageId p) (pageName p) (p == page) ] | p <- pages ])
    tabsW  = sum [ textWidth (u 20) (pageName p) + 2 * plFrameX pl + plGapX pl | p <- pages ]
    titleX = left + whole tabsW + u 8
    titleW = left + wide - titleX
    title = line pl titleX (plTop pl) 18 True Plain (if titleW < u 40 then "" else shorten (u 18) titleW (modelName m <> several))
         ++ maybe [] (line pl titleX (plTop pl + u 18) 17 False Quiet) sizeAbove
    -- The size shows at a glance that somebody has exported in the wrong unit, so it is never cut. Where a small window with a large
    -- scale has no room for it beside the tabs, it takes the line below "You stand ...".
    sizeAbove = find ((<= titleW) . textWidth (u 17)) [ sizeSays (modelSize m), sizeShort (modelSize m) ]
    several | modelWorn m        = ", worn on the body"
            | modelObjects m > 1 && not (refused m) = " (" <> counted (modelObjects m) "object" "objects" <> ")"
            | otherwise          = ""

    view = [ SetCursorPos left viewY, BeginChild "##upload_view" wide (bigH + plWalk pl) False ] ++ picture ++ walk ++ [ EndChild ]
    picture
      | shownHeavy shown = overPicture "This model is too heavy to draw here. Everything else still works."
      | noPicture        = overPicture "We have no picture of this model."
      | otherwise = [ SetCursorPos 0 0, Picture (slotNow shown bigSlot) bigW bigH, SetCursorPos 0 0, DragArea turnId bigW bigH ]
                 ++ (if bigSlot `elem` shownFilled shown then [] else overPicture "Drawing it ...")
    -- It could not be drawn. The list on the right says why.
    noPicture = bigSlot `notElem` shownFilled shown && not (shownDrawing shown) && any ((== DamagedPart) . findingKind) (modelFindings m)
    overPicture text = [ SetCursorPos 0 (whole (bigH / 2) - u 10), caption bigW text ]
    -- ImGui makes a slider 0.65 times as wide as the window around it. So the words and the slider share one, and it is never too long.
    sliderX = wide - whole (0.65 * wide) - u 10
    walk = line pl (u 10) (bigH + u 7) 18 True Plain ("You stand " <> saidAway away <> " away")
        ++ line pl (u 10) (bigH + u 7 + u 18) 17 False Quiet
             (if isJust sizeAbove then "pull to walk back" else shorten (u 17) (sliderX - u 20) (sizeShort (modelSize m)))
        ++ [ SetCursorPos sliderX (bigH + u 6)
           , SliderFloatMetres awayId "##upload_away" (double2Float away) (double2Float (fst (modelReach m))) (double2Float (snd (modelReach m))) ]
        ++ line pl sliderX (bigH + u 6 + plFrame pl + u 3) 17 False Quiet (shorten (u 17) (wide - sliderX) hint)
    hint | shownHeavy shown                 = ""
         | modelWorn m && page == SolidPage = "It is worn on the body, so nobody bumps into it."
         | nothingToSend m && page == SolidPage = ""
         | otherwise                        = pageHint page

    -- What the four pictures are, and on the right side how light those should be that we make. While others are made it says so. There is
    -- always room for that beside the heading, or it takes the place of the heading. So nothing moves.
    heading = line pl left textY 20 True Plain seen ++ (if choosing then theLights else line pl left underY 17 False Quiet (shorten (u 17) wide (if nothingToSend m then fixFirst else distances)))
    theLights = line pl (lightsX - u 8 - whole (textWidth (u 17) beside + 0.5)) (textY + u 3) 17 False Quiet beside
             ++ concat [ [ SetCursorPos x headY, ButtonToolbar (lightId l) (onButton l) (l == light) ] | (l, x) <- zip lights (scanl (\x l -> x + buttonW l + plGapX pl) lightsX lights) ]
             ++ line pl (left + wide - whole (textWidth (u 17) forWhat + 0.5)) underY 17 False Quiet forWhat
    choosing = lightsThere pl shown m
    light    = if shownMaking shown then wishLight (stWishes st) else modelLight m
    -- Each button says what the land impact would be, so that nobody has to click to learn it. They have only their names when something has to be
    -- fixed first, and in a narrow window, where the word before them has no room.
    numbers    = not (refused m) && lightsWide pl (snd . lightSays m) + u 8 + textWidth (u 17) longer <= wide
    -- For the engine a button is what stands behind the ###, so it stays the same one when the number comes. Otherwise a click just then would be lost.
    onButton l = (if numbers then filled (lightSays m l) else lightName l) <> "###light" <> T.pack (show (fromEnum l))
    lightsW    = lightsWide pl atMost
    atMost     = if numbers then snd . lightSays m else lightName
    buttonW l  = textWidth (u 20) (atMost l) + 2 * plFrameX pl
    filled (says, most) = says <> T.replicate (max 0 (round ((textWidth 1 most - textWidth 1 says) / textWidth 1 " "))) " "
    lightsX  = left + wide - whole (lightsW + 0.5)
    room     = if choosing then lightsX - left - u 8 else wide
    (seen, beside)
      | not choosing            = (long, "")
      | sideBySide long longer  = (long, word)
      | sideBySide short longer = (short, word)
      | room < u 40             = ("", "")
      | shownMaking shown       = ("", shorten (u 17) room making)
      | numbers                 = ("", word)
      | otherwise               = (shorten (u 20) room short, "")
    sideBySide a b = textWidth (u 20) a + u 14 + textWidth (u 17) b <= room
    -- It stands before the buttons and says what their numbers are, or for a moment that others are being made.
    word      = if shownMaking shown then making else if numbers then impacts else ""
    longer    = if textWidth 1 impacts > textWidth 1 making then impacts else making
    impacts   = "Land impact:"
    long      = "What people see from where they stand"
    short     = "What people see"
    making    = "Making them ..."
    distances = "distances for this size, at the usual detail setting"
    fixFirst  = "First fix what stands in red on the right."
    -- Seen from near, a tree is ragged with it.
    forWhat   = "Lightest: for things in the background"

    (tileW, tileH) = both (plSmall pl)
    tile (n, d) =
      [ SetCursorPos x tileY, PictureButton (levelId n) (slotNow shown (detailSlot n)) tileW tileH (n == here) ]
      ++ line pl x wordsY 18 True Plain (shorten (u 18) tileW (levelName (map detailFrom (drop 1 (modelDetails m))) n))
      ++ line pl x (wordsY + u 18) 17 False Plain (shorten (u 17) tileW (counted (detailTriangles d) "triangle" "triangles"))
      ++ line pl x (wordsY + u 18 + u 17) 17 False Quiet (shorten (u 17) tileW (if detailOwn d then "from your file" else if detailMade d then "made for you" else "not in your file"))
      where x      = left + fromIntegral n * (tileW + u 9)
            wordsY = tileY + tileH + u 3

both :: (Int, Int) -> (Float, Float)
both (w, h) = (fromIntegral w, fromIntegral h)

pageName, pageHint :: Page -> Text
pageName page = case page of
  LookPage      -> "Look"
  TrianglesPage -> "Triangles"
  InsideOutPage -> "Inside out"
  SolidPage     -> "Physics"
pageHint page = case page of
  LookPage      -> "Drag the picture to turn it, double click to go back."
  TrianglesPage -> "The lines are the edges of its triangles."
  InsideOutPage -> "Where the colour warns you, people look through a hole."
  SolidPage     -> "People bump into the shape that lies over it."

lightName :: Lightness -> Text
lightName light = case light of
  AsItLooks -> "True to the look"
  Lighter   -> "Lighter"
  Lightest  -> "Lightest"

-- | Are the three buttons for lighter levels on the screen? With very large letters a small window has no room for them, not even for their names.
lightsThere :: Places -> Shown -> ShownModel -> Bool
lightsThere pl shown m = canBeLighter shown m && lightsWide pl lightName <= plLeftW pl

-- | How wide the three of them are together, with these words on them.
lightsWide :: Places -> (Lightness -> Text) -> Float
lightsWide pl says = sum [ textWidth (units pl 20) (says l) + 2 * plFrameX pl | l <- lights ] + 2 * plGapX pl

-- | With what the land impact would be, and the longest that it may become: from the start there is room for three digits, or for as many as the
-- heaviest look has that is known. Otherwise the buttons would move when the number comes, perhaps just when somebody clicks.
lightSays :: ShownModel -> Lightness -> (Text, Text)
lightSays m light = (name <> number, name <> foldl longest "000" (T.map zero . say <$> modelImpact m : [ i | Just (Just i) <- map (lightImpact m) lights ]))
  where
    name        = lightName light <> " "
    number      = maybe "..." (maybe "" say) (lightImpact m light)
    say         = commas . impactAbout
    zero c      = if c == ',' then c else '0'
    longest a b = if textWidth 1 b > textWidth 1 a then b else a

-- | Given are the three distances at which the picture changes.
levelName :: [Double] -> Int -> Text
levelName changes n = case drop (n - 1) changes of
  (from : to : _) | n > 0  -> betweenSays from to
  (to : _)        | n == 0 -> "Up to " <> saidAway to
  _                        -> "Further"

-- | 85 cm wide, 80 cm deep, 95 cm high. The short one is for a narrow place: 85 x 80 x 95 cm.
sizeSays, sizeShort :: Vec3 -> Text
sizeSays (Vec3 x y z) = side x <> " wide, " <> side y <> " deep, " <> side z <> " high"
sizeShort (Vec3 x y z) = T.intercalate " x " (if unit x == unit z && unit y == unit z then [ number x, number y, side z ] else map side [ x, y, z ])
  where number = T.dropWhileEnd (== ' ') . fst . T.breakOnEnd " " . side
        unit   = snd . T.breakOnEnd " " . side

side :: Double -> Text
side a | a >= 0.095 && a < 0.995 = commas (round (100 * a)) <> " cm"
       | otherwise               = metres a

-- ------------------------------------------------------------------------------------------------ the right side: is it ready?

status :: Places -> WindowState -> Shown -> Float -> [UICmd]
status pl st shown high = mark ++ line pl (x0 + u 30) (u 9) 20 True (if ready then Plain else Alarm) (headline (length fixes))
  ++ openAgain
  ++ line pl x0 fileY 17 False (if quiet then Quiet else Warn) (shorten (u 17) (inner pl) fileSays)
  ++ [ SetCursorPos x0 listY, BeginChildSpaced "##upload_findings" (inner pl + u 8) listHigh False 0.5 ]
  ++ written pl 18 False list ++ [ EndChild ]
  where
    u     = units pl
    x0    = edge pl
    another = roomFor pl 17 150 "Open another..."
    (openEnds, openAgain) = buttonIn pl (x0 + inner pl - another) (u 7) 17 False openId "Open another..." another (u 27)
    -- Where the button had to grow, the line about the file stands below it. Beside it the line would lose its end, and there stands the file's name.
    (fileY, listY) = if openEnds > u 37 then (openEnds, openEnds + u 17 + u 4) else (u 37, u 58)
    listHigh = max 1 (high - listY - u 10)   -- for the engine a height below 0 means something else
    fixes = toBeFixed shown
    ready = null fixes
    mark | ready     = [ SetCursorPos x0 (u 8), Kit KitSuiteCardIcon 0 "\x2713" (u 22) 0 1 ]
         | otherwise = line pl (x0 + u 8) (u 7) 24 True Alarm "!"
    (quiet, fileSays) = case shownFile shown of
      ReadingFile name    -> (False, "Reading " <> name <> " ...")
      NewerNotRead name _ -> (False, "This is still the model from before the change. " <> name)
      FileNotRead name _  -> (False, "This is the model from before. We cannot read " <> name)
      FileIsRead name     -> (True, name)
      NoFile              -> (True, "")

    list = maybe [] (\name -> [ inked Warn (strangerSays name), Spacer (u 4) ]) (stStranger st)
        ++ concatMap finding urgent
        ++ (if null urgent || null advice then [] else [ inked Quiet "The rest is advice. It does not stop you.", Spacer (u 4) ])
        ++ concatMap finding advice
        ++ [ inked Quiet (commas more <> " more") | more > 0 ]
        ++ [ inked Quiet "Change it in Blender and export again: this window follows by itself."
           , inked Quiet "Does it look different in Blender? Tick Data > Mesh > Apply Modifiers in the export window." ]
    listed = zip [0 ..] (keyed (findings shown))
    more   = length (findings shown) - length listed
    urgent = [ f | f@(_, (_, g)) <- listed, findingLevel g == MustFix ]
    advice = [ f | f@(_, (_, g)) <- listed, findingLevel g /= MustFix ]

    finding :: (Int, ((Kind, Int), Finding)) -> [UICmd]
    finding (n, (key, f)) = written pl 18 True [ uncurry inked (if newer then (Warn, "!") else levelMark (findingLevel f)) ]
      ++ [ SameLineAt (u 18), UIText ((if newer then "The file has changed, but we cannot read it yet: " else "") <> findingText f) ]
      ++ maybe [] (\click -> [ Spacer 0, SameLineAt (u 18), UIText click ]) (quicker key)
      ++ maybe [] (\names -> [ Spacer 0, SameLineAt (u 18), inked Quiet names ]) (namesOf f)
      ++ (if null (findingFix f) then [] else
           [ Spacer 0, SameLineAt (u 18), TextButton (stepsId n) ((if open then "Hide the steps" else "How to fix it in Blender") <> "##steps" <> T.pack (show n)) 0.95 0.75 0.30 ]
           ++ (if open then concat [ step pl (u 18) i t | (i, t) <- zip [1 ..] (findingFix f) ] else []))
      ++ [ Spacer (u 5) ]
      where open  = stSteps st == Just key
            newer = n == 0 && newerNotRead
    -- What one click does comes before what can be done in Blender. It is about the whole model, so it is said once, though there can be two findings
    -- of this kind. The number takes a moment. Its row is there from the start, so the rows below do not move when it comes. (In large letters a long
    -- number can need a second row.)
    quicker :: (Kind, Int) -> Maybe Text
    quicker key = do
      m <- shownModel shown
      guard (key == (NoLowerLevels, 0) && modelLight m == AsItLooks && lightsThere pl shown m && not (refused m))
      let now  = impactAbout (modelImpact m)
          -- Only the shape gets lighter. Where something else is as much as the whole, nothing is promised before the number is there.
          rest = maximum (1 : map wholeWeight (0.5 * fromIntegral (modelObjects m) : maybe [] pure (impactSolid (modelImpact m))))
      lighter <- case lightImpact m Lighter of
        Nothing | rest < now                -> Just "..."
        Just (Just i) | impactAbout i < now -> Just (commas (impactAbout i))
        _                                   -> Nothing
      Just ("One click on Lighter makes it about " <> lighter <> " instead of " <> commas now <> ".")
    newerNotRead = case shownFile shown of
      NewerNotRead _ _ -> True
      _                -> False

headline :: Int -> Text
headline 0 = "Your model is ready"
headline 1 = "One thing has to be fixed first"
headline n = commas n <> " things have to be fixed first"

levelMark :: Level -> (Ink, Text)
levelMark level = case level of
  MustFix    -> (Alarm, "!")
  ShouldFix  -> (Warn, "!")
  GoodToKnow -> (Info, "i")

-- | Which objects, materials or pictures it is about, when the sentence does not say it itself.
namesOf :: Finding -> Maybe Text
namesOf f = case take 3 (filter (not . T.null . T.strip) (findingWhere f)) of
  names@(name : _) | not (name `T.isInfixOf` findingText f) -> Just (T.intercalate ", " (map (tidy 40) names) <> others)
  _ -> Nothing
  where others = let n = length (findingWhere f) - 3 in if n > 0 then " and " <> commas n <> " more" else ""

-- | A numbered step, so many pixels from the left.
step :: Places -> Float -> Int -> Text -> [UICmd]
step pl x n text = [ Spacer 0, SameLineAt (x + 1), inked Quiet (T.pack (show n) <> "."), SameLineAt (x + units pl 24), UIText text ]

-- ------------------------------------------------------------------------------------------------ the right side: physics

physics :: Places -> WindowState -> Shown -> ShownModel -> [UICmd]
physics pl st shown m = line pl x0 (u 8) 20 True Plain "Physics"
  ++ line pl (x0 + whole (textWidth (u 20) "Physics") + u 12) (u 11) 17 False Quiet "what people bump into"
  ++ shapes
  where
    shapes | null (choices m) = line pl x0 (u 40) 18 False Plain "It is worn on the body, so nobody bumps into it."
           | nothingToSend m  = line pl x0 (u 40) 17 False Quiet "First fix what stands in red above."
           | otherwise        = concat (zipWith tile [0 ..] (choices m)) ++ para pl "##upload_solid" (nameY + u 18 + u 4) 2 Quiet (solidSays picked)
    u      = units pl
    x0     = edge pl
    picked = pickedSolid st m
    (w, h) = both (plSolid pl)
    tileY  = u 8 + u 20 + u 6
    nameY  = tileY + h + u 3
    tile :: Int -> Solidity -> [UICmd]
    tile n s = [ SetCursorPos x tileY, PictureButton (solidId s) (slotNow shown (solidSlot s)) w h (s == picked), SetCursorPos x nameY ]
            ++ written pl 18 False [ caption w (if s == picked then inTitleInk (solidName s) else solidName s) ]
      where x = x0 + fromIntegral n * (w + u 10)

solidName, solidSays :: Solidity -> Text
solidName s = case s of
  FromFile       -> "Your file"
  OneBox         -> "Box"
  OneWrap        -> "One wrap"
  LooseParts     -> "Loose parts"
  ExactTriangles -> "Exact"
solidSays s = case s of
  FromFile       -> "The shape you built yourself."
  OneBox         -> "The cheapest. Right for crates, walls and signs."
  OneWrap        -> "As if foil were put around it. Cheap, and right for most furniture. Nobody can walk through an opening in it."
  LooseParts     -> "Every part gets a wrap of its own (up to 12), so people can walk between the legs."
  ExactTriangles -> "For floors and stairs. Every triangle of your simplest level counts. Only Second Life knows its land impact."

-- ------------------------------------------------------------------------------------------------ the right side: what it costs

-- | What the middle of the price card holds.
data Middle = RightsAndTick | Says [(Ink, Text)]

priceCard :: Places -> WindowState -> Shown -> PriceNow -> ShownModel -> [UICmd]
priceCard pl st shown price m = case price of
  NoUploadYet -> impact x0 ++ para pl "##upload_weighs" (u 40) 2 Quiet weighsLong
    ++ (if leafy m && not (refused m) then line pl x0 (u 40 + 2 * u 17) 17 False Plain (aboutLeaves m) else [])
    ++ para pl "##upload_later" (u 40 + (if leafy m then 3 else 2) * u 17 + u 6) 2 Plain noUploadYet
  NotAsked           -> laid (askNow "Ask for the price" "Asking costs nothing.") (Says [(Quiet, "Second Life names a price for this model with this physics shape.")]) (off "Upload")
  AskingPrice        -> laid (told "Asking ..." "It takes a few seconds.") (Says []) (off "Upload")
  NoPrice why steps  -> laid (askNow "Ask again" "No price came back.") (refusal why steps) (off "Upload")
  Refused why steps  -> laid (askNow "Ask for the price" "It was refused.") (refusal why steps) (off "Upload")
  Priced p
    | stPressed st                       -> sending p     -- at once, also when it takes a moment until the price says so
    | isNothing (fitting st shown price) -> laid (askNow "Ask again" "Something has changed since.") (Says []) (off "Upload")
    | isJust (payable st shown price)    -> laid (costs p) RightsAndTick (on payId (uploadFor p))
    | otherwise                          -> laid (costs p) RightsAndTick (off (uploadFor p))
  Sending p          -> sending p
  Uploaded name paid -> laid (told "Done" ("You paid L$ " <> commas paid <> ".")) (Says [(Plain, tidy 80 name <> " is in your inventory.")]) (on itemId "Show in inventory")
  NotKnown name      -> laid (told "No answer" "It was sent once.")
    (Says [(Warn, "We don't know yet if it went through. Look in your inventory first."), (Quiet, "Its name there is " <> tidy 80 name <> ".")]) (on inventoryId "Open the inventory")
  where
    u  = units pl
    x0 = edge pl
    -- What it costs and what it weighs side by side, then the middle, a warning, the one large button and the small print.
    laid leftSide middle button = leftSide ++ impact (x0 + u 252)
      ++ (if isNothing said && not (modelWorn m) then line pl (x0 + u 252) (u 43) 17 False Quiet weighsShort else [])
      ++ middleOf middle ++ maybe [] (uncurry (para pl "##upload_warning" warnY 2)) warning
      ++ SetCursorPos x0 buttonY : button ++ line pl x0 (buttonY + u 36 + u 4) 17 False Quiet smallPrint
    middleY = u 8 + u 54 + u 3
    tickY   = middleY + u 51 + u 3
    warnY   = tickY + plFrame pl + u 3
    buttonY = warnY + 2 * u 17 + u 3
    smallPrint = case price of
      Uploaded _ _ -> ""
      NotKnown _   -> "Nothing is sent a second time."
      _ | afterPaying -> "We send it once."
        | otherwise   -> "Nothing is charged before you press this. We send it once."

    sending p = laid (costs p) (Says [(Plain, "Sending it to Second Life ..."), (Quiet, "The answer can take some minutes. You can go on with something else.")]) (off "Sending ...")
    askNow label below = snd (buttonIn pl x0 (u 6) 18 True askId label (roomFor pl 18 200 label) (u 33)) ++ line pl x0 (u 43) 17 False Quiet below
    told big below     = line pl x0 (u 8) 24 True Plain big ++ line pl x0 (u 43) 17 False Quiet below
    costs p            = line pl x0 (u 8) 28 True Plain ("L$ " <> commas (priceLinden p))
                      ++ maybe [] (\has -> line pl x0 (u 43) 17 False (if has < priceLinden p then Warn else Quiet) (balance has p)) (priceBalance p)
    balance has p
      | has < priceLinden p = "you have L$ " <> commas has <> ": not enough"
      | otherwise           = "you have L$ " <> commas has <> ", then L$ " <> commas (has - priceLinden p)
    uploadFor p        = "Upload for L$ " <> commas (priceLinden p)
    on i label         = [ Kit KitButton i label 0 (inner pl / plScale pl) 36 ]
    off label          = [ Kit KitDisabledButton payId label 0 (inner pl / plScale pl) 36 ]

    -- The notice has room for three lines and scrolls where the font is wider. The box lies in the look of the suite, because
    -- there it has a rim (ui_suite_kit.h, Begin): the usual one has nearly the colour of the card, and this one has to be seen.
    middleOf RightsAndTick = SetCursorPos x0 middleY : BeginChild "##upload_rights" (inner pl) (u 51) False
      : written pl 17 False [ inked Quiet rightsNotice ]
      ++ [ EndChild, SetCursorPos x0 (tickY - u 3), BeginChild "##upload_tick" (inner pl) (plFrame pl + 2 * u 3) False, Kit KitSuiteBegin 0 "" (plScale pl) 0 0
         , SetCursorPos (u 6) (u 3), Checkbox tickId "I made this, or I have the right to upload it." (stTicked st), Kit KitSuiteEnd 0 "" 0 0 0, EndChild ]
    middleOf (Says [])     = []
    middleOf (Says texts)  = SetCursorPos x0 middleY : BeginChildSpaced "##upload_message" (inner pl) (u 53 + plFrame pl) False 0.5
      : written pl 18 False [ inked i t | (i, t) <- texts ] ++ [ EndChild ]
    refusal why steps = Says ((Warn, tidy 2000 why) : (Plain, "Nothing was charged.") : [ (Quiet, tidy 2000 t) | t <- steps ])

    -- Directly above the button, so that nobody pays without having seen it.
    warning
      | afterPaying              = Nothing
      | not (null (toBeFixed shown)) = Just (Alarm, "First fix what stands in red above.")
      | isReading shown          = Just (Warn, "The file has changed. We are reading it again.")
      -- Leaves mostly have the next finding too, because their levels stay heavy or cannot be made. It stands in the list above anyway. When
      -- something else has no lowest level, 'modelLeaves' is False. So with leaves it never says that levels are missing.
      | leafy m, modelLight m == AsItLooks = Just (Plain, aboutLeaves m)
      | not (leafy m), any ((== NoLowerLevels) . findingKind) (findings shown) = Just (Warn, "Lower levels of detail are missing, and that raises the land impact. How to make them stands in the list above.")
      | isJust (fitting st shown price) && not (stTicked st) = Just (Quiet, "First tick the line above. Then the button works.")
      | otherwise                = Nothing
    afterPaying = case price of
      Priced _     -> stPressed st
      Sending _    -> True
      Uploaded _ _ -> True
      NotKnown _   -> True
      _            -> False

    -- A number without "about" only when Second Life has said it.
    said = case price of
      Priced p | stPressed st || isJust (fitting st shown price) -> Just (priceImpact p)
      Sending p -> Just (priceImpact p)
      _         -> Nothing
    impact x
      | modelWorn m = line pl x (u 8) 24 True Plain "No land impact" ++ (if isJust said then [] else line pl x (u 43) 17 False Quiet "because it is worn")
      | noNumber    = line pl x (u 8) 24 True Plain "No land impact yet"
      | otherwise   = line pl x (u 8) 28 True Plain number ++ line pl (x + whole (textWidth (u 28) number) + u 9) (u 16) 18 False Quiet "land impact"
    noNumber = isNothing said && refused m
    number = maybe ("about " <> commas (impactAbout ours)) commas said
    ours   = modelImpact m
    shape  = weight (impactShape ours)
    larger = maximum (map wholeWeight (impactShape ours : maybe [] pure (impactSolid ours)))
    -- Second Life compares three sums. The third one is a half for each object. With many small objects it is the largest.
    manyObjects = impactAbout ours > max 1 larger
    -- In that card the warning above the button says what to do. It has no room for three sums: with many small objects it names the one that counts.
    weighsShort
      | refused m   = ""
      | manyObjects = "a half for each object"
      | otherwise   = "shape " <> shape <> ", physics " <> maybe "unknown" weight (impactSolid ours)
    weighsLong
      | modelWorn m = ""
      | refused m   = "First fix what stands in red above."
      | otherwise   = "Our estimate. Shape " <> shape <> case impactSolid ours of
          Nothing    -> fromMaybe "." neither <> " Only Second Life knows what the physics weighs."
          Just solid -> ", physics " <> weight solid <> fromMaybe "; the larger one counts." neither
    -- Where the number above comes from when it is neither the shape nor the physics. Without it the words would contradict the number.
    neither :: Maybe Text
    neither
      | manyObjects = Just ", and every object counts at least a half."
      | larger < 1  = Just "; no model counts less than 1."
      | otherwise   = Nothing

-- | OUR words, not Linden Lab's: their upload window has no text about rights at all (floater_model_preview.xml, looked up in
-- viewer 22c7d0383; the nearest is the question "This upload will cost L$[PRICE], do you wish to continue with the upload?",
-- notifications.xml:9331). The address of the terms is the one they use themselves (notifications.xml:6593).
rightsNotice :: Text
rightsNotice = "Upload only what you made yourself, or what its maker allows you to upload to Second Life. Finding or buying a model is not enough for that. The Terms of Service count for every upload: secondlife.com/corporate/tos.php"

-- ------------------------------------------------------------------------------------------------ small pieces

-- | What the engine makes of these in its three themes: the ink of the text, a quieter one, red, amber and blue. In the two light
-- themes the quiet one is the ink of the text.
data Ink = Plain | Quiet | Alarm | Warn | Info

inked :: Ink -> Text -> UICmd
inked i text = case i of
  Plain -> UIText text
  Quiet -> ColorText text 0.592 0.592 0.624
  Alarm -> ColorText text 1.0 0.36 0.36
  Warn  -> ColorText text 0.95 0.75 0.30
  Info  -> ColorText text 0.50 0.70 0.95

-- | In a font of this height (at scale 1), semibold or not.
written :: Places -> Float -> Bool -> [UICmd] -> [UICmd]
written pl size bold cmds = PushFont (size * plFont pl) bold : cmds ++ [ PopFont ]

-- | One line at a place.
line :: Places -> Float -> Float -> Float -> Bool -> Ink -> Text -> [UICmd]
line pl x y size bold i text
  | T.null text = []
  | otherwise   = SetCursorPos x y : written pl size bold [ inked i text ]

-- | A few lines between the margins of a card on the right side, broken by the engine. Its place has room for so many.
para :: Places -> Text -> Float -> Int -> Ink -> Text -> [UICmd]
para pl name y rows i text
  | T.null text = []
  | otherwise   = SetCursorPos (edge pl) y : BeginChild name (inner pl) (fromIntegral rows * units pl 17) False
                : written pl 17 False [ inked i text ] ++ [ EndChild ]

-- | In the middle of so many pixels. The engine measures it, so it is right in every font.
caption :: Float -> Text -> UICmd
caption wide text = Kit KitSuiteCaption 0 text wide 0 0

-- | For a 'caption': semibold, in the ink that the theme has for titles.
inTitleInk :: Text -> Text
inTitleInk text = "\x1E" <> text <> "\x1E"

-- | How wide a line of this height can be, in pixels. Its letters have the width of the widest of our fonts (Inter, Segoe UI and
-- Segoe UI Semibold: engine/overlay_system.cpp:949-986), so on most screens it is a sixth narrower.
textWidth :: Float -> Text -> Float
textWidth size text = size * fromIntegral (T.foldl' (\sofar c -> sofar + letterWidth c) 0 text) / 1000
{-# INLINABLE textWidth #-}

-- | In thousandths of the height of the line.
letterWidth :: Char -> Int
letterWidth c
  | c >= ' ' && c <= '~' = letterWidths VU.! (ord c - 32)
  | c >= '\x2E80'        = 1000      -- Chinese, Japanese, Korean, emoji
  | otherwise            = 760

-- | From the space to the tilde.
letterWidths :: VU.Vector Int
letterWidths = VU.fromList
  [ 233, 238, 385, 524, 531, 812, 602, 248, 302, 302, 415, 547, 239, 381, 239, 311, 522, 406, 505, 511, 534, 491, 513, 468, 512, 513, 239, 250, 547, 547, 547, 423
  , 799, 571, 541, 604, 597, 497, 488, 617, 615, 222, 472, 556, 468, 747, 623, 632, 528, 632, 532, 531, 534, 616, 571, 815, 564, 561, 520, 302, 305, 302, 523, 377
  , 267, 465, 507, 473, 507, 482, 306, 507, 489, 201, 201, 454, 201, 724, 489, 496, 507, 507, 312, 437, 272, 489, 465, 677, 452, 465, 457, 353, 275, 353, 547 ]
{-# NOINLINE letterWidths #-}

-- | As much of it as fits, with three dots when something is missing: a font of so many pixels, a place of so many.
shorten :: Float -> Float -> Text -> Text
shorten size place text
  | T.compareLength text 300 /= GT && textWidth size text <= place = text
  | otherwise = T.dropWhileEnd (== ' ') (T.take (go 0 (3 * letterWidth '.') (T.unpack start)) start) <> "..."
  where
    start = T.take 300 text
    most  = floor (1000 * place / size) :: Int
    go :: Int -> Int -> String -> Int
    go n used (c : cs) | used + letterWidth c <= most = go (n + 1) (used + letterWidth c) cs
    go n _ _ = n
{-# INLINABLE shorten #-}

-- | 1,204
commas :: Int -> Text
commas n
  | n < 0     = "-" <> commas (negate n)
  | n < 1000  = T.pack (show n)
  | otherwise = commas (n `quot` 1000) <> "," <> T.justifyRight 3 '0' (T.pack (show (n `rem` 1000)))

-- | One of the sums behind the land impact, rounded as the land impact itself ('Viewer.Upload.Solid.impactOf'), so it is never more than the number above it.
weight :: Double -> Text
weight x = if wholeWeight x < 1 then "under 1" else commas (wholeWeight x)

wholeWeight :: Double -> Int
wholeWeight x = floor (x + 0.5 + 1.0e-6)

-- | 1.6, and 2 for 2.0.
oneDecimal :: Double -> Text
oneDecimal x = commas (n `quot` 10) <> (if n `rem` 10 == 0 then "" else "." <> T.pack (show (n `rem` 10)))
  where n = max 0 (round (10 * x)) :: Int

-- | How far away, with as few digits as a person would say: 3 m, 1.4 m, 40 cm.
apart :: Double -> (Text, Text)
apart x
  | x >= 2.95  = (commas (round x), "m")
  | x >= 0.995 = (oneDecimal x, "m")
  | otherwise  = (commas (max 1 (round (100 * x))), "cm")

saidAway :: Double -> Text
saidAway x = let (n, unit) = apart x in n <> " " <> unit

-- | 3 to 12 m, 80 cm to 3 m.
betweenSays :: Double -> Double -> Text
betweenSays from to
  | unit == unit' = n <> " to " <> saidAway to
  | otherwise     = saidAway from <> " to " <> saidAway to
  where (n, unit)  = apart from
        (_, unit') = apart to

within :: Ord a => a -> a -> a -> a
within low high = max low . min high
{-# INLINE within #-}
