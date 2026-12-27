{-# LANGUAGE OverloadedStrings #-}
-- | Viewer.GUI.AvatarWindow (lane-AVATAR, 2026-12-22): the window "My avatar" as a pure state. 'onEvent' takes a click
-- and gives back the new state and what has to be done outside, 'fromServer' and 'noteSave' tell it what came in, 'view'
-- draws it. The numbers behind the sliders are Viewer.Avatar.ShapeEdit's, a save is Viewer.Avatar.SaveShape's, the file
-- of the unsaved changes is Viewer.Avatar.UnsavedShape's, and Viewer.GUI.AvatarEditor connects all of it to the viewer.
--
-- Unsaved changes belong to the shape they were made on. When another one is put on they come off and wait for theirs
-- ('Kept'); 'wantedFile' says what has to be in the file.
--
-- Test: app/AvatarWindowSelftest.hs. PIN class: FREE (pure).
module Viewer.GUI.AvatarWindow
  ( Win(..)
  , Tab(..)
  , Page(..)
  , Worn(..)
  , Kept(..)
  , Act(..)
  , newWin
  , onEvent
  , windowClosed
  , fromServer
  , noteSave
  , endUnseen
  , quitWaits
  , quitWaitSecs
  , noteWorn
  , noteKept
  , wantedFile
  , measured
  , view
  , windowPlace
  , previewShape
  , changesOf
  , lockedBy
  , cantShow
  , weightsFromBytes
  , tallText
    -- * Ids
  , sliderId
  , sliderOf
  , groupId
  , idClose, idTabBody, idTabFace, idResetGroup, idUndo, idRedo, idUndoAll, idSave, idBefore, idFemale, idMale
  , idSaveNew, idSaveWorn, idSaveGo, idSaveCancel, idName, idLater, idDrop, idLeaveSave, idEndOk
  , idShowKept, idForgetKept, idForgetWaiting
  ) where

import qualified Data.IntMap.Strict as IM
import Data.List (elemIndex, intersperse, partition, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word8)
import Numeric (showFFloat)

import Viewer.Avatar.Live (CameraAsk(..))
import Viewer.Avatar.RootLift (bodyMeasures)
import Viewer.Avatar.SaveShape
import Viewer.Avatar.ShapeEdit
import Viewer.Avatar.ShapeTable
import Viewer.Avatar.UnsavedShape (Unsaved(..), fitsShape, mostUnsaved, tidy, unsavedOf)
import Viewer.GUI.Components
import Viewer.GUI.PanelSpec (panelWindowCommand, panelWindowWithTitle)
import Viewer.Inventory (InventoryItem(..))
import Viewer.UITypes
import Viewer.VisualParamData (VisualParamDef(..), wireVisualParams)
import Viewer.VisualParams (AvatarDistortions(..), decodeVisualParams)

-- ---------------------------------------------------------------------------
-- The state
-- ---------------------------------------------------------------------------

data Tab = BodyTab | FaceTab
  deriving (Eq, Show)

data Page
  = Sliders
  | SavePage     -- ^ How to save, the progress of a save, and its end.
  | LeavePage    -- ^ The window was closed with unsaved changes.
  deriving (Eq, Show)

-- | The shape item we wear, as the server's inventory has it.
data Worn
  = WornUnknown             -- ^ Not asked yet.
  | WornAsked               -- ^ The answer is under way.
  | WornIs !InventoryItem
  | WornTwo                 -- ^ The outfit lists more than one.
  | WornUnread              -- ^ The server gave no shape.

-- | Unsaved changes that are not on the sliders.
data Kept
  = AskFirst !Unsaved       -- ^ From an earlier login, out of the file. The person is asked before they go on.
  | CameOff !ShapeEdit      -- ^ They came off in this session and go back on by themselves, with their undo list.

data Win = Win
  { wEdit  :: !(Maybe ShapeEdit)   -- ^ Nothing = the server has not told our shape yet.
  , wBytes :: ![Word8]             -- ^ The slider bytes of its newest message.
  , wTall  :: !Float               -- ^ How tall the shape on the sliders is, in metres ('measured').
  , wTallSaved :: !Float           -- ^ How tall the saved one is.
  , wTab   :: !Tab
  , wBody  :: !ShapeGroup          -- ^ The open group of the tab Body.
  , wFace  :: !ShapeGroup          -- ^ The open group of the tab Face.
  , wPage  :: !Page
  , wAsNew :: !Bool                -- ^ Save as a new shape. False = change the worn one.
  , wWorn  :: !Worn
  , wSave  :: !SaveView            -- ^ The save under way, or the end nobody has read yet.
  , wSent  :: !(Maybe Weights)
    -- ^ The changes that save took along; an empty set = not known. Nothing = another shape was put on since it began.
  , wSentOn :: !Weights            -- ^ The saved numbers when that save began.
  , wCanSave :: !Bool              -- ^ This build and this login can save.
  , wKept  :: ![Kept]              -- ^ Newest first.
  , wKeeps :: !Bool                -- ^ Unsaved changes get into the file on this computer.
  , wLeaving :: !Bool              -- ^ The person has answered the question of 'LeavePage': the next close asks nothing.
  }

newWin :: Win
newWin = Win
  { wEdit = Nothing, wBytes = [], wTall = 0, wTallSaved = 0, wTab = BodyTab, wBody = WholeBody, wFace = HeadG, wPage = Sliders, wAsNew = True
  , wWorn = WornUnknown, wSave = SaveIdle, wSent = Just IM.empty, wSentOn = IM.empty, wCanSave = False
  , wKept = [], wKeeps = False, wLeaving = False }

-- | What the window wants done outside.
data Act
  = CloseWindow
  | KeepOpen                 -- ^ It was closed, but there is a question first.
  | LookAtWorn               -- ^ Read which shape item we wear.
  | NameBox !Text            -- ^ Put this into the name field.
  | StartSave !SaveJob !Weights   -- ^ With the saved numbers its changes were made on.
  | ForgetEnd                -- ^ The person has read how the save ended.
  | Camera !CameraAsk
  deriving (Eq, Show)

changesOf :: Win -> Int
changesOf = maybe 0 changeCount . wEdit

-- | Why the sliders of the worn shape can't be moved, or Nothing.
lockedBy :: Win -> Maybe Text
lockedBy w = case wWorn w of
  WornIs it | isJust (notAllowed SaveInWorn it) ->
    Just ("You can't change \"" <> T.pack (iiName it) <> "\": its creator does not allow it. Put on another shape first.")
  _ -> Nothing

-- | Sliders that only change a morph of Linden's own head (avatar_lad.xml). OpenGirl moves bones and volumes and draws no
-- morphs, so nothing on our avatar moves with these. They keep their place in the window, greyed. Ear Angle (15) is one of
-- them, because its bones are in that file as a placeholder full of zeros.
cantShow :: [Int]
cantShow = [518, 664, 12, 5, 13, 15, 22]

-- | Can this slider be moved?
canMove :: Win -> Int -> Bool
canMove w pid = isNothing (lockedBy w) && pid `notElem` cantShow

-- | Why the save can't go into the worn shape, as a sentence, or Nothing. Only a shape the window can name is changed.
whyNotWorn :: Win -> Maybe Text
whyNotWorn w = case wWorn w of
  WornIs it   -> impossible . T.pack <$> notAllowed SaveInWorn it
  WornTwo     -> Just (impossible "your outfit lists more than one shape. Wear the one you want to keep")
  WornUnread  -> Just (impossible "we couldn't find out which shape you are wearing")
  _           -> Just "One moment: we are looking up which shape you are wearing."

impossible :: Text -> Text
impossible s = "Not possible: " <> s <> "."

openGroup :: Win -> ShapeGroup
openGroup w = if wTab w == BodyTab then wBody w else wFace w

saving :: Win -> Bool
saving w = case wSave w of
  SaveRunning _ -> True
  _             -> False

-- ---------------------------------------------------------------------------
-- Unsaved changes that are not on the sliders
-- ---------------------------------------------------------------------------

unsavedIn :: Kept -> Unsaved
unsavedIn k = case k of
  AskFirst u -> u
  CameOff e  -> unsavedOf e

-- | Those the page asks about, because it is the shape they were made on that is on the sliders, and those that wait for
-- their shape. A shape we may not change gets none.
splitKept :: Win -> ([Kept], [Kept])
splitKept w = partition asksNow (wKept w)
  where
    asksNow k = case k of
      AskFirst u -> isNothing (lockedBy w) && fitsShape u (wBytes w)
      CameOff _  -> False

-- | What the file on this computer should hold: the changes on the sliders, then the others, newest first. A change made
-- while the page still asks about older ones of the same shape goes into one entry with them, so none is lost.
wantedFile :: Win -> [Unsaved]
wantedFile w = tidy ([ unsavedOf (onSliders e) | Just e <- [wEdit w] ] ++ map (unsavedIn . apart) (wKept w))
  where
    -- In its last step a save only waits for the picture: the shape has the numbers. OpenGirl may be closed right then.
    (onSliders, apart) = case wSent w of
      Just sent | wSave w == SaveRunning StepShow -> (markSavedBy sent sent, goAlong w (IM.union sent (wSentOn w)))
      _                                           -> (id, id)

-- | The worn shape has these numbers now, by a save into it. What is kept for that very shape goes along: its old numbers
-- are in no shape any more, and the changes would wait for ever.
goAlong :: Win -> Weights -> Kept -> Kept
goAlong w numbers k
  | wAsNew w  = k
  | otherwise = case k of
      AskFirst u | sameNumbers (unBase u) (wSentOn w) ->
        AskFirst u { unBase = base, unChanges = IM.filterWithKey (\pid x -> not (sameNumbers (IM.singleton pid x) base)) (unChanges u) }
      CameOff e | sameNumbers (savedWeights e) (wSentOn w) -> CameOff (markSaved numbers e)
      _ -> k
  where base = unBase (unsavedOf (openEdit numbers))

-- | The list out of the file. It comes once, a moment after the login.
noteKept :: [Unsaved] -> Win -> Win
noteKept us w = w { wKept = wKept w ++ map AskFirst us }

-- | The changes leave the sliders and wait for their shape. A page that was about them is over, and so is a drag: its end
-- goes to the numbers that come now.
comeOff :: ShapeEdit -> Win -> Win
comeOff e w
  | changeCount e == 0 = w
  | otherwise = w
      { wKept = take mostUnsaved (CameOff (letGo e) : wKept w)
      , wPage = if wPage w == SavePage && wSave w /= SaveIdle then SavePage else Sliders }

-- | After another shape was put on, or when we have learned which one it is: what came off this shape goes back on. A
-- shape we may not change keeps no changes on it, because they could never be saved.
settle :: Win -> Win
settle w = case wEdit w of
  Just e
    | isJust (lockedBy w) ->
        if changeCount e > 0 && not (saving w) then comeOff e w { wEdit = Just (openEdit (savedWeights e)) } else w
    | changeCount e == 0, (before, CameOff old : after) <- break fits (wKept w) ->
        w { wEdit = Just (setHoldBefore False old), wKept = before ++ after }
  _ -> w
  where
    fits k = case k of
      CameOff old -> shownByServer (savedWeights old) (wBytes w)
      AskFirst _  -> False

-- ---------------------------------------------------------------------------
-- Ids: 50000-59999 belong to this window (Viewer.GUI.WidgetIds)
-- ---------------------------------------------------------------------------

-- | A slider has three ids: +0 while it moves, +1 when it is let go or a number was typed, +2 its reset arrow.
sliderId :: Int -> Word32
sliderId pid = 50000 + 3 * maybe 9999 fromIntegral (elemIndex pid sliderPids)

sliderOf :: Word32 -> Maybe (Int, Int)
sliderOf i
  | i < 50000 || i >= 50000 + 3 * fromIntegral (length sliderPids) = Nothing
  | otherwise = let (k, part) = (fromIntegral i - 50000) `divMod` 3 in Just (sliderPids !! k, part)

sliderPids :: [Int]
sliderPids = map spId shapeParams

groupId :: ShapeGroup -> Word32
groupId g = 59910 + fromIntegral (fromEnum g)

idClose, idTabBody, idTabFace, idResetGroup, idUndo, idRedo, idUndoAll, idSave, idBefore, idFemale, idMale :: Word32
idClose = 2040        -- the window's own X (Viewer.GUI.PanelSpec)
idTabBody = 59901
idTabFace = 59902
idResetGroup = 59930
idUndo = 59931
idRedo = 59932
idUndoAll = 59933
idSave = 59934
idBefore = 59935
idFemale = 59936
idMale = 59937

idSaveNew, idSaveWorn, idSaveGo, idSaveCancel, idName, idLater, idDrop, idLeaveSave, idEndOk :: Word32
idSaveNew = 59940
idSaveWorn = 59941
idSaveGo = 59942
idSaveCancel = 59943
idName = 59944
idLater = 59950
idDrop = 59951
idLeaveSave = 59952
idEndOk = 59953

idShowKept, idForgetKept, idForgetWaiting :: Word32
idShowKept = 59960
idForgetKept = 59961
idForgetWaiting = 59962

-- ---------------------------------------------------------------------------
-- What the person does
-- ---------------------------------------------------------------------------

-- | One event at a time in seconds. The text is what the name field holds.
onEvent :: Double -> Text -> UIEvent -> Win -> (Win, [Act])
onEvent now typed ev w = case ev of
  SliderChanged i v
    | i == idBefore -> (w { wEdit = setHoldBefore (v > 0.5) <$> wEdit w }, [])
    | Just (pid, part) <- sliderOf i, part < 2, not (isNaN v), not (isInfinite v), canMove w pid ->
        edit ((if part == 1 then letGo else id) . setPercent now pid (round (max 0 (min 100 v))))
  ButtonClicked i
    | Just (pid, 2) <- sliderOf i, canMove w pid -> edit (resetIds [pid])
    | i == idTabBody    -> (w { wTab = BodyTab }, [Camera CamBody])
    | i == idTabFace    -> (w { wTab = FaceTab }, [Camera CamFace])
    | Just g <- listToMaybe [ g | g <- [minBound .. maxBound], groupId g == i ] ->
        (if g `elem` bodyGroups then w { wTab = BodyTab, wBody = g } else w { wTab = FaceTab, wFace = g }, [])
    | i == idResetGroup -> edit (resetIds (map spId (groupParams (openGroup w))))
    | i == idUndo       -> edit undo
    | i == idRedo       -> edit redo
    | i == idUndoAll    -> edit resetAll
    | i == idFemale, isNothing (lockedBy w) -> edit (letGo . setPercent now maleParamId 0)
    | i == idMale, isNothing (lockedBy w)   -> edit (letGo . setPercent now maleParamId 100)
    | i == idSave || i == idLeaveSave, saving w -> (w { wPage = SavePage }, [])
    -- The form begins clean: the end of the last save counts as read, also when it was left without OK.
    | i == idSave || i == idLeaveSave ->
        (w { wPage = SavePage, wAsNew = True, wSave = SaveIdle }, [ForgetEnd, LookAtWorn, NameBox (newName (wWorn w))])
    | i == idSaveNew    -> (w { wAsNew = True }, [])
    | i == idSaveWorn   -> (w { wAsNew = False }, [])
    | i == idSaveCancel -> (w { wPage = Sliders }, [])
    | i == idSaveGo, not (saving w), wCanSave w, Just e <- wEdit w, changeCount e > 0
    , wAsNew w || isNothing (whyNotWorn w) ->
        (w { wSent = Just (changedWeights e), wSentOn = savedWeights e }, [StartSave SaveJob
              { jobKind    = if wAsNew w then SaveAsNew (T.unpack typed) else SaveInWorn
              , jobShape   = case wWorn w of { WornIs it -> Just (iiItemId it); _ -> Nothing }
              , jobNumbers = withDriven (changedWeights e) } (savedWeights e)])
    | i == idEndOk      -> (w { wPage = Sliders, wSave = SaveIdle }, [ForgetEnd])
    | i == idShowKept, (asked@(_ : _), others) <- splitKept w ->
        let (w', acts) = edit (putOn (IM.unions (map (unChanges . unsavedIn) asked))) in (w' { wKept = others }, acts)
    | i == idForgetKept    -> (w { wKept = snd (splitKept w) }, [])
    | i == idForgetWaiting -> (w { wKept = fst (splitKept w) }, [])
    | i == idLater      -> (w { wPage = Sliders, wLeaving = True }, [CloseWindow])
    | i == idDrop       -> let (w', acts) = edit resetAll in (w' { wPage = Sliders, wLeaving = True }, acts ++ [CloseWindow])
    | i == idClose, mustAsk w -> (w { wPage = LeavePage }, [KeepOpen])
    | i == idClose, wPage w == LeavePage -> (w { wPage = Sliders, wLeaving = True }, [])
  _ -> (w, [])
  where
    -- The look at before ends with the next change: a slider moved in the dark would be a riddle.
    edit f = case wEdit w of
      Nothing -> (w, [])
      Just e  -> let e' = f e in (w { wEdit = Just (if holdingBefore e && holdingBefore e' then setHoldBefore False e' else e') }, [])

newName :: Worn -> Text
newName (WornIs it) = T.take 50 (T.pack (iiName it)) <> " (changed)"
newName _           = "My shape"

-- | Is there a question before the window may close? Not while a save runs: that one goes on without the window.
mustAsk :: Win -> Bool
mustAsk w = changesOf w > 0 && not (saving w) && not (wLeaving w) && wPage w /= LeavePage

-- | The window is not open any more, whoever closed it: the X, the menu, the list of panels, a key, a dock layout. It
-- asks, or it lets go and gives the camera back. A close while the question is up is an answer, too: the changes are
-- kept, and the next opening shows the sliders. A slider that was held loses its row, so nobody will tell its end; the
-- same with "Hold to see before": the avatar goes back to the changed shape.
windowClosed :: Win -> (Win, [Act])
windowClosed held
  | mustAsk w = (w { wPage = LeavePage }, [KeepOpen])
  | otherwise = (w { wPage = if wPage w == LeavePage then Sliders else wPage w, wLeaving = False }, [Camera CamBack])
  where w = held { wEdit = setHoldBefore False . letGo <$> wEdit held }

-- ---------------------------------------------------------------------------
-- What the server says
-- ---------------------------------------------------------------------------

-- | The weights in the slider bytes of an AvatarAppearance, which come in the order of the parameter ids.
weightsFromBytes :: [Word8] -> Weights
weightsFromBytes bytes = IM.fromList
  [ (pid, fromWireByte p b) | (pid, b) <- zip (sort (map vpId wireVisualParams)) bytes, Just p <- [shapeParam pid] ]

-- | A new AvatarAppearance of our own.
--
-- * One that says what we already know (after a teleport, after new clothes, after our own save) changes nothing; the
--   exact numbers stay instead of its 255 steps.
-- * One that shows what the sliders say, or our own save, puts its numbers under them: what it shows is no change any more.
-- * Any other one is another shape. The changes were made on the old one, so they come off and wait for it, and the undo
--   list starts anew: its steps are about the old one, too.
--
-- A message with one number or none is no shape. Now and then such a one comes right before the real one; Linden's
-- viewer skips it, too (llvoavatar.cpp, applyParsedAppearanceMessage, commit 7cf7086a).
fromServer :: [Word8] -> Win -> Win
fromServer bytes w
  | null (drop 1 bytes) = w
  | otherwise = measured $ case wEdit w of
      Nothing -> w { wEdit = Just (openEdit held), wBytes = bytes }
      Just e
        | shownByServer (savedWeights e) bytes -> w { wBytes = bytes }
        | ours e    -> heard { wEdit = Just (rebaseOnBy (underWay w) held e) }
        | otherwise -> settle (comeOff e heard) { wEdit = Just (openEdit held), wSent = Nothing }
  where
    held  = weightsFromBytes bytes
    heard = w { wBytes = bytes, wWorn = WornUnknown }
    -- Our own save shows what the sliders say now, or what it took along when it began.
    ours e = shownByServer (nowWeights e) bytes || (saving w && maybe False (`shownByServer` bytes) (wSent w))

-- | The changes that a running save took along.
underWay :: Win -> Weights
underWay w = case wSent w of
  Just sent | saving w -> sent
  _                    -> IM.empty

-- | Where the save stands. When a shape holds the numbers at its end, they are the saved ones from now on. If another
-- shape was put on while it ran, they are not on the sliders but among the kept changes, and those are done.
noteSave :: SaveView -> Win -> Win
noteSave v w
  | v == wSave w = w
  | SaveEnded end <- v, Just s <- endShape end =
      let ended   = w { wSave = v, wPage = SavePage, wWorn = WornUnknown, wKept = map (goAlong w (ssNumbers s)) (wKept w) }
          stillOn = isJust (wSent w) || maybe False ((`sameNumbers` ssNumbers s) . nowWeights) (wEdit w)
          isSaved k = case k of
            CameOff e  -> sameNumbers (nowWeights e) (ssNumbers s)
            AskFirst _ -> False
      in if stillOn then ended { wEdit = markSavedBy (underWay w) (ssNumbers s) <$> wEdit w }
                    else ended { wKept = filter (not . isSaved) (wKept ended) }
  | SaveEnded _ <- v = w { wSave = v, wPage = SavePage }
  | otherwise = w { wSave = v }

-- | The words of a notice, when a save has just ended and the window is closed: nobody sees the page that says how. To be
-- asked before 'noteSave'.
endUnseen :: Bool -> SaveView -> Win -> Maybe Text
endUnseen open v w = case v of
  SaveEnded end | not open, v /= wSave w -> Just (T.pack (endText end))
  _                                      -> Nothing

-- | The person quits. Does the program go on for the save, so many seconds later? Only while it writes: cut off there, it
-- would leave a copy with the old numbers under the new name, or new numbers that nobody was told about. In its last step
-- the shape has the numbers.
quitWaits :: SaveView -> Double -> Bool
quitWaits v waited = case v of
  SaveRunning s -> s /= StepShow && waited < quitWaitSecs
  _             -> False

quitWaitSecs :: Double
quitWaitSecs = 35

noteWorn :: Worn -> Win -> Win
noteWorn worn w = case worn of
  WornIs _ -> settle w { wWorn = worn }
  _        -> w { wWorn = worn }

-- | Both heights worked out anew. Each takes a whole decode of a shape, so nobody does it while a page is drawn: it comes
-- with the server's bytes, and Viewer.GUI.AvatarEditor does it whenever the numbers have changed.
measured :: Win -> Win
measured w = case wEdit w of
  Nothing -> w
  Just e  -> w { wTall = tallWith (setHoldBefore False e), wTallSaved = tallWith (setHoldBefore True e) }
  where tallWith e = bodySize (decodeVisualParams (previewBytes e (wBytes w)))

-- ---------------------------------------------------------------------------
-- The picture
-- ---------------------------------------------------------------------------

-- | The whole window at a scale. The question at closing is a window of its own, with the same X: it is as tall as what
-- it says, and the big one keeps the size and the place it was given.
view :: Float -> Win -> [UICmd]
view scale w = sharedWindow scale frame $ case (wEdit w, wPage w) of
  (Nothing, _)        -> componentText False "Your shape is loading."
  (Just e, Sliders)   -> slidersPage scale w e
  (Just e, SavePage)  -> savePage w e
  (Just _, LeavePage) -> leavePage w
  where frame | wPage w == LeavePage = panelWindowWithTitle "AvatarEditor" "My avatar##question"
              | otherwise            = panelWindowCommand "AvatarEditor"

-- | The first place and size: left of the avatar, which stands in the middle of the screen. The height of the question
-- is that of its words and buttons.
windowPlace :: Float -> Win -> [UICmd]
windowPlace scale w
  | wPage w == LeavePage = [SetWindowPos 60 90, SetWindowSizeAlways (484 * scale) 0]
  | otherwise = [SetWindowPos 60 90, SetWindowSize (484 * scale) (780 * scale), SetWindowMinSize (360 * scale) (420 * scale)]

spaced :: [UICmd] -> [UICmd]
spaced = intersperse SameLine

slidersPage :: Float -> Win -> ShapeEdit -> [UICmd]
slidersPage scale w e =
  keptLines w
  ++ countedTabs [(idTabBody, "Body", Nothing, wTab w == BodyTab), (idTabFace, "Face", Nothing, wTab w == FaceTab)]
  ++ spaced [ actionButton (groupId g) (groupTitle g) (if g == open then primary else secondary) 0 30 | g <- groups ]
  -- The line is as high as its button also without it: the sliders must not jump when the first one moves.
  ++ [ Kit KitText 0 (groupTitle open) 1 24 0 ]
  ++ (if any (\p -> isChanged (spId p) e) rows then [SameLine, actionButton idResetGroup "Reset these" link 0 24] else [])
  ++ maybe [] (componentText False) (lockedBy w)
  ++ [ BeginChild "##avatar_rows" 0 (negate (144 * scale)) False ]
  ++ (if open == WholeBody then tall ++ sexRow else [])
  ++ map (\p -> shapeSliderRow (not (canMove w (spId p))) e p) rows
  ++ cantShowLine rows
  ++ [ EndChild, Separator, Kit KitText 0 (countText n) 1 0 0 ]
  ++ spaced
       [ offOr (canUndo e) idUndo "Undo" secondary 72 32
       , offOr (canRedo e) idRedo "Redo" secondary 72 32
       , holdButton e ]
  ++ spaced
       [ offOr (n > 0) idUndoAll "Undo all" secondary 132 44
       , offOr (n > 0 && isNothing (lockedBy w)) idSave (if saving w then "Saving\8230" else "Save\8230") primary (-1) 44 ]
  where
    open   = openGroup w
    groups = if wTab w == BodyTab then bodyGroups else faceGroups
    male   = percentOf maleParamId e >= 50
    rows   = [ p | p <- groupParams open, spId p /= maleParamId, spSex p == SexBoth || (spSex p == SexMale) == male ]
    n      = changeCount e
    tall   = [ Kit KitText 0 (tallText (wTall w) (wTallSaved w)) 0 0 0 ]
    sexRow = spaced
      [ Kit KitText 0 "Made for" 1 30 0
      , actionButton idFemale "Female" (if male then secondary else primary) 0 30
      , actionButton idMale "Male" (if male then primary else secondary) 0 30 ]

-- | The lines about unsaved changes that are not on the sliders: a question, and what waits for another shape.
keptLines :: Win -> [UICmd]
keptLines w = (if n > 0 then question else []) ++ (if m > 0 then waiting else []) ++ [ Separator | n + m > 0 ]
  where
    (asked, others) = splitKept w
    (n, _)          = amount asked
    (m, shapes)     = amount others
    amount ks = let us = tidy (map unsavedIn ks) in (sum (map (IM.size . unChanges) us), length us)
    question =
      componentText False (changesText n <> " from last time " <> isOrAre n <> " not saved yet.")
      ++ spaced [ actionButton idShowKept ("Show " <> them n) primary 132 32
                , actionButton idForgetKept ("Forget " <> them n) secondary 132 32 ]
    waiting = componentText False waits ++ [ actionButton idForgetWaiting ("Forget " <> them m) link 0 24 ]
    waits
      | m == 1      = "1 change waits for the shape you wore before. It comes back when you wear it again."
      | shapes == 1 = changesText m <> " wait for the shape you wore before. They come back when you wear it again."
      | otherwise   = changesText m <> " wait for shapes you wore before. They come back when you wear them again."

changesText, isOrAre, them :: Int -> Text
changesText n = if n == 1 then "1 change" else T.pack (show n) <> " changes"
isOrAre n = if n == 1 then "is" else "are"
them n = if n == 1 then "it" else "them"

-- | A button, or the same button greyed.
offOr :: Bool -> Word32 -> Text -> Float -> Float -> Float -> UICmd
offOr True i t kind width h = actionButton i t kind width h
offOr False _ t _ width h   = disabledButton t width h

-- | Shows our avatar as it was, for as long as it is held. The engine compares what we believe (1 = held) with the
-- mouse and sends 'SliderChanged' idBefore when that is no longer true.
holdButton :: ShapeEdit -> UICmd
holdButton e
  | changeCount e > 0 = Kit KitShapeSlider idBefore "Hold to see before" (if holdingBefore e then 1 else 0) (-1) 4
  | otherwise         = disabledButton "Hold to see before" (-1) 32

countText :: Int -> Text
countText 0 = "No changes"
countText 1 = "1 change, only you see it until you save"
countText n = T.pack (show n) <> " changes, only you see them until you save"

-- | How tall the shape is and was, in metres, with the number other viewers show (Linden's body size). It speaks of the
-- shape and not of you: meshes with joints of their own can make you taller or shorter than your shape says.
tallText :: Float -> Float -> Text
tallText nowM savedM
  | shown nowM == shown savedM = "Your shape is " <> shown nowM <> " tall (" <> feet nowM <> ")."
  | otherwise = "Your shape is " <> shown nowM <> " tall (" <> feet nowM <> "), it was " <> shown savedM <> "."
  where
    shown m = T.pack (showFFloat (Just 2) m " m")
    feet m = let inches = round (m / 0.0254) :: Int in T.pack (show (inches `div` 12) ++ " ft " ++ show (inches `mod` 12) ++ " in")

-- | The line under sliders that are greyed because OpenGirl can't show them.
cantShowLine :: [ShapeParam] -> [UICmd]
cantShowLine rows = case reverse (sort [ spLabel p | p <- rows, spId p `elem` cantShow ]) of
  []           -> []
  [one]        -> line one
  final : rest -> line (T.intercalate ", " (reverse rest) <> " and " <> final)
  where line names = componentText False ("OpenGirl can't show " <> names <> " on you yet.")

-- | One slider. The engine draws the whole row and sends the three ids of 'sliderId' (engine/ui_shape_slider.h).
shapeSliderRow :: Bool -> ShapeEdit -> ShapeParam -> UICmd
shapeSliderRow locked e p =
  Kit KitShapeSlider (sliderId pid) (T.intercalate "\US" [spLabel p, spLow p, spHigh p])
      (fromIntegral (percentOf pid e)) (fromIntegral (savedPercentOf pid e))
      (if locked then 2 else if isChanged pid e then 1 else 0)
  where pid = spId p

savePage :: Win -> ShapeEdit -> [UICmd]
savePage w e = case wSave w of
  SaveRunning s  -> componentText True "Save your shape" ++ componentText False (T.pack (stepText s) <> "\8230")
                    ++ componentText False "You can close this window, but keep OpenGirl running until it says Saved."
  SaveEnded end  -> componentText True (endTitle (endResult end)) ++ componentText False (T.pack (endText end))
                    ++ [ actionButton idEndOk "OK" primary (-1) 44 ]
  SaveIdle
    | not (wCanSave w) -> componentText True "Save your shape" ++ componentText False "Saving is not possible right now."
                          ++ [ actionButton idSaveCancel "Back" secondary (-1) 44 ]
    | otherwise ->
        componentText True "Save your shape"
        ++ [ actionButton idSaveNew "Save as a new shape" (if asNew then primary else secondary) (-1) 36 ]
        -- A plain InputText is emptied by the engine when Enter is pressed: the name would be gone. The width is cut to fit.
        ++ (if asNew then [ InputTextPersist idName "##shapename" 4000 ] else [])
        ++ componentText False "Makes one new item next to your old shape and puts it on. The old one stays as it is."
        ++ maybe [] (componentText False) noNew
        ++ [ actionButton idSaveWorn ("Change the shape I wear" <> wornName) (if asNew then secondary else primary) (-1) 36 ]
        ++ componentText False "OpenGirl first keeps its old numbers in a file on this computer and tells you where."
        ++ maybe [] (componentText False) noWorn
        ++ [ Separator ]
        ++ spaced [ actionButton idSaveCancel "Cancel" secondary 132 44
                  , offOr (changeCount e > 0 && isNothing (if asNew then noNew else noWorn)) idSaveGo
                      (if asNew then "Save as a new shape" else "Change the shape I wear") primary (-1) 44 ]
  where
    asNew = wAsNew w
    item = case wWorn w of { WornIs it -> Just it; _ -> Nothing }
    wornName = maybe "" (\it -> ": " <> T.pack (iiName it)) item
    noNew  = impossible . T.pack <$> (item >>= notAllowed (SaveAsNew ""))
    noWorn = whyNotWorn w

endTitle :: SaveResult -> Text
endTitle r = case r of
  SavedAndShown -> "Saved"
  SavedNotShown -> "Saved"
  SavedNotWorn  -> "Saved, but not worn"
  NotSaved      -> "Not saved"
  NotSure       -> "We are not sure"

leavePage :: Win -> [UICmd]
leavePage w =
  componentText True (changesText n <> " " <> isOrAre n <> " not saved")
  ++ componentText False ("Only you see " <> them n <> ".")
  ++ componentText False kept
  ++ [ actionButton idLeaveSave "Save\8230" primary (-1) 44
     , actionButton idLater ("Keep " <> them n <> (if wKeeps w then " for later" else " until I log out")) secondary (-1) 44
     , actionButton idDrop "Undo all and close" secondary (-1) 44
     -- The window ends with its last row and the shared style leaves 2 px under it: an empty line is the lower margin.
     , Kit KitText 0 "" 1 0 0 ]
  where
    n = changesOf w
    kept
      | wKeeps w && n == 1 = "It is kept on this computer until you save or undo it."
      | wKeeps w           = "They are kept on this computer until you save or undo them."
      | n == 1             = "It could not be kept on this computer: it is gone when you log out."
      | otherwise          = "They could not be kept on this computer: they are gone when you log out."

-- | The shape our avatar is drawn with until the save: the numbers of the window, given the server's bytes and the shape
-- drawn now. The server keeps the middle of our body where it is, so a taller preview would sink into the ground by half
-- of what it grew; the hover slider takes that back, and only for a standing avatar. The other hover value is no slider
-- and stays the server's.
previewShape :: [Word8] -> [Word8] -> AvatarDistortions -> AvatarDistortions
previewShape bytes server drawn = new
  { adHoverSlider     = adHoverSlider new + 0.5 * (bodySize new - bodySize (decodeVisualParams server))
  , adAppearanceHover = adAppearanceHover drawn }
  where new = decodeVisualParams bytes

-- | How tall a shape is, in metres, without what its worn meshes bring.
bodySize :: AvatarDistortions -> Float
bodySize shape = fst (bodyMeasures shape Map.empty)
