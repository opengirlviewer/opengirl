{-# LANGUAGE OverloadedStrings #-}
-- | avatar-window-selftest (lane-AVATAR, 2026-12-22): Viewer.GUI.AvatarWindow, the window "My avatar", played through
-- without a screen: clicks in, commands and wishes out. No grid, no GPU. Exit 0 = every case PASS.
--
-- Every case is a question to an implementation ('Impl'). The window must answer yes, and for each case there is at
-- least one planted fault ("NEG") that the same question must reject.
module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word8)
import System.Exit (exitFailure, exitSuccess)

import LLCommon.UUID (LLUUID(..), nullUUID)
import Viewer.Avatar.CameraLook
import Viewer.Avatar.Live (CameraAsk(..))
import Viewer.Avatar.RootLift (RootLift(..), bodyMeasures, shapeRootLift)
import Viewer.Avatar.SaveShape
import Viewer.Avatar.ShapeEdit
import Viewer.Avatar.ShapeTable
import Viewer.Avatar.UnsavedShape (Unsaved(..), fitsShape, unsavedOf)
import Viewer.GUI.AvatarWindow
import Viewer.GUI.PanelSpec (panelWindowCommand, panelWindowWithTitle)
import Viewer.Inventory (InventoryItem(..))
import Viewer.UITypes
import Viewer.VisualParamData (VisualParamDef(..), wireVisualParams)
import Viewer.VisualParams (AvatarDistortions(..), decodeVisualParams)

-- ---------------------------------------------------------------------------
-- What is asked
-- ---------------------------------------------------------------------------

data Impl = Impl
  { iEvent   :: Double -> Text -> UIEvent -> Win -> (Win, [Act])
  , iServer  :: [Word8] -> Win -> Win
  , iSave    :: SaveView -> Win -> Win
  , iView    :: Float -> Win -> [UICmd]
  , iPreview :: [Word8] -> [Word8] -> AvatarDistortions -> AvatarDistortions
  , iClosed  :: Win -> (Win, [Act])
  , iWorn    :: Worn -> Win -> Win
  , iKept    :: [Unsaved] -> Win -> Win
  , iWanted  :: Win -> [Unsaved]
  , iMeasure :: Win -> Win       -- ^ What Viewer.GUI.AvatarEditor does between a change and the next picture.
  , iPlace   :: Float -> Win -> [UICmd]
  , iUnseen  :: Bool -> SaveView -> Win -> Maybe Text
  , iQuits   :: SaveView -> Double -> Bool
  }

real :: Impl
real = Impl onEvent fromServer noteSave view previewShape windowClosed noteWorn noteKept wantedFile measured windowPlace endUnseen quitWaits

data Case = Case String (Impl -> Bool) [(String, Impl)]

-- ---------------------------------------------------------------------------
-- A person at the window
-- ---------------------------------------------------------------------------

height, noseSize, jawShape :: Int
height = 33
noseSize = 2
jawShape = 17

wireIds :: [Int]
wireIds = sort (map vpId wireVisualParams)

-- | The bytes of an avatar whose sliders stand at Linden's defaults, with some at other numbers.
bytesWith :: [(Int, Int)] -> [Word8]
bytesWith special =
  [ maybe 0 (\p -> toWireByte p (maybe (spDef p) (fromPercent p) (lookup pid special))) (shapeParam pid) | pid <- wireIds ]

server :: [Word8]
server = bytesWith []

start :: Impl -> Win
start i = (iServer i server newWin) { wCanSave = True }

click :: Impl -> Word32 -> Win -> Win
click i k = fst . iEvent i 50 "" (ButtonClicked k)

wishes :: Impl -> Word32 -> Win -> [Act]
wishes i k = snd . iEvent i 50 "" (ButtonClicked k)

-- | A slider while it moves (part 0), or when it is let go or its number was typed (part 1).
slide :: Impl -> Word32 -> Double -> Int -> Float -> Win -> Win
slide i part now pid v = fst . iEvent i now "" (SliderChanged (sliderId pid + part) v)

-- | The button "Hold to see before": 1 = it went down, 0 = it is up again.
hold :: Impl -> Float -> Win -> Win
hold i v = fst . iEvent i 50 "" (SliderChanged idBefore v)

pct :: Int -> Win -> Int
pct pid = maybe (-1) (percentOf pid) . wEdit

changed :: Win -> [Int]
changed = maybe [] changedIds . wEdit

run :: [Win -> Win] -> Win -> Win
run steps w = foldl' (flip ($)) w steps

-- | Height in one drag over three places, then Nose Size.
twoChanges :: Impl -> Win
twoChanges i = run
  [ slide i 0 1.0 height 60, slide i 0 1.1 height 70, slide i 0 1.2 height 80, slide i 0 9 noseSize 12 ] (start i)

same :: Impl -> Win -> Win -> Bool
same i a b = iView i 1 a == iView i 1 b && changed a == changed b

-- ---------------------------------------------------------------------------
-- Two shapes, and changes that wait
-- ---------------------------------------------------------------------------

-- | The bytes of another shape than 'server'.
other :: [Word8]
other = bytesWith [(jawShape, 90), (height, 20)]

-- | Sliders both sexes have.
three, eight, twelve :: [Int]
three = [1, 10, 18]
eight = [height, noseSize, jawShape, 34, 36, 37, 682, 690]
twelve = eight ++ three ++ [14]

-- | Each of these sliders to 90, one step after the other.
slideAll :: Impl -> [Int] -> Win -> Win
slideAll i pids w = foldl' (\v (k, t) -> slide i 0 t k 90 v) w (zip pids [100, 110 ..])

-- | What a file from an earlier login says: these sliders at 90, on the shape in these bytes.
fileOf :: [Word8] -> [Int] -> Unsaved
fileOf bytes pids = Unsaved (weightsFromBytes bytes) (IM.fromList [ (k, fromPercent p 90) | k <- pids, Just p <- [shapeParam k] ])

-- | The changed sliders in the file, one list for each shape.
inFile :: Impl -> Win -> [[Int]]
inFile i = map (IM.keys . unChanges) . iWanted i

-- | Our avatar as it is drawn while the server shows these bytes.
drawnOn :: [Word8] -> Win -> [Word8]
drawnOn bytes = maybe [] (`previewBytes` bytes) . wEdit

-- | The save is asked for and has come to this step.
savingAt :: Impl -> SaveStep -> Win -> Win
savingAt i s = iSave i (SaveRunning s) . fst . iEvent i 60 "New me" (ButtonClicked idSaveGo) . iWorn i (WornIs anna) . click i idSave

-- | The same for a save into the worn shape.
savingInto :: Impl -> SaveStep -> Win -> Win
savingInto i s = iSave i (SaveRunning s) . click i idSaveGo . click i idSaveWorn . iWorn i (WornIs anna) . click i idSave

-- | Planted: the end of a save goes by the whole numbers on screen, so a slider at 76 whose text says 77 has moved.
byWholeNumbers :: SaveView -> Win -> Win
byWholeNumbers v w = case (v, wEdit w) of
  (SaveEnded _, Just e) ->
    withEdit (\e' -> putOn (IM.filterWithKey (\k _ -> percentOf k e /= savedPercentOf k e') (nowWeights e)) e') (noteSave v w)
  _ -> noteSave v w

-- | Planted: a change counts until the server shows the very same number, and a byte never does.
toTheLastDigit :: [Word8] -> Win -> Win
toTheLastDigit bytes w = maybe id (withEdit . putOn . changedWeights) (wEdit w) (fromServer bytes w)

-- | Planted: the rule of before, another shape gets the changes of the last one.
onTop :: [Word8] -> Win -> Win
onTop bytes w = case wEdit w of
  Just e | not (shownByServer (savedWeights e) bytes) -> w { wEdit = Just (rebaseOn (weightsFromBytes bytes) e), wBytes = bytes, wWorn = WornUnknown }
  _ -> fromServer bytes w

-- | Planted: everything new is another shape, our own save too.
alwaysOther :: [Word8] -> Win -> Win
alwaysOther bytes w = case wEdit w of
  Just e | not (shownByServer (savedWeights e) bytes) ->
    w { wEdit = Just (openEdit (weightsFromBytes bytes)), wBytes = bytes, wKept = CameOff e : wKept w }
  _ -> fromServer bytes w

-- ---------------------------------------------------------------------------
-- Items and saves
-- ---------------------------------------------------------------------------

u :: Word8 -> LLUUID
u n = LLUUID (B.pack (replicate 15 0 ++ [n]))

shapeItem :: String -> Word8 -> InventoryItem
shapeItem name k = InventoryItem
  { iiName = name, iiItemId = u k, iiAssetId = u (k + 100), iiParentId = u 11, iiType = 13, iiInvType = 18, iiFlags = 0
  , iiDesc = "", iiCreatorId = u 2, iiOwnerId = u 1, iiGroupId = nullUUID, iiCreatedAt = 1700000000
  , iiPermBase = 0x7FFFFFFF, iiPermOwner = 0x7FFFFFFF, iiPermGroup = 0, iiPermEvery = 0, iiPermNext = 0x00082000
  , iiSaleType = 0, iiSalePrice = 10, iiLastOwnerId = u 2 }

anna, locked :: InventoryItem
anna = shapeItem "Anna" 5
locked = (shapeItem "Shop body" 6) { iiPermOwner = 0x7FFFFFFF - 0x4000 }

ended :: SaveResult -> Maybe Weights -> SaveView
ended r numbers = SaveEnded (SaveEnd r "words" (SavedShape (u 5) "Anna (changed)" <$> numbers))

-- | What the numbers of a window are when it is saved now: every slider as it stands.
standing :: Win -> Weights
standing = maybe IM.empty nowWeights . wEdit

-- | Every page and state a person can see.
states :: Impl -> [(String, Win)]
states i =
  [ ("no shape yet", newWin)
  , ("untouched", w0)
  , ("two changes", w2)
  , ("before is shown", hold i 1 w2)
  , ("after an undo", click i idUndo w2)
  , ("face tab", click i idTabFace w2)
  , ("male", click i idMale w0)
  , ("locked", noteWorn (WornIs locked) w0)
  , ("the question", click i idClose w2)
  , ("save as new", s2)
  , ("save in the worn shape", click i idSaveWorn s2)
  , ("saving", iSave i (SaveRunning StepWrite) s2)
  , ("saved", iSave i (ended SavedAndShown (Just (standing s2))) s2)
  , ("not saved", iSave i (ended NotSaved Nothing) s2)
  , ("can't save", s2 { wCanSave = False })
  , ("changes from last time", iKept i [fileOf server twelve] w0)
  , ("changes that wait", iServer i other w2) ]
  ++ [ ("group " ++ show g, click i (groupId g) w2) | g <- [minBound .. maxBound] ]
  where w0 = start i
        w2 = twoChanges i
        s2 = noteWorn (WornIs anna) (click i idSave w2)

buttonsIn :: [UICmd] -> [Word32]
buttonsIn cmds = [ k | Kit op k _ _ _ _ <- cmds, op == KitButton || op == KitTab ]
  ++ [ k + 2 | Kit KitShapeSlider k _ _ _ 1 <- cmds ]      -- the arrow back to the saved number

-- | The sliders that can be moved.
slidersIn :: [UICmd] -> [Word32]
slidersIn cmds = [ k | Kit KitShapeSlider k _ _ _ kind <- cmds, kind < 2 ]

-- | All of them, the greyed ones, too.
rowsIn :: [UICmd] -> [Word32]
rowsIn cmds = [ k | Kit KitShapeSlider k _ _ _ kind <- cmds, kind < 4 ]

wordsIn :: [UICmd] -> Text
wordsIn cmds = T.unwords ([ t | Kit _ _ t _ _ _ <- cmds ] ++ [ t | UIText t <- cmds ])

-- | Only parts whose colours come from the theme.
themed :: UICmd -> Bool
themed c = case c of
  Kit {} -> True
  SameLine -> True
  Separator -> True
  BeginChild {} -> True
  EndChild -> True
  EndWindow -> True
  UIText _ -> True
  InputTextPersist {} -> True    -- not a plain InputText: Enter empties that one, and what was typed is lost
  _ -> c `elem` [panelWindowCommand "AvatarEditor", panelWindowWithTitle "AvatarEditor" "My avatar##question"]

-- ---------------------------------------------------------------------------
-- Planted faults
-- ---------------------------------------------------------------------------

-- | An event of one kind goes wrong.
badEvent :: (UIEvent -> Win -> (Win, [Act]) -> Maybe (Win, [Act])) -> Impl
badEvent f = real { iEvent = \now typed ev w -> let good = onEvent now typed ev w in maybe good id (f ev w good) }

onClick :: Word32 -> (Win -> (Win, [Act]) -> (Win, [Act])) -> Impl
onClick k f = badEvent (\ev w good -> case ev of { ButtonClicked j | j == k -> Just (f w good); _ -> Nothing })

withEdit :: (ShapeEdit -> ShapeEdit) -> Win -> Win
withEdit f w = w { wEdit = f <$> wEdit w }

-- ---------------------------------------------------------------------------
-- The cases
-- ---------------------------------------------------------------------------

cases :: [Case]
cases =
  [ Case "a drag moves the slider, and it is one step for Undo"
      (\i -> let w = twoChanges i
                 u1 = click i idUndo w
                 u2 = click i idUndo u1
             in pct height w == 80 && pct noseSize w == 12 && changesOf w == 2
                && changed u1 == [height] && pct height u1 == 80
                && changesOf u2 == 0 && same i u2 { wEdit = wEdit (start i) } (start i)
                && changed (click i idRedo (click i idRedo u2)) == changed w)
      [ ("every place of a drag is a step", badEvent (\_ _ (w', acts) -> Just (withEdit letGo w', acts))) ]
  , Case "a drag is one step however long it rests, the next one is another however quick; so is a typed number, and a click on the switch"
      (\i -> let first = run [slide i 0 1 height 60, slide i 0 50 height 70, slide i 1 50.1 height 70] (start i)
                 again = run [slide i 0 50.2 height 40, slide i 1 50.3 height 40] first
                 typed = slide i 1 50.4 height 90 again
                 -- The window is closed in the middle of a drag, so nobody tells its end; and then it goes on.
                 shut  = slide i 0 50.6 height 30 (click i idLater (fst (iClosed i (slide i 0 50.5 height 20 again))))
                 -- Another shape comes in the middle of a drag, so its end goes to that one; and later the first one is back.
                 swap  = slide i 0 1.5 height 40 (iServer i server (iServer i other (slide i 0 1 height 60 (start i))))
                 back pid = pct pid . click i idUndo
             in back height first == pct height (start i) && back height again == 70 && back height typed == 40 && back height shut == 20
                && back height swap == 60
                && back maleParamId (click i idFemale (click i idMale (start i))) == 100)
      [ ("letting go is a move like any other", real { iEvent = \now typed ev w ->
            let moves = case ev of { SliderChanged k v | Just (pid, 1) <- sliderOf k -> SliderChanged (sliderId pid) v; _ -> ev }
            in onEvent now typed moves w })
      , ("a rest ends a drag", real { iEvent = \now typed ev w -> onEvent (60 * now) typed ev w })
      , ("a closed window still holds the slider", real { iClosed = \w -> let (v, acts) = windowClosed w in (v { wEdit = wEdit w }, acts) })
      , ("changes that wait still hold the slider", real { iServer = \b w -> let v = fromServer b w in
            v { wKept = case wKept v of { CameOff _ : ks | Just e <- wEdit w -> CameOff e : ks; ks -> ks } } })
      , ("a click on the switch is a drag", onClick idMale (\w (_, acts) -> (withEdit (setPercent 50 maleParamId 100) w, acts))) ]
  , Case "Undo all takes every change back, and Undo brings them again"
      (\i -> let w = click i idUndoAll (twoChanges i)
             in changesOf w == 0 && changed (click i idUndo w) == [noseSize, height])
      [ ("Undo all forgets for good", onClick idUndoAll (\w _ -> (w { wEdit = wEdit (start real) }, []))) ]
  , Case "a reset arrow and \"Reset these\" touch only their own sliders"
      (\i -> let w = twoChanges i
             in changed (click i (sliderId height + 2) w) == [noseSize]
                && changed (click i idResetGroup (click i (groupId NoseG) w)) == [height]
                && changed (click i idResetGroup (click i (groupId WholeBody) w)) == [noseSize])
      [ ("Reset these resets everything", onClick idResetGroup (\w _ -> (withEdit resetAll w, []))) ]
  , Case "typed numbers: 250 is 100, -5 is 0, and what is no number changes nothing"
      (\i -> let w = start i
             in pct height (slide i 1 1 height 250 w) == 100 && pct height (slide i 1 1 height (-5) w) == 0
                && all (\v -> same i (slide i 1 1 height v w) w) [0 / 0, 1 / 0, -1 / 0])
      [ ("no number counts as 0", badEvent (\ev w _ -> case ev of
          SliderChanged k v | isNaN v -> Just (onEvent 1 "" (SliderChanged k 0) w)
          _ -> Nothing)) ]
  , Case "while the button is held the saved shape is shown; letting go or moving a slider brings yours back"
      (\i -> let w = twoChanges i
                 b = hold i 1 w
                 drawn = maybe [] (`previewBytes` server) . wEdit
             in drawn b == server && drawn w /= server && changesOf b == 2
                && drawn (hold i 1 b) == server && drawn (hold i 0 b) == drawn w && drawn (hold i 0 w) == drawn w
                && map (believed . iView i 1) [w, b] == [[(idBefore, 0)], [(idBefore, 1)]] && null (believed (iView i 1 (start i)))
                && drawn (slide i 0 70 jawShape 90 b) /= server
                && drawn (fst (iClosed i b)) == drawn w)      -- something closes the window while it is held
      [ ("a closed window still holds the button", real { iClosed = \w -> let (v, acts) = windowClosed w in
            (if maybe False holdingBefore (wEdit w) then withEdit (setHoldBefore True) v else v, acts) })
      , ("a slider moves in the dark", badEvent (\ev w (w', acts) -> case ev of
          SliderChanged k _ | k /= idBefore, maybe False holdingBefore (wEdit w) -> Just (withEdit (setHoldBefore True) w', acts)
          _ -> Nothing))
      , ("told twice that it is down, it goes up", badEvent (\ev w (w', acts) -> case ev of
          SliderChanged k 1 | k == idBefore, maybe False holdingBefore (wEdit w) -> Just (withEdit (setHoldBefore False) w', acts)
          _ -> Nothing)) ]
  , Case "the X asks when there are changes, and only then"
      (\i -> let w = twoChanges i
                 q = click i idClose w
             in wPage q == LeavePage && wishes i idClose w == [KeepOpen] && changesOf q == 2
                && wishes i idClose q == [] && wPage (click i idClose q) == Sliders && changesOf (click i idClose q) == 2
                && wishes i idClose (start i) == []
                && wishes i idClose (iSave i (SaveRunning StepSend) w) == [])
      [ ("the X never asks", onClick idClose (\w _ -> (w, [])))
      , ("the X drops the changes", onClick idClose (\w _ -> (withEdit resetAll w, [KeepOpen]))) ]
  , Case "keep them for later keeps them, undo all and close takes them back; both close"
      (\i -> let q = click i idClose (twoChanges i)
             in changesOf (click i idLater q) == 2 && wishes i idLater q == [CloseWindow] && wPage (click i idLater q) == Sliders
                && changesOf (click i idDrop q) == 0 && wishes i idDrop q == [CloseWindow] && wPage (click i idDrop q) == Sliders)
      [ ("later loses them", onClick idLater (\w (w', acts) -> (w' { wEdit = resetAll <$> wEdit w }, acts))) ]
  , Case "the same numbers again (a teleport, new clothes) change nothing"
      (\i -> let w = iMeasure i (twoChanges i)
                 rounded = [ if b > 100 then b - 1 else b | b <- server ]
             in same i (iServer i server w) w && changed (iServer i rounded w) == changed w
                && maybe False canUndo (wEdit (iServer i rounded w))
                && same i (iServer i [] w) w && same i (iServer i [137] w) w && isNothing (wEdit (iServer i [137] newWin))
                && (let v = slide i 0 90 noseSize 70 (iServer i other w) in same i (iServer i other v) v && inFile i (iServer i other v) == inFile i v))
      [ ("every message starts the window anew", real { iServer = \b w -> fromServer b w { wEdit = Nothing } })
      , ("a message with one number is a shape", real { iServer = \b w -> fromServer (if length b == 1 then b ++ [0] else b) w }) ]
  , Case "another shape put on: the changes leave the sliders and the picture and wait; on their own shape they are back without a question"
      (\i -> let w = iMeasure i (iWorn i (WornIs anna) (twoChanges i))
                 b = iServer i other w
                 back = iServer i server b
                 page = iView i 1 b
             in changesOf b == 0 && pct height b == 20 && pct jawShape b == 90 && drawnOn other b == other
                && (case wWorn b of { WornUnknown -> True; _ -> False })
                && "2 changes wait for the shape you wore before. They come back when you wear it again." `T.isInfixOf` wordsIn page
                && idForgetWaiting `elem` buttonsIn page && idShowKept `notElem` buttonsIn page
                && inFile i b == [[noseSize, height]] && null (iWanted i (click i idForgetWaiting b))
                && changed back == [noseSize, height] && pct height back == 80 && drawnOn server back == drawnOn server w
                && same i back { wWorn = wWorn w } w && changed (click i idUndo back) == [height] && null (wKept back))
      [ ("they stay on top of the new one, as before", real { iServer = onTop })
      , ("they are gone", real { iServer = \b w -> (fromServer b w) { wKept = [] } })
      , ("they come back only when they are asked for", real { iServer = \b w -> let v = fromServer b w in v { wKept = map askFirst (wKept v) } })
      , ("the new shape is not seen", real { iServer = \b w -> if isJust (wEdit w) then w else fromServer b w }) ]
  , Case "the undo list belongs to its shape, too: what was undone on one never comes onto the next"
      (\i -> let b = iServer i other (click i idUndoAll (twoChanges i))
             in changesOf b == 0 && not (maybe False canUndo (wEdit b)) && changesOf (click i idUndo b) == 0)
      [ ("the old steps go along", real { iServer = onTop }) ]
  , Case "8 changes on one shape, 3 on another, and back: 8 on the first, 3 kept for the other"
      (\i -> let a = slideAll i eight (start i)
                 b = slideAll i three (iServer i other a)
                 back = iServer i server b
             in changed b == three && inFile i b == [three, sort eight]
                && changed back == sort eight && inFile i back == [sort eight, three]
                && [ map (fitsShape entry) [server, other] | entry <- iWanted i back ] == [[True, False], [False, True]]
                && "3 changes wait for the shape you wore before." `T.isInfixOf` wordsIn (iView i 1 back)
                && changed (iServer i other back) == three
                && "11 changes wait for shapes you wore before. They come back when you wear them again."
                     `T.isInfixOf` wordsIn (iView i 1 (iServer i (bytesWith [(noseSize, 77)]) b)))
      [ ("only the last ones are kept", real { iServer = \b w -> fromServer b w { wKept = [] } }) ]
  , Case "the next login, same shape: a question at the top; \"Show them\" is one step for Undo; \"Forget them\" empties the file"
      (\i -> let old = fileOf server twelve
                 q = iKept i [old] (start i)
                 page = iView i 1 q
                 yes = click i idShowKept q
             in changesOf q == 0 && drawnOn server q == server && inFile i q == [sort twelve]
                && "12 changes from last time are not saved yet." `T.isInfixOf` wordsIn page
                && take 2 (buttonsIn page) == [idShowKept, idForgetKept] && idForgetWaiting `notElem` buttonsIn page
                && fmap changedWeights (wEdit yes) == Just (unChanges old) && iWanted i yes == [old] && null (wKept yes)
                && changesOf (click i idUndo yes) == 0
                && null (iWanted i (click i idForgetKept q)) && same i (click i idForgetKept q) (start i))
      [ ("they are on the sliders without a question", real { iKept = \us w -> click real idShowKept (noteKept us w) })
      , ("every slider is a step", onClick idShowKept (\w _ ->
            (foldl' (\v (k, x) -> withEdit (putOn (IM.singleton k x)) v) w { wKept = [] } (IM.toList (unChanges (fileOf server twelve))), [])))
      , ("forgotten ones stay in the file", onClick idForgetKept (\w _ -> (w, []))) ]
  , Case "the next login, another shape: they wait, and the question comes with their shape"
      (\i -> let mine = fileOf server twelve
                 w = iKept i [mine, fileOf other three] (start i) { wEdit = Nothing }
                 b = iServer i other w
                 a = iServer i server b
                 one = iKept i [fileOf server [noseSize]] (iServer i other newWin)
             in map changesOf [b, a] == [0, 0]
                && "3 changes from last time are not saved yet." `T.isInfixOf` wordsIn (iView i 1 b)
                && "12 changes wait for the shape you wore before." `T.isInfixOf` wordsIn (iView i 1 b)
                && "12 changes from last time are not saved yet." `T.isInfixOf` wordsIn (iView i 1 a)
                && inFile i (click i idForgetWaiting b) == [three] && inFile i (click i idForgetKept b) == [sort twelve]
                && inFile i (click i idShowKept b) == [three, sort twelve]
                && "1 change waits for the shape you wore before. It comes back when you wear it again." `T.isInfixOf` wordsIn (iView i 1 one)
                && "1 change from last time is not saved yet." `T.isInfixOf` wordsIn (iView i 1 (iServer i server one)))
      [ ("they go on by themselves", real { iServer = \b w -> click real idShowKept (fromServer b w) })
      , ("it asks on any shape", real { iView = \s w -> view s w { wBytes = server } })
      , ("one Forget is for all", onClick idForgetKept (\w _ -> (w { wKept = [] }, []))) ]
  , Case "a change made while the question is up, or before the file was read: the file gets both"
      (\i -> let first = slide i 0 90 841 90 (iKept i [fileOf server twelve] (start i))
                 quick = iKept i [fileOf server twelve] (slide i 0 90 841 90 (start i))
             in all (\w -> changed w == [841] && inFile i w == [sort (841 : twelve)] && changed (click i idShowKept w) == sort (841 : twelve)) [first, quick])
      [ ("the new change takes the place of the old ones", real { iWanted = \w -> wantedFile w { wKept = [ k | k <- wKept w, changesOf w == 0 ] } }) ]
  , Case "a shape we may not change never gets kept changes: not by a click, not by itself"
      (\i -> let lock = iWorn i (WornIs locked)
                 q = lock (iKept i [fileOf server twelve] (start i))
                 back = iServer i server (iServer i other (twoChanges i))
             in idShowKept `notElem` buttonsIn (iView i 1 q) && changesOf (click i idShowKept q) == 0 && inFile i q == [sort twelve]
                && changesOf (lock back) == 0 && drawnOn server (lock back) == server && inFile i (lock back) == [[noseSize, height]]
                && all ((== [noseSize, height]) . changed . iWorn i (WornIs anna)) [back, lock back])
      [ ("nobody looks when the answer comes", real { iWorn = \v w -> w { wWorn = v } })
      , ("a click shows them all the same", real { iEvent = \now typed ev w -> onEvent now typed ev w { wWorn = WornUnknown } }) ]
  , Case "our own save is no other shape, whether the server shows it first or the save ends first"
      (\i -> let w = savingAt i StepSend (twoChanges i)
                 saved = drawnOn server w
                 end = iSave i (ended SavedAndShown (Just (standing w)))
                 late = slide i 0 80 jawShape 90 w
                 clean v = changesOf v == 0 && pct height v == 80 && null (wKept v) && null (iWanted i v)
             in clean (end (iServer i saved w)) && clean (iServer i saved (end w))
                && all (\v -> changed v == [jawShape] && null (wKept v)) [end (iServer i saved late), iServer i saved (end late)]
                -- An end that did not know, or a new shape that was put on later: what the server shows is no change any more.
                && all (\r -> clean (iServer i saved (iSave i (ended r Nothing) w))) [NotSure, SavedNotWorn])
      [ ("it is another shape", real { iServer = alwaysOther })
      , ("a change counts until the very same number comes back", real { iServer = toTheLastDigit })
      , ("what moved meanwhile makes it another shape", real { iServer = \b w -> (fromServer b w { wSave = SaveIdle }) { wSave = wSave w } }) ]
  , Case "the changes are taken back while their save runs: the old numbers are the changes then, whichever comes first"
      (\i -> let w = savingAt i StepSend (twoChanges i)
                 saved = drawnOn server w
                 back = click i idUndoAll w
                 end = iSave i (ended SavedAndShown (Just (standing w)))
                 kept v = changed v == [noseSize, height] && pct height v == pct height (start i) && null (wKept v)
                            && changesOf (click i idUndo v) == 0
                 atLast v = inFile i (iSave i (SaveRunning StepShow) v) == [[noseSize, height]]
             in changesOf back == 0 && all kept [end (iServer i saved back), iServer i saved (end back)]
                && atLast back && atLast (iServer i saved back))
      [ ("they go along with what was saved", real
          { iServer = \b w -> (fromServer b w { wSent = Just IM.empty }) { wSent = wSent w }
          , iSave = \v w -> (noteSave v w { wSent = Just IM.empty }) { wSent = wSent w } })
      , ("the file does not hold them at the last step", real { iWanted = \w -> case wSave w of
          SaveRunning StepShow -> []
          _ -> wantedFile w }) ]
  , Case "another shape put on while a save runs: it gets neither the changes nor the saved numbers"
      (\i -> let w = savingAt i StepShow (twoChanges i)
                 b = iServer i other w
                 good = iSave i (ended SavedNotShown (Just (standing w))) b
                 bad = iSave i (ended SavedNotWorn Nothing) b
             in changesOf b == 0 && drawnOn other b == other && wPage b == SavePage
                && changesOf good == 0 && pct height good == 20 && pct jawShape good == 90 && null (iWanted i good)
                && changesOf bad == 0 && changed (iServer i server bad) == [noseSize, height])
      [ ("every shape is taken for the save's", real { iServer = \b w -> fromServer b w { wSent = Just IM.empty } })
      , ("the end marks the new shape as saved", real { iSave = \v w -> case v of
          SaveEnded _ -> noteSave v w { wSent = Just IM.empty }
          _ -> noteSave v w }) ]
  , Case "the file loses what the shape has: at the last step of a save, after it, and after Undo all"
      (\i -> let w = twoChanges i
                 both = [[noseSize, height]]
                 waits = savingAt i StepShow w      -- for the server's picture, and for nothing else
             in null (iWanted i (start i)) && inFile i w == both
                && all ((== both) . inFile i . flip (savingAt i) w) [StepLook, StepSend, StepCopy, StepWrite, StepWear]
                && null (iWanted i waits) && inFile i (slide i 0 80 jawShape 90 waits) == [[jawShape]]
                && null (iWanted i (iSave i (ended SavedNotShown (Just (standing w))) waits))
                && null (iWanted i (click i idUndoAll w)) && inFile i (click i idUndo (click i idUndoAll w)) == both)
      [ ("it has them until the very end", real { iWanted = \w -> wantedFile w { wSave = SaveIdle } })
      , ("it is one step behind", real { iWanted = \w -> wantedFile w { wEdit = undo <$> wEdit w } }) ]
  , Case "the sliders begin with the server's bytes, a save ends with the numbers of the text: no change is left, and Undo brings back the old number"
      -- Nose Width (517) is .65 in the text. Other viewers show 77; its byte is 195, and that is 76. Height 80 is 1.14.
      (\i -> let old = iServer i [ if pid == 517 then 195 else b | (pid, b) <- zip wireIds server ] newWin
                 w = savingAt i StepSend (slide i 0 1 height 80 old { wCanSave = True })
                 text = IM.union (IM.fromList [(517, 0.65), (height, 1.14)]) (IM.fromList [ (spId p, spDef p) | p <- shapeParams ])
                 ends = map (iSave i (ended SavedAndShown (Just text))) [w, iServer i (drawnOn (wBytes w) w) w]
                 back = map (click i idUndo) ends
             in pct 517 old == 76 && all ((== 0) . changesOf) ends && all ((== 77) . pct 517) ends
                && all (\v -> changed v == [height] && pct height v == pct height old) back)
      [ ("the end goes by the whole numbers on screen", real { iSave = byWholeNumbers })
      , ("Undo puts the numbers of the bytes on", onClick idUndo (\w (w', acts) -> (withEdit (putOn (weightsFromBytes (wBytes w))) w', acts))) ]
  , Case "a save into the worn shape: what is kept for it goes along to its new numbers, and the question is there again"
      (\i -> let asks = iKept i [fileOf server (841 : twelve)] (slide i 0 1 841 90 (start i))
                 w = savingInto i StepWrite asks
                 now = drawnOn server w
                 done r = iSave i (ended r (Just (standing w)))
                 asNew = savingAt i StepWrite asks
                 goesAlong v = map (`fitsShape` now) (iWanted i v) == [True] && inFile i v == [sort twelve]
             in all (\v -> let page = click i idEndOk v in changesOf v == 0 && goesAlong v && idShowKept `elem` buttonsIn (iView i 1 page)
                             && changed (click i idShowKept page) == sort twelve)
                    [done SavedAndShown (iServer i now w), iServer i now (done SavedNotShown w)]
                && goesAlong (iSave i (SaveRunning StepShow) w)          -- OpenGirl may be closed right then
                -- Beside a new shape the old one keeps its numbers, and with them what is kept for it.
                && map (`fitsShape` server) (iWanted i (iSave i (ended SavedAndShown (Just (standing asNew))) asNew)) == [True])
      [ ("they wait for numbers that no shape has any more", real { iSave = \v w -> (noteSave v w) { wKept = wKept w } })
      , ("the file forgets it at the last step", real { iWanted = \w -> wantedFile w { wSentOn = IM.empty } })
      , ("they leave the old shape for a new one, too", real { iSave = \v w -> noteSave v w { wAsNew = False } }) ]
  , Case "saved into the worn shape, and another one was put on meanwhile: the changes are done, and nothing waits"
      (\i -> let w = savingInto i StepWrite (twoChanges i)
                 b = iSave i (ended SavedNotWorn (Just (standing w))) (iServer i other w)
                 a = iServer i (drawnOn server w) b
             in changesOf b == 0 && pct height b == 20 && null (iWanted i b)
                && changesOf a == 0 && pct height a == 80 && null (iWanted i a))
      [ ("the window does not hear that it was saved", real { iSave = \v w -> case v of
          SaveEnded e -> noteSave (SaveEnded e { endShape = Nothing }) w
          _ -> noteSave v w }) ]
  , Case "after a save that failed, \"Save...\" begins with a clean form; a save that runs is not touched"
      (\i -> let running = savingAt i StepSend (twoChanges i)
                 failed = iSave i (ended NotSaved Nothing) running
                 asked = click i idClose failed                          -- the X, and with it the question
                 says v = "words" `T.isInfixOf` wordsIn (iView i 1 v)
                 form v = idSaveGo `elem` buttonsIn (iView i 1 v) && not (says v)
             in says failed && form (click i idLeaveSave asked) && form (click i idSave (click i idLater asked))
                && all (\(k, v) -> ForgetEnd `elem` wishes i k v) [(idLeaveSave, asked), (idSave, click i idLater asked)]
                && wSave (click i idSave running) == SaveRunning StepSend && null (wishes i idSave running))
      [ ("the old end stays", onClick idSave (\w (w', acts) -> (w' { wSave = wSave w }, acts)))
      , ("nobody tells the one who saves", onClick idLeaveSave (\_ (w', acts) -> (w', filter (/= ForgetEnd) acts))) ]
  , Case "a save that ends while the window is closed is told by a notice, good or bad, once"
      (\i -> let w = savingAt i StepSend (twoChanges i)
                 told open v = iUnseen i open v w
             in all (\r -> told False (ended r Nothing) == Just "words" && isNothing (told True (ended r Nothing)))
                    [SavedAndShown, SavedNotShown, SavedNotWorn, NotSaved, NotSure]
                && all (isNothing . told False) [SaveIdle, SaveRunning StepShow]
                && isNothing (iUnseen i False (ended NotSaved Nothing) (iSave i (ended NotSaved Nothing) w)))
      [ ("a good end is not told", real { iUnseen = \open v w -> case v of
          SaveEnded e | endResult e == SavedAndShown -> Nothing
          _ -> endUnseen open v w })
      , ("it is told again and again", real { iUnseen = \open v w -> endUnseen open v w { wSave = SaveIdle } }) ]
  , Case "the person quits: the program goes on while a save writes, for 35 seconds at most"
      (\i -> all (\s -> iQuits i (SaveRunning s) 0 && iQuits i (SaveRunning s) 34.9 && not (iQuits i (SaveRunning s) 35))
                 [StepLook, StepSend, StepCopy, StepWrite, StepWear]
             && not (any (\v -> iQuits i v 0) [SaveIdle, SaveRunning StepShow, ended SavedAndShown Nothing, ended NotSaved Nothing]))
      [ ("it waits for the picture, too", real { iQuits = \v secs -> case v of { SaveRunning _ -> secs < 35; _ -> False } })
      , ("it waits for ever", real { iQuits = \v _ -> quitWaits v 0 }) ]
  , Case "whoever closes the window: with changes it asks once, and a second close keeps them"
      (\i -> let w = twoChanges i
                 (q, first) = iClosed i w
                 (gone, second) = iClosed i q
                 after k = iClosed i (click i k q)      -- an answer, and then the window is closed
             in first == [KeepOpen] && wPage q == LeavePage && changesOf q == 2
                && second == [Camera CamBack] && wPage gone == Sliders && changesOf gone == 2
                && [ (acts, wPage v, changesOf v) | k <- [idLater, idDrop, idClose], let (v, acts) = after k ]
                   == [ ([Camera CamBack], Sliders, n) | n <- [2, 0, 2] ]
                && all (\k -> snd (iClosed i (slide i 0 99 height 70 (fst (after k)))) == [KeepOpen]) [idLater, idDrop, idClose]
                && all ((== [Camera CamBack]) . snd . iClosed i) [newWin, start i, iSave i (SaveRunning StepSend) w])
      [ ("only the X asks", real { iClosed = \w -> (w { wPage = Sliders }, [Camera CamBack]) })
      , ("it asks again and again", real { iClosed = \w -> windowClosed w { wPage = Sliders, wLeaving = False } })
      , ("one answer is for ever", real { iClosed = \w -> let (v, acts) = windowClosed w in (v { wLeaving = wLeaving w }, acts) }) ]
  , Case "the question says whether the changes are kept on this computer"
      (\i -> let says keep w = wordsIn (iView i 1 (click i idClose w { wKeeps = keep }))
                 two = twoChanges i
                 one = slide i 0 1 height 80 (start i)
             in "They are kept on this computer until you save or undo them." `T.isInfixOf` says True two
                && "They could not be kept on this computer: they are gone when you log out." `T.isInfixOf` says False two
                && "It is kept on this computer until you save or undo it." `T.isInfixOf` says True one
                && "It could not be kept on this computer: it is gone when you log out." `T.isInfixOf` says False one)
      [ ("it promises too much", real { iView = \s w -> view s w { wKeeps = True } }) ]
  , Case "the button promises \"later\" only when the changes are kept on this computer"
      (\i -> let button keep w = [ t | Kit KitButton k t _ _ _ <- iView i 1 (click i idClose w { wKeeps = keep }), k == idLater ]
                 one = slide i 0 1 height 80 (start i)
             in button True (twoChanges i) == ["Keep them for later"] && button True one == ["Keep it for later"]
                && button False (twoChanges i) == ["Keep them until I log out"] && button False one == ["Keep it until I log out"])
      [ ("later is promised without a file", real { iView = \s w -> view s w { wKeeps = True } }) ]
  , Case "the question is a window of its own, as tall as its words, with the same X; the big one keeps its size"
      (\i -> let asks = click i idClose (twoChanges i)
                 frame w = [ c | c@(BeginWindowClose _ _) <- iView i 1 w ]
                 forced w = [ c | c@(SetWindowSizeAlways _ _) <- iPlace i 1.5 w ]
                 big = panelWindowCommand "AvatarEditor"
                 margin cmds = case [ c | c@(Kit k _ _ _ _ _) <- cmds, k `elem` [KitButton, KitText] ] of
                   [] -> False
                   cs -> case last cs of { Kit KitText _ "" _ _ _ -> True; _ -> False }
             in [ k | BeginWindowClose k _ <- frame asks ] == [idClose] && big `notElem` frame asks
                && forced asks == [SetWindowSizeAlways 726 0]
                && margin (iView i 1 asks)                    -- else the last button lies on the window's edge (picture q1)
                && and [ frame w == [big] && null (forced w)
                       | w <- [newWin, start i, twoChanges i, click i idSave (twoChanges i), click i idLeaveSave asks] ])
      [ ("the big window shrinks to the question", real { iView = \s w -> [ case c of { BeginWindowClose _ _ -> panelWindowCommand "AvatarEditor"; _ -> c } | c <- view s w ] })
      , ("the last button lies on the edge", real { iView = \s w -> [ c | c <- view s w, case c of { Kit KitText _ "" _ _ _ -> False; _ -> True } ] })
      , ("the question is as tall as the sliders", real { iPlace = \s w -> windowPlace s w { wPage = Sliders } }) ]
  , Case "the worn shape is only changed when the window can name it; a new one can always be made"
      (\i -> let page v = noteWorn v (click i idSave (twoChanges i))
                 worn v = click i idSaveWorn (page v)
                 go = snd . iEvent i 60 "New me" (ButtonClicked idSaveGo)
             in and [ null (go (worn v)) && idSaveGo `notElem` buttonsIn (iView i 1 (worn v)) && length (go (page v)) == 1
                    | v <- [WornUnknown, WornAsked, WornTwo, WornUnread] ]
                && length (go (worn (WornIs anna))) == 1 && idSaveGo `elem` buttonsIn (iView i 1 (worn (WornIs anna))))
      [ ("whatever is worn gets changed", real { iEvent = \now typed ev w ->
            onEvent now typed ev (case wWorn w of { WornIs _ -> w; _ -> w { wWorn = WornIs anna } }) }) ]
  , Case "a save asks for exactly what is on screen"
      (\i -> let w = noteWorn (WornIs anna) (click i idSave (twoChanges i))
                 go typed = snd . iEvent i 60 typed (ButtonClicked idSaveGo)
                 numbers = withDriven (maybe IM.empty changedWeights (wEdit w))
                 madeOn = weightsFromBytes server
             in wishes i idSave (twoChanges i) == [ForgetEnd, LookAtWorn, NameBox "My shape"]
                && go "New me" w == [StartSave (SaveJob (SaveAsNew "New me") (Just (u 5)) numbers) madeOn]
                && go "New me" (click i idSaveWorn w) == [StartSave (SaveJob SaveInWorn (Just (u 5)) numbers) madeOn]
                && go "New me" (iSave i (SaveRunning StepLook) w) == []
                && go "New me" w { wCanSave = False } == []
                && go "New me" (click i idSaveCancel (click i idUndoAll w)) == [])
      [ ("the worn shape is written without asking", onClick idSaveGo (\w (w', acts) ->
          (w', [ StartSave (SaveJob SaveInWorn (jobShape j) (jobNumbers j)) madeOn | StartSave j madeOn <- acts, wAsNew w ])))
      , ("it does not say what the changes were made on", onClick idSaveGo (\_ (w', acts) -> (w', [ StartSave j IM.empty | StartSave j _ <- acts ])))
      , ("a second save while one runs", onClick idSaveGo (\w _ -> (w, snd (onEvent 60 "New me" (ButtonClicked idSaveGo) w { wSave = SaveIdle })))) ]
  , Case "a save that worked: no changes are left, and what moved meanwhile is still one"
      (\i -> let w = twoChanges i
                 meanwhile = slide i 0 80 jawShape 90 (iSave i (SaveRunning StepSend) w)
                 end = iSave i (ended SavedAndShown (Just (standing w))) meanwhile
                 plain = iSave i (ended SavedAndShown (Just (standing w))) w
             in changesOf plain == 0 && pct height plain == 80 && changed end == [jawShape] && wPage end == SavePage
                && wishes i idEndOk end == [ForgetEnd] && wPage (click i idEndOk end) == Sliders
                -- the server's own answer to the save then changes nothing
                && changesOf (iServer i (maybe [] (`previewBytes` server) (wEdit plain)) plain) == 0)
      [ ("what moved meanwhile is lost", real { iSave = \v w -> case v of
          SaveEnded _ -> withEdit resetAll (noteSave v w)
          _ -> noteSave v w })
      , ("saved sliders still count", real { iSave = \v w -> (noteSave v w) { wEdit = wEdit w } }) ]
  , Case "a save that did not reach the worn shape: every change is still there"
      (\i -> let w = twoChanges i
             in all (\r -> let end = iSave i (ended r Nothing) w in changed end == changed w && wPage end == SavePage)
                  [SavedNotWorn, NotSaved, NotSure])
      [ ("a failed save clears them", real { iSave = \v w -> case v of
          SaveEnded _ -> withEdit resetAll (noteSave v w)
          _ -> noteSave v w }) ]
  , Case "\"everyone sees it\" is never claimed before the end says so"
      (\i -> let w = click i idSave (twoChanges i)
                 says v = "veryone sees it" `T.isInfixOf` T.replace "Waiting until everyone sees it" "" (wordsIn (iView i 1 (iSave i v w)))
             in not (any (says . SaveRunning) [minBound .. maxBound]) && not (says (ended SavedNotShown (Just (standing w)))))
      [ ("the last step already says it", real { iView = \s w -> view s w ++ [ UIText "Everyone sees it now." | SaveRunning StepShow <- [wSave w] ] }) ]
  , Case "a shape we may not change: no slider, no switch, no save, and the reason"
      (\i -> let w = noteWorn (WornIs locked) (start i)
                 cmds = iView i 1 w
             in null (slidersIn cmds) && "creator does not allow" `T.isInfixOf` wordsIn cmds && idSave `notElem` buttonsIn cmds
                && same i (slide i 0 1 height 80 w) w && same i (click i idMale w) w)
      [ ("the lock is only painted", real { iEvent = \now typed ev w -> onEvent now typed ev w { wWorn = WornUnknown } }) ]
  , Case "every slider is drawn once, in the order of the table, for both sexes"
      (\i -> and [ concat [ map sliderOf (rowsIn (iView i 1 (click i (groupId g) w))) | g <- groups ]
                   == [ Just (spId p, 0) | g <- groups, p <- groupParams g, spId p /= maleParamId
                                         , spSex p == SexBoth || (spSex p == SexMale) == male ]
                 | (male, w) <- [(False, click i idFemale (start i)), (True, click i idMale (start i))] ]
             && length (nub (concat [ rowsIn (iView i 1 (click i (groupId g) (click i s (start i)))) | g <- groups, s <- [idFemale, idMale] ])) == 82)
      [ ("one slider is missing", real { iView = \s -> filter (not . isSlider (sliderId jawShape)) . view s })
      , ("one slider is there twice", real { iView = \s w -> view s w ++ [ c | c <- view s w, isSlider (sliderId jawShape) c ] }) ]
  , Case "what OpenGirl can't show is greyed in its place and can't be moved, and a line under the sliders names it"
      (\i -> let w = start i
                 page g = iView i 1 (click i (groupId g) w)
                 grey g = [ k | Kit KitShapeSlider k _ _ _ 2 <- page g ]
                 line g = [ t | Kit KitText _ t _ _ _ <- page g, "can't show" `T.isInfixOf` t ]
                 kept = click i idShowKept (iKept i [fileOf server [664]] w)      -- a change on one of them, out of the file
             in [ (g, grey g, line g) | g <- groups, not (null (grey g) && null (line g)) ]
                  == [ (EyesG, map sliderId [518, 664], ["OpenGirl can't show Eye Pop and Eyelash Length on you yet."])
                     , (ChinG, map sliderId [12, 5, 13], ["OpenGirl can't show Chin Cleft, Jowls and Upper Chin Cleft on you yet."])
                     , (EarsG, map sliderId [15, 22], ["OpenGirl can't show Attached Earlobes and Ear Angle on you yet."]) ]
                && and [ same i (slide i part 1 pid 90 w) w | pid <- cantShow, part <- [0, 1] ]
                && changed kept == [664] && same i (click i (sliderId 664 + 2) kept) kept && changesOf (click i idUndoAll kept) == 0)
      [ ("they look like the others", real { iView = \s w -> map ungrey (view s w) })
      , ("they only look greyed", badEvent (\ev w _ -> case ev of
            SliderChanged k v | Just (pid, _) <- sliderOf k, pid `elem` cantShow -> Just (withEdit (setPercent 1 pid (round v)) w, [])
            _ -> Nothing))
      , ("the arrow still works", onClick (sliderId 664 + 2) (\w _ -> (withEdit (resetIds [664]) w, [])))
      , ("nobody says why", real { iView = \s w -> [ c | c <- view s w, not (saysWhy c) ] }) ]
  , Case "a slider shows the number it has"
      (\i -> let row w = [ (t, now, was, kind) | Kit KitShapeSlider k t now was kind <- iView i 1 w, k == sliderId height ]
                 was0 = fromIntegral (pct height (start i))
             in row (twoChanges i) == [("Height\USShort\USTall", 80, was0, 1)]
                && row (click i idUndoAll (twoChanges i)) == [("Height\USShort\USTall", was0, was0, 0)])
      [ ("it shows the saved one", real { iView = \s w -> view s (withEdit resetAll w) })
      , ("it never says that it changed", real { iView = \s w -> [ quiet c | c <- view s w ] }) ]
  , Case "every button on every page does something"
      (\i -> null (deadButtons i))
      [ ("Undo is dead", onClick idUndo (\w _ -> (w, []))), ("Keep for later is dead", onClick idLater (\w _ -> (w, []))) ]
  , Case "nothing has a colour of its own, and every window is closed"
      (\i -> and [ all themed cmds && length (filter (== EndWindow) cmds) == 1
                   && length [ () | BeginChild {} <- cmds ] == length (filter (== EndChild) cmds)
                 | (_, w) <- states i, s <- [0.5, 1, 2], let cmds = iView i s w ])
      [ ("a red line", real { iView = \s w -> view s w ++ [ ColorText "Careful" 1 0 0 | changesOf w > 0 ] }) ]
  , Case "no shape yet: the window says so and has nothing to click"
      (\i -> let cmds = iView i 1 newWin in null (buttonsIn cmds) && null (slidersIn cmds) && "loading" `T.isInfixOf` wordsIn cmds
             && null (wishes i idSaveGo newWin) && same i (slide i 0 1 height 80 newWin) newWin)
      [ ("the pages are there without a shape", real { iView = \s w -> view s (if isNothing (wEdit w) then start real else w) }) ]
  , Case "the feet stay where they are while the height changes, standing"
      (\i -> and [ near (foot (shown i b) ) (foot worn) | h <- [0, 25, 60, 100], let b = bytesWith [(height, h)] ])
      [ ("taller means into the ground", real { iPreview = \b _ d -> (decodeVisualParams b) { adAppearanceHover = adAppearanceHover d } }) ]
  , Case "a preview on a preview is the same as one, and the server's own bytes give its own shape"
      (\i -> let tall = bytesWith [(height, 90)]
                 low = bytesWith [(height, 10)]
             in lift (iPreview i low server (shown i tall)) == lift (shown i low) && lift (shown i server) == lift worn
                && rlHover (lift (shown i tall)) == 0.25)
      [ ("every step adds to the last", real { iPreview = \b s d -> (previewShape b s d) { adHoverSlider = adHoverSlider (previewShape b s d) + adHoverSlider d } })
      , ("the server's hover is lost", real { iPreview = \b s d -> previewShape b s d { adAppearanceHover = 0 } }) ]
  , Case "the camera follows the tabs"
      (\i -> wishes i idTabFace (start i) == [Camera CamFace] && wishes i idTabBody (start i) == [Camera CamBody])
      [ ("it stays", onClick idTabFace (\_ (w', _) -> (w', []))) ]
  , Case "how tall your shape is: on the very first picture, and after a change with the number it was; the page only prints it"
      (\i -> let line w = [ t | Kit KitText _ t _ _ _ <- iView i 1 w, " tall " `T.isInfixOf` t ]
                 w1 = start i
                 w2 = iMeasure i (slide i 0 1 height 70 w1)
             -- From another decode of the same tables, one that gives the body sizes of root-lift-selftest: 1.6884 and 1.7727 m.
             in line w1 == ["Your shape is 1.69 m tall (5 ft 6 in)."]
                && line w2 == ["Your shape is 1.77 m tall (5 ft 10 in), it was 1.69 m."] && line (iMeasure i (hold i 1 w2)) == line w2
                && line w2 { wTall = 1.8288, wTallSaved = 1.75 } == ["Your shape is 1.83 m tall (6 ft 0 in), it was 1.75 m."])
      [ ("the page works it out by itself", real { iView = \s w -> view s (measured w) })
      , ("the first picture has no number yet", real { iServer = \b w -> (fromServer b w) { wTall = wTall w, wTallSaved = wTallSaved w } })
      , ("nobody works it out after a change", real { iMeasure = id })
      , ("it never says what it was", real { iMeasure = \w -> let v = measured w in v { wTallSaved = wTall v } }) ]
  ]
  where
    groups = [minBound .. maxBound] :: [ShapeGroup]
    askFirst k = case k of { CameOff e -> AskFirst (unsavedOf e); _ -> k }
    isSlider k c = case c of { Kit KitShapeSlider j _ _ _ _ -> j == k; _ -> False }
    quiet c = case c of { Kit KitShapeSlider k t now was 1 -> Kit KitShapeSlider k t now was 0; _ -> c }
    ungrey c = case c of { Kit KitShapeSlider k t now was 2 -> Kit KitShapeSlider k t now was 0; _ -> c }
    saysWhy c = case c of { Kit KitText _ t _ _ _ -> "can't show" `T.isInfixOf` t; _ -> False }
    believed cmds = [ (k, v) | Kit KitShapeSlider k _ v _ 4 <- cmds ]
    worn = (decodeVisualParams server) { adAppearanceHover = 0.25 }
    shown i b = iPreview i b server worn
    lift d = shapeRootLift d Map.empty
    foot d = let l = lift d in rlStand l + rlHover l - snd (bodyMeasures d Map.empty)
    near a b = abs (a - b) < (0.0001 :: Float)

-- ---------------------------------------------------------------------------
-- What moves nothing, by the decoder itself
-- ---------------------------------------------------------------------------

-- | Every slider the window shows to a woman, and every one it shows to a man: are the bones, the volumes and the hover the
-- same with it at 0 and at 100?
movesNothing :: [(Int, Bool)]
movesNothing =
  [ (pid, at 0 == at 100)
  | (sex, switch) <- [(0, idFemale), (100, idMale)]
  , g <- [minBound .. maxBound]
  , Just (pid, 0) <- map sliderOf (rowsIn (view 1 (click real (groupId g) (click real switch (start real)))))
  , let at n = let d = decodeVisualParams (bytesWith [(maleParamId, sex), (pid, n)]) in (adScales d, adOffsets d, adHoverSlider d) ]

-- | Is this list exactly those that move nothing? 79 are shown to a woman and 78 to a man.
namesThem :: [Int] -> Bool
namesThem list = length movesNothing == 157 && and [ (pid `elem` list) == still | (pid, still) <- movesNothing ]
  && all (`elem` map fst movesNothing) list

-- ---------------------------------------------------------------------------
-- The camera
-- ---------------------------------------------------------------------------

type Step = Maybe CameraAsk -> Maybe Float -> (Float, Float, Float) -> Maybe Look -> View -> (Maybe Look, View)

data CameraCase = CameraCase String (Step -> Bool) [(String, Step)]

cameraCases :: [CameraCase]
cameraCases =
  [ CameraCase "the window opens: the whole body from the front; it closes: the old view"
      (\s -> let (l, v) = ask s CamBody Nothing walkView
             in v == walkView { vwYaw = 90, vwPitch = 0, vwDist = 3, vwFocus = Just eyes, vwPan = (0, -0.75, 0) }
                && snd (ask s CamBack l v) == walkView
                && abs (vwYaw (snd (s (Just CamBody) (Just (pi / 2)) eyes Nothing walkView))) < 0.001)
      [ ("from behind", \a h e l v -> lookStep a (fmap (+ pi) h) e l v) ]
  , CameraCase "from the body to the face and back: the view before the window, not the one before the face"
      (\s -> let (l1, v1) = ask s CamBody Nothing walkView
                 (l2, v2) = ask s CamFace l1 (snd (idle s l1 v1))
             in vwDist v2 == 0.75 && vwFocus v2 == Just eyes && snd (ask s CamBack l2 v2) == walkView)
      [ ("the second look forgets the first", \a h e l v -> lookStep a h e (if a == Just CamFace then Nothing else l) v) ]
  , CameraCase "the person turns or zooms the camera: it stays like that, and closing the window brings the old view back"
      (\s -> and [ let (l1, v1) = ask s CamBody Nothing walkView
                       theirs = move v1
                       (l2, v2) = idle s l1 theirs
                       (l3, v3) = idle s l2 v2
                   in v2 == theirs && v3 == theirs && snd (ask s CamBack l3 v3) == walkView
                 | move <- [ \v -> v { vwYaw = 120 }, \v -> v { vwDist = 2 }, \v -> v { vwPitch = 5 } ] ])
      [ ("a camera that was moved is given up", \a h e l v ->
            if isNothing a && (vwYaw v, vwDist v, vwPitch v) /= (90, 3, 0) then (Nothing, v) else lookStep a h e l v) ]
  , CameraCase "a teleport, a boat, a lift: the camera goes along, also when the person has turned it"
      (\s -> let (l1, v1) = ask s CamFace Nothing walkView
                 turned = v1 { vwYaw = 120 }
                 there = (200, 40, -7)
                 (l2, v2) = s Nothing (Just 0) there l1 turned
             in v2 == turned { vwFocus = Just there } && snd (ask s CamBack l2 v2) == walkView)
      [ ("it stays where we were", \a h _ l v -> lookStep a h eyes l v) ]
  , CameraCase "the person looks at something else: the camera is theirs, and closing the window leaves it there"
      (\s -> let (l1, v1) = ask s CamBody Nothing walkView
                 theirs = v1 { vwFocus = Just (9, 9, 9) }
                 (l2, v2) = idle s l1 theirs
             in v2 == theirs && isNothing l2 && snd (ask s CamBack l2 v2) == theirs && snd (ask s CamBack l1 theirs) == theirs)
      [ ("closing always goes back", \a h e l v -> if a == Just CamBack && isJust l then (Nothing, walkView) else lookStep a h e l v) ]
  , CameraCase "walking and a teleport: the old distance comes back, the side stays, and closing changes nothing"
      (\s -> let (l1, v1) = ask s CamFace Nothing walkView
                 walking = v1 { vwFocus = Nothing, vwPan = (0, 0, 0) }
                 (l2, v2) = idle s l1 walking
                 (l3, v3) = idle s l1 v1 { vwDist = 1.5 }      -- the wheel, and then we walk
             in v2 == walking { vwDist = vwDist walkView, vwPitch = vwPitch walkView } && isNothing l2
                && vwDist (snd (idle s l3 v3 { vwFocus = Nothing })) == vwDist walkView
                && snd (ask s CamBack l2 v2) == v2)
      [ ("we walk on with the camera in our face", \a h e l v -> if isNothing (vwFocus v) && isNothing a then (Nothing, v) else lookStep a h e l v) ]
  , CameraCase "on a seat turned to the left: the face from the front, too; no heading: the side stays; a pinned camera is not touched"
      (\s -> abs (vwYaw (snd (s (Just CamFace) (headingOf 0 0 0.70710678 0.70710678) eyes Nothing walkView))) < 0.001
             && vwYaw (snd (s (Just CamBody) Nothing eyes Nothing walkView)) == vwYaw walkView
             && vwYaw (snd (s (Just CamBody) (Just (0 / 0)) eyes Nothing walkView)) == vwYaw walkView
             && snd (ask s CamBody Nothing walkView { vwLocked = True }) == walkView { vwLocked = True })
      [ ("a pinned camera moves", \a h e l v -> let (l', v') = lookStep a h e l v { vwLocked = False } in (l', v' { vwLocked = vwLocked v }))
      , ("on a seat nobody knows the heading", \a _ e l v -> lookStep a Nothing e l v) ]
  , CameraCase "without the window nothing ever moves the camera"
      (\s -> all (\v -> idle s Nothing v `is` v) [ walkView, walkView { vwFocus = Just (1, 2, 3) }, walkView { vwFirstPerson = True } ])
      [ ("it looks at us by itself", \_ h e l v -> lookStep (Just CamBody) h e l v) ]
  ]
  where
    eyes = (10, 22, -30)
    walkView = View { vwYaw = 200, vwPitch = 12, vwDist = 4, vwFocus = Nothing, vwPan = (0, 0, 0), vwFirstPerson = False, vwLocked = False }
    ask s a l v = s (Just a) (Just 0) eyes l v
    idle s l v = s Nothing (Just 0) eyes l v
    is (l, a) b = isNothing l && a == b

-- | Which way does somebody look who is turned like this (x y z w)?
headingHolds :: (Float -> Float -> Float -> Float -> Maybe Float) -> Bool
headingHolds h =
  -- Upright: 90 degrees to the left, and 135 to the right.
  near (h 0 0 0.70710678 0.70710678) (pi / 2) && near (h 0 0 (-0.92387953) 0.38268343) (-0.75 * pi)
  -- A seat that leans 60 degrees to its side, and on it we are turned 60 degrees to the left. On the seat our nose points to
  -- (0.5, 0.866, 0), and the seat leans that to (0.5, 0.433, 0.75).
  && near (h 0.4330127 (-0.25) 0.4330127 0.75) (atan2 0.4330127 0.5)
  -- In a bed the nose points up: no heading.
  && isNothing (h 0 (-0.70710678) 0 0.70710678)
  where near got want = maybe False (\v -> abs (v - want) < 0.0001) got

-- | Buttons that are on screen in some state and change nothing in any state they are on screen in.
deadButtons :: Impl -> [Word32]
deadButtons i = [ k | k <- nub (concatMap (buttonsIn . iView i 1 . snd) seen), not (any (works k . snd) seen) ]
  where
    seen = states i
    works k w = k `elem` buttonsIn (iView i 1 w)
                && (let (w', acts) = iEvent i 99 "Name" (ButtonClicked k) w in not (null acts) || not (same i w' w))

-- | The ids: each slider has three of its own, and nothing else in the window shares them.
idsHold :: Bool
idsHold = and [ sliderOf (sliderId pid + part) == Just (pid, fromIntegral part) | pid <- map spId shapeParams, part <- [0, 1, 2] ]
  && length (nub everything) == length everything
  && all (\k -> k >= 50000 && k < 60000) (filter (/= idClose) everything)
  && all (isNothing . sliderOf) fixed
  where
    fixed = [ groupId g | g <- [minBound .. maxBound] ]
      ++ [ idClose, idTabBody, idTabFace, idResetGroup, idUndo, idRedo, idUndoAll, idSave, idBefore, idFemale, idMale
         , idSaveNew, idSaveWorn, idSaveGo, idSaveCancel, idName, idLater, idDrop, idLeaveSave, idEndOk
         , idShowKept, idForgetKept, idForgetWaiting ]
    everything = fixed ++ [ sliderId (spId p) + part | p <- shapeParams, part <- [0, 1, 2] ]

main :: IO ()
main = do
  fails <- newIORef (0 :: Int)
  total <- newIORef (0 :: Int)
  let check name ok = do
        putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)
        modifyIORef' total (+ 1)
        unless ok (modifyIORef' fails (+ 1))
  forM_ cases $ \(Case name ask planted) -> do
    check name (ask real)
    forM_ planted $ \(fault, broken) -> check ("NEG: " ++ fault ++ " -> REJECTED") (not (ask broken))
  forM_ cameraCases $ \(CameraCase name ask planted) -> do
    check ("camera: " ++ name) (ask lookStep)
    forM_ planted $ \(fault, broken) -> check ("NEG: " ++ fault ++ " -> REJECTED") (not (ask broken))
  check "camera: the heading is where the nose points, seen from above" (headingHolds headingOf)
  check "NEG: only the turn about the upright axis counts -> REJECTED" (not (headingHolds (\_ _ z w -> Just (2 * atan2 z w))))
  check "the greyed sliders are exactly those that move nothing, by the decoder itself, for a woman and for a man" (namesThem cantShow)
  unless (namesThem cantShow) $ putStrLn ("      these move nothing: " ++ show (nub [ pid | (pid, True) <- movesNothing ]))
  check "NEG: one that moves something is greyed -> REJECTED" (not (namesThem (noseSize : cantShow)))
  check "NEG: Ear Angle is not greyed -> REJECTED" (not (namesThem (filter (/= 15) cantShow)))
  check "ids: three per slider, all different, all inside 50000-59999" idsHold
  unless (null (deadButtons real)) $ putStrLn ("      dead: " ++ show (deadButtons real))
  bad <- readIORef fails
  n <- readIORef total
  if bad == 0
    then putStrLn ("avatar-window-selftest: ALL PASS (" ++ show n ++ " checks)") >> exitSuccess
    else putStrLn ("avatar-window-selftest: " ++ show bad ++ " of " ++ show n ++ " FAIL") >> exitFailure
