-- | Viewer.Avatar.ShapeEdit (lane-AVATAR, 2026-12-22): the numbers behind the body and face sliders
-- while a person changes them. Pure; one 'ShapeEdit' per open avatar window.
--
-- There are two sets of weights: SAVED (what the shape item holds) and NOW (what the sliders say).
-- Only 'markSaved' and 'rebaseOn' change SAVED, and both speak for the server, never for the person.
--
-- A slider nobody touched keeps its exact weight. The whole numbers 0..100 on screen are rounder than
-- what a shape holds, so writing them back for every slider would change a body the person left alone.
module Viewer.Avatar.ShapeEdit
  ( ShapeEdit
  , Weights
    -- * Start
  , openEdit
    -- * What the window shows
  , percentOf
  , savedPercentOf
  , isChanged
  , changedIds
  , changeCount
  , canUndo
  , canRedo
  , holdingBefore
    -- * What the person does
  , setPercent
  , letGo
  , putOn
  , resetIds
  , resetAll
  , undo
  , redo
  , setHoldBefore
    -- * What the server says
  , markSaved
  , markSavedBy
  , rebaseOn
  , rebaseOnBy
    -- * What goes out
  , savedWeights
  , nowWeights
  , changedWeights
  , previewSerial
  , previewBytes
  , shownByServer
  , sameNumbers
  , standElsewhere
    -- * For the tests
  , dragGapSecs
  , undoLimit
  , storedWeight
  ) where

import qualified Data.IntMap.Strict as IM
import Data.List (sort)
import Data.Word (Word8)

import Viewer.Avatar.ShapeTable
  (ShapeParam(..), fromPercent, shapeParam, shapeParams, toPercent, toWireByte)
import Viewer.VisualParamData (VisualParamDef(..), wireVisualParams)

-- | Parameter id -> weight, in the parameter's own range.
type Weights = IM.IntMap Float

data ShapeEdit = ShapeEdit
  { seSaved  :: !Weights
  , seNow    :: !Weights
  , seUndo   :: ![Weights]     -- ^ What NOW was before each step, newest first.
  , seRedo   :: ![Weights]
  , seDrag   :: !(Maybe Drag)  -- ^ The slider that is being moved. The newest step is this drag.
  , seHold   :: !Bool          -- ^ "Hold to see before" is down.
  , seSerial :: !Int           -- ^ Goes up whenever our avatar has to be drawn differently.
  } deriving (Show)

data Drag = Drag
  { dgParam :: !Int
  , dgLast  :: !Double         -- ^ Seconds, the last time this slider moved.
  } deriving (Show)

-- | A drag is one step for Undo until 'letGo', however long it rests. This is only a net for an end that never comes: a
-- teleport begins while the slider is held, and its loading loop throws away what the window sends (app/OpenGirl.hs). A
-- move that comes later than this is then a step of its own.
dragGapSecs :: Double
dragGapSecs = 60

undoLimit :: Int
undoLimit = 200

-- ---------------------------------------------------------------------------
-- Start
-- ---------------------------------------------------------------------------

-- | Start from the weights a shape holds. A slider the shape doesn't mention stands at its default, as
-- in every other viewer; ids that are no body or face slider are left out (the save path keeps them).
openEdit :: Weights -> ShapeEdit
openEdit held = ShapeEdit
  { seSaved = start, seNow = start, seUndo = [], seRedo = [], seDrag = Nothing, seHold = False, seSerial = 0 }
  where start = completeWeights held

completeWeights :: Weights -> Weights
completeWeights held = IM.fromList [(spId p, weightIn p) | p <- shapeParams]
  where
    weightIn p = case IM.lookup (spId p) held of
      Just w | not (isNaN w), not (isInfinite w) -> w
      _                                          -> spDef p

-- ---------------------------------------------------------------------------
-- What the window shows
-- ---------------------------------------------------------------------------

percentOf, savedPercentOf :: Int -> ShapeEdit -> Int
percentOf pid = percentIn pid . seNow
savedPercentOf pid = percentIn pid . seSaved

percentIn :: Int -> Weights -> Int
percentIn pid ws = case (shapeParam pid, IM.lookup pid ws) of
  (Just p, Just w) -> toPercent p w
  _                -> 0

isChanged :: Int -> ShapeEdit -> Bool
isChanged pid st = IM.lookup pid (seNow st) /= IM.lookup pid (seSaved st)

changedWeights :: ShapeEdit -> Weights
changedWeights st = IM.filterWithKey (\k w -> IM.lookup k (seSaved st) /= Just w) (seNow st)

changedIds :: ShapeEdit -> [Int]
changedIds = IM.keys . changedWeights

changeCount :: ShapeEdit -> Int
changeCount = IM.size . changedWeights

canUndo, canRedo, holdingBefore :: ShapeEdit -> Bool
canUndo = not . null . seUndo
canRedo = not . null . seRedo
holdingBefore = seHold

savedWeights, nowWeights :: ShapeEdit -> Weights
savedWeights = seSaved
nowWeights = seNow

previewSerial :: ShapeEdit -> Int
previewSerial = seSerial

-- ---------------------------------------------------------------------------
-- What the person does
-- ---------------------------------------------------------------------------

-- | The weight a slider position is stored as. A shape text has two decimals, so for the two sliders with
-- a range of only 0.6 (Hand Size, Neck Thickness) not every whole number can be stored. The slider snaps
-- to one that can: what is on screen is what comes back after a save.
-- The exact value is rounded, as printf does in Linden's viewer. A Float times 100 is rounded already, and 191 of the
-- 8383 positions then come out 0.01 beside what every other viewer writes.
storedWeight :: ShapeParam -> Int -> Float
storedWeight p pct = fromIntegral (round (toRational (fromPercent p pct) * 100) :: Integer) / 100

-- | One slider to a whole number 0..100, at a time in seconds. Moves of the same slider are one step until 'letGo'. Back
-- at the saved number, the exact saved weight returns and the slider no longer counts as changed.
setPercent :: Double -> Int -> Int -> ShapeEdit -> ShapeEdit
setPercent now pid pctWanted st =
  case (shapeParam pid, IM.lookup pid (seNow st), IM.lookup pid (seSaved st)) of
    (Just p, Just cur, Just sav)
      | weight p sav == cur -> st { seDrag = fmap keepAlive (seDrag st) }
      | otherwise           -> moved (IM.insert pid (weight p sav) (seNow st))
    _ -> st
  where
    pct = max 0 (min 100 pctWanted)
    weight p sav
      | pct == shownSaved || toPercent p stored == shownSaved = sav
      | otherwise                                             = stored
      where
        shownSaved = toPercent p sav
        stored     = storedWeight p pct
    sameDrag d = dgParam d == pid && now >= dgLast d && now - dgLast d <= dragGapSecs
    keepAlive d = if sameDrag d then d { dgLast = now } else d
    moved next
      | maybe False sameDrag (seDrag st), (before : older) <- seUndo st =
          if before == next
            -- The drag is back where it began: no step is left over.
            then (redraw st next) { seUndo = older, seRedo = [], seDrag = Nothing }
            else (redraw st next) { seRedo = [], seDrag = Just (Drag pid now) }
      | otherwise = (step st next) { seDrag = Just (Drag pid now) }

-- | The slider was let go, or its row has left the screen: the next move is a new step.
letGo :: ShapeEdit -> ShapeEdit
letGo st = st { seDrag = Nothing }

-- | Put these exact weights on, as one step: changes that were kept from another time. What is no slider and what is no
-- number is left out.
putOn :: Weights -> ShapeEdit -> ShapeEdit
putOn weights st
  | next == seNow st = st
  | otherwise        = step st next
  where
    good = IM.filter (\w -> not (isNaN w || isInfinite w)) (IM.intersection weights (seNow st))
    next = IM.union good (seNow st)

-- | Put these sliders back to the saved numbers, as one step.
resetIds :: [Int] -> ShapeEdit -> ShapeEdit
resetIds pids st
  | next == seNow st = st
  | otherwise        = step st next
  where
    back = IM.fromList [(k, w) | k <- pids, Just w <- [IM.lookup k (seSaved st)]]
    next = IM.union back (seNow st)

-- | "Undo all". It is a step like any other, so Undo takes it back.
resetAll :: ShapeEdit -> ShapeEdit
resetAll st = resetIds (IM.keys (seSaved st)) st

undo, redo :: ShapeEdit -> ShapeEdit
undo st = case seUndo st of
  (before : older) -> (redraw st before) { seUndo = older, seRedo = seNow st : seRedo st, seDrag = Nothing }
  []               -> st
redo st = case seRedo st of
  (after : later) -> (redraw st after) { seRedo = later, seUndo = seNow st : seUndo st, seDrag = Nothing }
  []              -> st

setHoldBefore :: Bool -> ShapeEdit -> ShapeEdit
setHoldBefore on st
  | on == seHold st = st
  | otherwise       = st { seHold = on, seSerial = seSerial st + 1 }

-- | A new step: what is on screen now goes to the undo list.
step :: ShapeEdit -> Weights -> ShapeEdit
step st next = (redraw st next)
  { seUndo = take undoLimit (seNow st : seUndo st), seRedo = [], seDrag = Nothing }

redraw :: ShapeEdit -> Weights -> ShapeEdit
redraw st next = st { seNow = next, seSerial = seSerial st + 1 }

-- ---------------------------------------------------------------------------
-- What the server says
-- ---------------------------------------------------------------------------

-- | The server holds these weights now, because we saved them. The undo list stays: going back after a
-- save makes the older numbers a new, unsaved change.
markSaved :: Weights -> ShapeEdit -> ShapeEdit
markSaved = markSavedBy IM.empty

-- | The same while that save still runs. The first weights are the changes it took along: see 'onto'.
markSavedBy :: Weights -> Weights -> ShapeEdit -> ShapeEdit
markSavedBy sent held st = onto sent (IM.union (IM.intersection held (seSaved st)) (seSaved st)) st

-- | The server has new numbers for the shape that is being changed: it shows our own save before the save has ended, or
-- after an end that could not say it. A change it does not show stays, on top of them. For another shape there is
-- 'openEdit': the changes of one never go onto the other.
rebaseOn :: Weights -> ShapeEdit -> ShapeEdit
rebaseOn = rebaseOnBy IM.empty

-- | The same while a save still runs. The first weights are the changes it took along: see 'onto'.
rebaseOnBy :: Weights -> Weights -> ShapeEdit -> ShapeEdit
rebaseOnBy sent held = onto sent (completeWeights held)

-- | SAVED is this from now on, and what is no change goes along. A slider is not changed when it stands at its old saved
-- number, or within one byte step of the new one: the server's bytes and the text of a shape say the same number in two
-- ways, and the sliders began with the bytes. In the steps of both lists a slider goes along where it stands as it does
-- now. Any other number there is one the person had before, and Undo brings back exactly that.
--
-- SENT is what a running save took along. A slider of it that stands at its old saved number was put back since then. It
-- is not an untouched one: it stays where the person wants it, and that is a change now.
onto :: Weights -> Weights -> ShapeEdit -> ShapeEdit
onto sent saved st = st
  { seSaved = saved, seNow = now, seUndo = map along (seUndo st), seRedo = map along (seRedo st)
  , seDrag = Nothing, seSerial = seSerial st + 1 }
  where
    now = IM.mapWithKey settled (seNow st)
    settled k w = case IM.lookup k saved of
      Just s | near k s w || (IM.lookup k (seSaved st) == Just w && IM.notMember k sent) -> s
      _                                                                                  -> w
    along = IM.mapWithKey (\k w -> if IM.lookup k (seNow st) == Just w then IM.findWithDefault w k now else w)

-- ---------------------------------------------------------------------------
-- What goes out
-- ---------------------------------------------------------------------------

-- | The parameter ids in the order an AvatarAppearance message carries their bytes.
wireIds :: [Int]
wireIds = sort (map vpId wireVisualParams)

-- | The bytes our own avatar is drawn from while the window is open: the server's last answer, with every
-- slider that says something else put in. Going by the server's bytes and not by the saved weights keeps
-- the new body on screen between a save and the server's answer to it.
previewBytes :: ShapeEdit -> [Word8] -> [Word8]
previewBytes st server = zipWith pick (map Just wireIds ++ repeat Nothing) server
  where
    shown = if seHold st then seSaved st else seNow st
    pick (Just pid) b
      | Just p <- shapeParam pid, Just w <- IM.lookup pid shown, not (sameByte (toWireByte p w) b) = toWireByte p w
    pick _ b = b

-- | Do the numbers in the server's answer fit these weights? An answer without a byte for one of the
-- sliders doesn't. A yes alone is not enough for the words "everyone sees it now": a change of one whole
-- number can be one step here, so the caller also needs the answer to be newer than the save.
shownByServer :: Weights -> [Word8] -> Bool
shownByServer ws server = all agrees (IM.toList ws)
  where
    byId = IM.fromList (zip wireIds server)
    agrees (pid, w) = case shapeParam pid of
      Just p | pid `elem` wireIds -> maybe False (sameByte (toWireByte p w)) (IM.lookup pid byId)
      _                           -> True

-- | Does the second hold every number of the first, up to that rounding? Two shapes with the same numbers are one shape.
sameNumbers :: Weights -> Weights -> Bool
sameNumbers a b = and
  [ maybe False (sameByte (toWireByte p w) . toWireByte p) (IM.lookup pid b)
  | (pid, w) <- IM.toList a, Just p <- [shapeParam pid] ]

-- | How many sliders stand elsewhere in the text of a shape (the second) than here, by more than one byte step? A number
-- the text lacks is its default, and one beyond the range of its slider is the end of the range.
standElsewhere :: Weights -> Weights -> Int
standElsewhere here text = IM.size (IM.filterWithKey (\k w -> maybe False (not . near k w) (IM.lookup k there)) here)
  where there = completeWeights text

-- | Are these the same number of a slider, up to one byte step?
near :: Int -> Float -> Float -> Bool
near pid a b = maybe False (\p -> sameByte (toWireByte p a) (toWireByte p b)) (shapeParam pid)

-- | One step of 255 is rounding between two programs. A change of one whole number can be as small as that, so this alone
-- never tells that nobody has moved a slider.
sameByte :: Word8 -> Word8 -> Bool
sameByte a b = max a b - min a b <= 1
