{-# LANGUAGE PatternSynonyms #-}
-- | Viewer.Avatar.SaveShape (lane-AVATAR, 2026-12-22): save the numbers of the avatar window in a shape without
-- ever losing one.
--
-- There are two jobs. 'SaveAsNew' makes a new shape beside the worn one, gives it the numbers and puts it on.
-- 'SaveInWorn' gives the numbers to the worn shape itself.
--
-- The rules:
--
-- * Nothing is deleted, moved or renamed here. When a step fails, everything the person had is still there and
--   still worn. All that can be left over is one new shape that is not worn yet, and then the last sentence
--   names it.
-- * The answer to a write is not believed. The server is read again, and the read decides: a shape is saved when
--   its own record shows the new asset id, it is worn when the outfit folder links it, and everyone sees it when
--   the server's AvatarAppearance shows the numbers and was made from an outfit that has them.
-- * The changes go only onto the shape they were made on. When the text of the worn one says something else in many
--   sliders than the window, the server has not shown that shape yet, and nothing is written.
-- * Before the worn shape itself gets new numbers, its text goes into a file on this computer. Without that file
--   there is no save, and the end names it: Second Life can't give the old numbers back.
-- * A copy is asked for once. A request that seems lost may still be carried out, and a second one would make a
--   second shape. Putting the numbers into an item and wearing it may be asked for twice, because the second
--   request changes nothing when the first one got through, and only after a read that shows it did not.
-- * Every wait ends. Every effect may fail, throw, answer late or never come back.
--
-- The order of the steps is that of Linden's viewer, commit 7cf7086a: indra/newview/llagentwearables.cpp
-- (saveWearable, saveWearableAs) and indra/newview/llpaneleditwearable.cpp (saveChanges).
-- Copyright (C) 2010, Linden Research, Inc., LGPL 2.1.
--
-- Threads: 'startSave' does everything on a worker thread of its own, for minutes if need be. Closing the window
-- does not stop a save, and its end waits in the 'Saver'. The render thread only reads one IORef ('viewSave');
-- what is in it was forced by the thread that wrote it (PIN class FREE, no frame work).
module Viewer.Avatar.SaveShape
  ( -- * What to save
    SaveJob(..)
  , SaveKind(..)
  , cleanShapeName
  , notAllowed
    -- * What a save needs
  , SaveEffects(..)
  , Outfit(..)
  , wornShapes
  , Shown(..)
    -- * What comes out
  , SaveStep(..)
  , stepsOf
  , stepText
  , SaveEnd(..)
  , SaveResult(..)
  , SavedShape(..)
    -- * One save at a time
  , Saver
  , SaveView(..)
  , newSaver
  , startSave
  , viewSave
  , forgetSave
    -- * The save itself
  , saveShape
  , saveShapeScaled
    -- * For the log
  , numbersLine
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeAsyncException, SomeException, evaluate, fromException, throwIO, try)
import Control.Monad (void, when)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B8
import Data.Char (isControl, isSpace, toLower)
import Data.IORef (IORef, newIORef, readIORef)
import qualified Data.IntMap.Strict as IM
import Data.List (dropWhileEnd, find, intercalate, isPrefixOf, nub)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Word (Word8)
import System.Timeout (timeout)

import LLAppearance.WearableType (EWearableType(WT_SHAPE))
import LLCommon.UUID (LLUUID, isNull, nullUUID, uuidToString)
import LLMessage.DBStrings (pattern DB_INV_ITEM_NAME_STR_LEN)
import Viewer.Avatar.ShapeEdit (Weights, shownByServer, standElsewhere)
import Viewer.Avatar.Wearable
  (formatWeight, parseWearable, printWearable, setWearableName, setWearableParams, wearableParams, wearableType)
import Viewer.CofWriter (CofRec(..), bodyPartSlot, cofRecords, slotLinks)
import Viewer.HttpErrorText (showHttpError)
import Viewer.Inventory (InventoryItem(..))
import Viewer.StrictPublish (atomicModifyIORefForced, atomicModifyIORefForced_, atomicWriteIORefForced)

-- ---------------------------------------------------------------------------
-- What to save
-- ---------------------------------------------------------------------------

data SaveKind
  = SaveAsNew !String   -- ^ A new shape with this name. The worn one stays as it is.
  | SaveInWorn          -- ^ The worn shape itself.
  deriving (Eq, Show)

data SaveJob = SaveJob
  { jobKind    :: !SaveKind
  , jobShape   :: !(Maybe LLUUID)
    -- ^ The item whose numbers the window shows. When it is no longer worn, nothing is saved.
  , jobNumbers :: !Weights
    -- ^ The numbers to write, by parameter id: the sliders that were moved, and the numbers they drive. Every
    -- other line of the shape's text stays as it is.
  } deriving (Eq, Show)

-- | A name as it goes out: control characters and "|" become spaces, because the text of a shape breaks on them,
-- spaces at both ends go, and at most 63 bytes stay (DB_INV_ITEM_NAME_STR_LEN), never half a character. Left when
-- nothing is left of it.
cleanShapeName :: String -> Either String String
cleanShapeName typed
  | null name = Left "the new shape needs a name"
  | otherwise = Right name
  where
    name = trimmed (cut (fromIntegral DB_INV_ITEM_NAME_STR_LEN) (trimmed (map plain typed)))
    plain c = if isControl c || c == '|' then ' ' else c
    trimmed = dropWhileEnd isSpace . dropWhile isSpace
    cut :: Int -> String -> String
    cut room (c : cs) | utf8Size c <= room = c : cut (room - utf8Size c) cs
    cut _ _ = []

-- | The bytes of a character in UTF-8.
utf8Size :: Char -> Int
utf8Size c
  | c < '\x80'    = 1
  | c < '\x800'   = 2
  | c < '\x10000' = 3
  | otherwise     = 4

-- | Why this shape can't be saved this way, or Nothing when it can. The window can grey its buttons with it.
notAllowed :: SaveKind -> InventoryItem -> Maybe String
notAllowed kind it
  | not (may 0x00004000) = Just "this shape can't be changed"                        -- PERM_MODIFY
  | SaveAsNew _ <- kind, not (may 0x00008000) = Just "this shape can't be copied"    -- PERM_COPY
  | otherwise = Nothing
  where may right = iiPermOwner it .&. right /= 0

-- ---------------------------------------------------------------------------
-- What a save needs
-- ---------------------------------------------------------------------------

-- | The outside world of a save. A Left is a reason for the log; only the one of 'fxUpload' is read by the person.
-- The functions must use the capabilities of the moment they are called in, because a teleport changes them.
data SaveEffects = SaveEffects
  { fxReadOutfit :: !(IO (Either String Outfit))
    -- ^ Read the Current Outfit folder from the server.
  , fxReadFolder :: !(LLUUID -> IO (Either String [InventoryItem]))
    -- ^ Read the items of one inventory folder from the server.
  , fxReadText   :: !(LLUUID -> IO (Either String ByteString))
    -- ^ The text of a body part, by its asset id.
  , fxKeepOld    :: !(InventoryItem -> ByteString -> IO (Either String FilePath))
    -- ^ Write the text a shape has now into a file on this computer. Right is the full name of the file, and only
    -- after the file was read back and holds this text.
  , fxNewId      :: !(IO LLUUID)
    -- ^ A new random id for an upload.
  , fxUpload     :: !(LLUUID -> ByteString -> IO (Either String LLUUID))
    -- ^ Store a text under such an id. Right is the asset id it has from now on.
  , fxCopyItem   :: !(InventoryItem -> String -> IO (Either String ()))
    -- ^ Ask for a copy of an item, in the same folder, under a new name.
  , fxSetAsset   :: !(LLUUID -> LLUUID -> IO (Either String ()))
    -- ^ Item id, upload id: the item gets the asset of that upload, and nothing else about it changes.
  , fxWear       :: !(InventoryItem -> IO (Either String ()))
    -- ^ Put a shape on: its link goes into the outfit first, then the old one goes out, then comes the bake.
  , fxBakeAgain  :: !(InventoryItem -> IO (Either String ()))
    -- ^ The worn shape has new numbers: make the server look at it again. The outfit's version has to go up for
    -- that, so Linden's viewer links the same shape anew (llpaneleditwearable.cpp:1127-1144). It must do nothing
    -- when the outfit no longer links this shape.
  , fxShown      :: !(IO (Maybe Shown))
    -- ^ The newest AvatarAppearance of our own avatar. This is no request, only what has come in.
  , fxSameLogin  :: !(IO Bool)
    -- ^ Are we still in the login the save began in? It is asked before every write.
  , fxSleep      :: !(Double -> IO ())
    -- ^ Wait so many seconds.
  , fxStep       :: !(SaveStep -> IO ())
    -- ^ A step begins.
  , fxLog        :: !(String -> IO ())
    -- ^ One line for the log.
  }

-- | One fresh read of the Current Outfit folder.
data Outfit = Outfit
  { ofFolder  :: !LLUUID
  , ofItems   :: ![InventoryItem]   -- ^ Its links, and beside them the items they point at, as the server sends them.
  , ofVersion :: !(Maybe Int)       -- ^ The folder's version, asked for after the items and not before.
  }

-- | One AvatarAppearance of our own avatar.
data Shown = Shown
  { shVersion :: !Int        -- ^ Its CofVersion: the version of the outfit it was made from.
  , shBytes   :: ![Word8]    -- ^ Its slider bytes, in the order of the message.
  } deriving (Eq, Show)

-- | The shapes an outfit links, each once. It should be exactly one.
wornShapes :: Outfit -> [InventoryItem]
wornShapes o =
  [ it | target <- nub (map crTarget (slotLinks (cofRecords (ofFolder o) (ofItems o)) WT_SHAPE))
       , Just it <- [itemById target (ofItems o)] ]

itemById :: LLUUID -> [InventoryItem] -> Maybe InventoryItem
itemById wanted = find ((== wanted) . iiItemId)

-- ---------------------------------------------------------------------------
-- What comes out
-- ---------------------------------------------------------------------------

data SaveStep
  = StepLook    -- ^ Read the worn shape.
  | StepSend    -- ^ Store the new text.
  | StepCopy    -- ^ Make the new item.
  | StepWrite   -- ^ Give the item the new text.
  | StepWear    -- ^ Put the new item on.
  | StepShow    -- ^ Wait for the server's own answer. The shape is saved by now.
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The steps of a save, in order.
stepsOf :: SaveKind -> [SaveStep]
stepsOf kind = case kind of
  SaveAsNew _ -> [minBound .. maxBound]
  SaveInWorn  -> [StepLook, StepSend, StepWrite, StepShow]

-- | A step in the words of the small progress line.
stepText :: SaveStep -> String
stepText s = case s of
  StepLook  -> "Looking at your shape"
  StepSend  -> "Sending the new numbers"
  StepCopy  -> "Making the new shape"
  StepWrite -> "Putting the numbers in"
  StepWear  -> "Putting it on"
  StepShow  -> "Saved. Waiting until everyone sees it"

data SaveEnd = SaveEnd
  { endResult :: !SaveResult
  , endText   :: !String               -- ^ What exists now, for the person to read.
  , endShape  :: !(Maybe SavedShape)
    -- ^ The shape that holds the numbers: the one the changes were made on, or the new one that is worn in its place.
    -- They are no changes any more, and the window marks them as saved with 'ssNumbers'. After 'SavedNotWorn' somebody
    -- wears another shape than this one. Nothing = the changes stay unsaved.
  } deriving (Eq, Show)

data SaveResult
  = SavedAndShown   -- ^ In the worn shape, and the server's own answer shows it.
  | SavedNotShown   -- ^ In the worn shape. The server's answer did not come in time.
  | SavedNotWorn    -- ^ In a shape that is not worn, or that we could not see worn.
  | NotSaved        -- ^ In no shape. The text says so when a plain copy was left over.
  | NotSure         -- ^ They were sent, and no look at the item showed them there.
  deriving (Eq, Show)

data SavedShape = SavedShape
  { ssItem    :: !LLUUID
  , ssName    :: !String
  , ssNumbers :: !Weights   -- ^ Every number of its text.
  } deriving (Eq, Show)

-- | An end before anything was sent that could change the inventory.
refused :: String -> SaveEnd
refused why = SaveEnd NotSaved ("Not saved: " ++ inSentence why ++ ". Nothing was changed.") Nothing
  where
    inSentence s | any (`isPrefixOf` s) ["Second Life", "OpenGirl"] = s
    inSentence (c : cs) = toLower c : cs
    inSentence [] = []

noAnswer, loggedOut :: String
noAnswer  = "Second Life did not answer"
loggedOut = "you were logged out"

quoted :: String -> String
quoted s = "\"" ++ s ++ "\""

listed :: [String] -> String
listed = intercalate " and " . map quoted

stillWearing :: [String] -> String
stillWearing names = "You are still wearing " ++ listed names ++ "."

-- | The numbers are in the worn shape. Has the server shown them?
wornEnd :: Bool -> String -> NewText -> InventoryItem -> SaveEnd
wornEnd seen start text it = SaveEnd
  { endResult = if seen then SavedAndShown else SavedNotShown
  , endText   = start ++ (if seen then " Everyone sees it now." else " The server has not shown it yet.")
  , endShape  = Just (savedShape text it)
  }

savedShape :: NewText -> InventoryItem -> SavedShape
savedShape text it = SavedShape { ssItem = iiItemId it, ssName = iiName it, ssNumbers = ntNumbers text }

-- | Everything an end holds, evaluated.
forceEnd :: SaveEnd -> ()
forceEnd end = forceText (endText end) `seq` maybe () (forceText . ssName) (endShape end)

forceText :: String -> ()
forceText = foldr seq ()

-- ---------------------------------------------------------------------------
-- One save at a time
-- ---------------------------------------------------------------------------

-- | Where the save of this program stands. Make one when the program starts and keep it: a window that is closed
-- and opened again must find the save that is still under way.
newtype Saver = Saver (IORef SaveView)

data SaveView
  = SaveIdle
  | SaveRunning !SaveStep
  | SaveEnded !SaveEnd
  deriving (Eq, Show)

newSaver :: IO Saver
newSaver = Saver <$> newIORef SaveIdle

-- | Begin a save on a thread of its own. The weights are the saved numbers of the window, the ones its changes were made
-- on. False = one is running, and this call did nothing.
startSave :: Saver -> SaveEffects -> Weights -> SaveJob -> IO Bool
startSave (Saver ref) fx madeOn job = do
  _ <- evaluate (forceJob (jobKind job))
  free <- atomicModifyIORefForced ref $ \v -> case v of
    SaveRunning _ -> (v, False)
    _             -> (SaveRunning StepLook, True)
  when free $ void $ forkIO $ do
    r <- try (saveShapeScaled 1 fx { fxStep = \s -> put (SaveRunning s) >> fxStep fx s } madeOn job)
    put (SaveEnded (either broken id r))
  pure free
  where
    put = atomicWriteIORefForced ref
    forceJob kind = case kind of
      SaveAsNew name -> forceText name
      SaveInWorn     -> ()
    broken :: SomeException -> SaveEnd
    broken _ = SaveEnd NotSure "OpenGirl ran into an error, so we can't say if your shape was saved." Nothing

viewSave :: Saver -> IO SaveView
viewSave (Saver ref) = readIORef ref

-- | The person has read the end. A running save is not touched.
forgetSave :: Saver -> IO ()
forgetSave (Saver ref) = atomicModifyIORefForced_ ref $ \v -> case v of
  SaveEnded _ -> SaveIdle
  _           -> v

-- ---------------------------------------------------------------------------
-- The save itself
-- ---------------------------------------------------------------------------

-- | Seconds before each new look at the server: after a read that failed, for the copy, for the numbers in the
-- item, for the link in the outfit. The last two are gone through twice at most.
readWaits, copyWaits, numberWaits, wearWaits :: [Double]
readWaits   = [2, 4]
copyWaits   = [1, 1, 2, 3, 4, 5, 6]
numberWaits = [0.5, 1.5, 3, 5]
wearWaits   = [1.5, 2, 3, 4, 6, 8]

-- | Our own appearance is looked at this often, for a minute.
showEverySecs :: Double
showEverySecs = 0.5

showLooks :: Int
showLooks = 120

-- | After this many looks without an answer (20 s) the server is asked once more to paint us.
askAgainAfter :: Int
askAgainAfter = 40

-- | After so many sliders that stand elsewhere in the text of the worn shape than in the window, it is not the shape the
-- changes were made on: the server has not shown it yet. Ten and not one, because two shapes differ in dozens, and a
-- wrong refusal would lock somebody out of saving.
strangeFrom :: Int
strangeFrom = 10

-- | Save, and wait until it is over. It blocks for minutes at worst; the window uses 'startSave'. Here no window says
-- what its sliders stood at, so nothing is compared with the worn shape.
saveShape :: SaveEffects -> SaveJob -> IO SaveEnd
saveShape fx = saveShapeScaled 1 fx IM.empty

-- | The time limit of every effect is multiplied by the first argument, for the tests. The weights are the saved numbers
-- of the window.
saveShapeScaled :: Double -> SaveEffects -> Weights -> SaveJob -> IO SaveEnd
saveShapeScaled scale effects madeOn job = do
  end <- case jobKind job of
    SaveInWorn      -> prepared Nothing (\worn _ -> saveInWorn fx worn)
    SaveAsNew typed -> case cleanShapeName typed of
      Left why   -> pure (refused why)
      Right name -> prepared (Just name) (saveAsNew fx name)
  _ <- evaluate (forceEnd end)
  fxLog fx ("end: " ++ show (endResult end) ++ ": " ++ endText end)
  pure end
  where
    fx = tamed scale effects
    prepared :: Maybe String -> (InventoryItem -> [LLUUID] -> NewText -> IO SaveEnd) -> IO SaveEnd
    prepared newName go =
      lookAtWorn fx job `andThen` \(worn, atStart) ->
      makeText fx madeOn job newName worn `andThen` \text ->
      go worn atStart text

infixr 1 `andThen`

-- | Go on with what a step found, or end with the end it came to.
andThen :: IO (Either SaveEnd a) -> (a -> IO SaveEnd) -> IO SaveEnd
andThen act next = act >>= either pure next

-- | A read that fails is tried again a little later.
patiently :: SaveEffects -> IO (Either String a) -> IO (Either String a)
patiently fx act = go readWaits
  where
    go waits = do
      r <- act
      case (r, waits) of
        (Left _, w : more) -> fxSleep fx w >> go more
        _                  -> pure r

-- | What stands before every write. A save must never go on in another login.
ifSameLogin :: SaveEffects -> IO a -> IO a -> IO a
ifSameLogin fx gone go = fxSameLogin fx >>= \same -> if same then go else gone

-- | Ask for a write. Its answer goes into the log and nowhere else.
asked :: SaveEffects -> String -> IO (Either String ()) -> IO ()
asked fx what act = act >>= \r -> fxLog fx (what ++ either (": no good answer, " ++) (const ": answered") r)

short :: LLUUID -> String
short = take 8 . uuidToString

-- | Numbers for the log, each as it stands in the text of a shape: "3 numbers: 33=.43 34=-1 682=1.2".
numbersLine :: Weights -> String
numbersLine ws = show (IM.size ws) ++ " numbers:"
  ++ concat [ ' ' : show k ++ "=" ++ B8.unpack (formatWeight v) | (k, v) <- IM.toList ws ]

-- | The worn shape as the server has it: its own record, from its own folder. That read also shows, before
-- anything is sent, that the folder can be read. With it the ids of every shape that is on now.
lookAtWorn :: SaveEffects -> SaveJob -> IO (Either SaveEnd (InventoryItem, [LLUUID]))
lookAtWorn fx job = do
  fxStep fx StepLook
  outfit <- patiently fx (fxReadOutfit fx)
  case outfit of
    Left _  -> stop noAnswer
    Right o -> case chosen (jobShape job) (wornShapes o) of
      Left why   -> stop why
      Right seen -> do
        rows <- patiently fx (fxReadFolder fx (iiParentId seen))
        case itemById (iiItemId seen) <$> rows of
          Left _         -> stop noAnswer
          Right Nothing  -> stop notFound
          Right (Just it) -> do
            fxLog fx ("worn shape: item " ++ short (iiItemId it) ++ ", asset " ++ short (iiAssetId it))
            maybe (pure (Right (it, map iiItemId (wornShapes o)))) stop (notAllowed (jobKind job) it)
  where
    stop = pure . Left . refused
    notFound = "we couldn't find the shape you are wearing"
    chosen _ [] = Left notFound
    chosen (Just wanted) shapes = maybe (Left "you are wearing another shape now") Right (itemById wanted shapes)
    chosen Nothing [it] = Right it
    chosen Nothing _ = Left "your outfit lists more than one shape. Wear the one you want to keep, then save again"

-- | The text to store.
data NewText = NewText
  { ntBytes   :: !ByteString
  , ntBefore  :: !ByteString   -- ^ The text of the worn shape as it is now.
  , ntIsNew   :: !Bool      -- ^ False = the shape's own text says all of this already.
  , ntNumbers :: !Weights   -- ^ Every number in it.
  , ntWanted  :: !Weights   -- ^ The numbers of the job as they stand in it, with two decimals.
  }

-- | The worn shape's own text with the new numbers in it, and the new name.
makeText :: SaveEffects -> Weights -> SaveJob -> Maybe String -> InventoryItem -> IO (Either SaveEnd NewText)
makeText fx madeOn job newName worn = do
  got <- if isNull (iiAssetId worn)
           then pure (Left "the item names no asset")
           else patiently fx (fxReadText fx (iiAssetId worn))
  case (,) <$> got <*> (got >>= parseWearable) of
    Left why -> fxLog fx ("text of the worn shape: " ++ why) >> stop unreadable
    Right (text, old)
      | wearableType old /= fromEnum WT_SHAPE -> stop unreadable
      | elsewhere >= strangeFrom              -> do
          fxLog fx (show elsewhere ++ " sliders stand elsewhere in the text of the worn shape")
          stop notShown
      | not fits                              -> stop "these numbers don't fit into a shape"
      | otherwise -> pure $ Right NewText
          { ntBytes   = printWearable new
          , ntBefore  = text
          , ntIsNew   = printWearable new /= text
          , ntNumbers = numbers
          , ntWanted  = IM.intersection numbers (jobNumbers job)
          }
      where
        elsewhere = standElsewhere madeOn (wearableParams old)
        named   = maybe old (\name -> setWearableName (plainBytes name) old) newName
        new     = setWearableParams (jobNumbers job) named
        numbers = wearableParams new
        -- An edit that can't be made leaves the text as it was and says nothing, so look for every number.
        fits    = and [ maybe False (\w -> abs (w - v) <= 0.0051) (IM.lookup k numbers)
                      | (k, v) <- IM.toList (jobNumbers job) ]
  where
    stop = pure . Left . refused
    unreadable = "we couldn't read " ++ quoted (iiName worn)
    notShown = "these sliders still belong to the shape you wore before. Wait until you see the new one on yourself,"
               ++ " then save again"
    plainBytes = B8.pack . map (\c -> if c > '~' then ' ' else c)

-- | An upload that worked. The item is given the upload's id and has to show the asset id afterwards.
data Stored = Stored
  { stUpload :: !LLUUID
  , stAsset  :: !LLUUID
  }

-- | The numbers the worn shape has now go into a file, before anything is sent.
keepOld :: SaveEffects -> InventoryItem -> NewText -> IO (Either SaveEnd FilePath)
keepOld fx worn text = do
  kept <- fxKeepOld fx worn (ntBefore text)
  case kept of
    Right file -> do
      fxLog fx ("the numbers it has now are in " ++ file)
      pure (Right file)
    Left why -> do
      fxLog fx ("no file for the numbers it has now: " ++ why)
      ifSameLogin fx (stop loggedOut) (stop "OpenGirl couldn't write the old numbers into a file on this computer")
  where stop = pure . Left . refused

store :: SaveEffects -> NewText -> IO (Either SaveEnd Stored)
store fx text = do
  fxStep fx StepSend
  ifSameLogin fx (pure (Left (refused loggedOut))) $ do
    fxLog fx ("sending " ++ numbersLine (ntNumbers text))
    upload <- fxNewId fx
    result <- if isNull upload
                then pure (Left "OpenGirl made no id for this save")
                else fxUpload fx upload (ntBytes text)
    case result of
      Right asset | not (isNull asset) -> do
        fxLog fx ("stored as asset " ++ short asset)
        pure (Right (Stored upload asset))
      Right _  -> pure (Left (refused noAnswer))
      Left why -> pure (Left (refused why))

-- | The worn shape once more, right before the first write, and everything in its folder. Another viewer may have
-- changed the shape since its text was read.
stillTheSame :: SaveEffects -> InventoryItem -> IO (Either SaveEnd (InventoryItem, [InventoryItem]))
stillTheSame fx worn = do
  rows <- patiently fx (fxReadFolder fx (iiParentId worn))
  pure $ case (,) <$> rows <*> (itemById (iiItemId worn) <$> rows) of
    Left _ -> Left (refused noAnswer)
    Right (all_, Just now) | iiAssetId now == iiAssetId worn -> Right (now, all_)
    Right _ -> Left (refused (quoted (iiName worn) ++ " is not the same as a moment ago"))

-- | The new item, as long as it is only a copy. It is found by what the folder did not hold before.
makeCopy :: SaveEffects -> String -> InventoryItem -> IO (Either SaveEnd InventoryItem)
makeCopy fx name worn = do
  fxStep fx StepCopy
  begin <- stillTheSame fx worn
  case begin of
    Left end -> pure (Left end)
    Right (source, rows) -> ifSameLogin fx (pure (Left (refused loggedOut))) $ do
      asked fx ("copy of item " ++ short (iiItemId source)) (fxCopyItem fx source name)
      look source (Set.fromList (map iiItemId rows)) stopped copyWaits
  where
    stopped = "Second Life stopped answering"
    look _ _ why [] = do
      wearing <- wearLine fx
      pure (Left (SaveEnd NotSaved ("Not saved: " ++ why ++ ". " ++ wearing ++ " If " ++ quoted name
                                    ++ " still turns up, it is only a copy of " ++ quoted (iiName worn) ++ ".") Nothing))
    look source known _ (w : more) = do
      fxSleep fx w
      rows <- fxReadFolder fx (iiParentId source)
      case filter (isCopyOf source name known) <$> rows of
        Left _     -> look source known stopped more
        Right []   -> look source known "the new shape did not arrive in your inventory" more
        Right [it] -> do
          fxLog fx ("the copy is item " ++ short (iiItemId it))
          pure (Right it)
        Right _    -> do
          wearing <- wearLine fx
          pure (Left (SaveEnd NotSaved ("Not saved: more than one new shape named " ++ quoted name
                                        ++ " came up, so we stopped. They are only copies of " ++ quoted (iiName worn)
                                        ++ ". " ++ wearing) Nothing))

-- | Is this the copy we asked for? It was not in the folder before, it is a shape, it still has the very asset of
-- the original, and its name is ours. The server may write some signs of a name in its own way, so only the plain
-- ones are compared.
isCopyOf :: InventoryItem -> String -> Set.Set LLUUID -> InventoryItem -> Bool
isCopyOf source name known it =
  Set.notMember (iiItemId it) known
    && bodyPartSlot it == Just WT_SHAPE
    && iiAssetId it == iiAssetId source
    && iiParentId it == iiParentId source
    && plain (iiName it) == plain name
  where plain = filter (\c -> c > ' ' && c <= '~' && c /= '?')

-- | Does the item hold the uploaded text?
data Proof
  = Holds !InventoryItem      -- ^ Its record shows the new asset id.
  | StillOld !InventoryItem   -- ^ The last look showed the old one.
  | CantTell !String          -- ^ The last look showed neither, and why.
  | NotAsked                  -- ^ The login was gone, so nothing was sent.

putNumbers :: SaveEffects -> InventoryItem -> Stored -> IO Proof
putNumbers fx item stored = go 2 NotAsked
  where
    go :: Int -> Proof -> IO Proof
    go n seen
      | n <= 0    = pure seen
      | otherwise = ifSameLogin fx (pure seen) $ do
          asked fx ("numbers into item " ++ short (iiItemId item)) (fxSetAsset fx (iiItemId item) (stUpload stored))
          now <- look (CantTell stopped) numberWaits
          case now of
            StillOld _ -> go (n - 1) now
            _          -> pure now
    look seen [] = pure seen
    look _ (w : more) = do
      fxSleep fx w
      rows <- fxReadFolder fx (iiParentId item)
      case itemById (iiItemId item) <$> rows of
        Left _        -> look (CantTell stopped) more
        Right Nothing -> look (CantTell "because it is no longer in its folder.") more
        Right (Just it)
          | iiAssetId it == stAsset stored  -> pure (Holds it)
          | iiAssetId it == iiAssetId item  -> look (StillOld it) more
          | otherwise -> look (CantTell "because another viewer changed it at the same moment.") more
    stopped = "because Second Life stopped answering. It has either the old or the new numbers."

unsure :: InventoryItem -> String -> String
unsure it why = "We couldn't check if " ++ quoted (iiName it) ++ " was saved, " ++ why

-- | The numbers were sent, and the last look showed the item without them. A request we heard nothing good of can still be
-- done after that look, so "not saved" would be a promise nobody can keep.
mayArrive :: InventoryItem -> String -> String
mayArrive it was = "We couldn't confirm that " ++ quoted (iiName it) ++ " was saved: the last time we looked, " ++ was
                   ++ ", but the new numbers may still arrive."

-- | What a save that never got as far as wearing says about the outfit.
wearLine :: SaveEffects -> IO String
wearLine fx = do
  outfit <- patiently fx (fxReadOutfit fx)
  pure $ case map iiName . wornShapes <$> outfit of
    Right names@(_ : _) -> stillWearing names
    _                   -> "What you wear was not changed."

saveAsNew :: SaveEffects -> String -> InventoryItem -> [LLUUID] -> NewText -> IO SaveEnd
saveAsNew fx name worn atStart text =
  store fx text `andThen` \stored ->
  makeCopy fx name worn `andThen` \copy -> do
    fxStep fx StepWrite
    proof <- putNumbers fx copy stored
    case proof of
      Holds saved  -> wearNew fx atStart text saved
      StillOld it  -> notSure (mayArrive it ("it was only a copy of " ++ quoted (iiName worn)))
      CantTell why -> notSure (unsure copy why)
      NotAsked     -> do     -- nothing was sent to the copy
        wearing <- wearLine fx
        pure (SaveEnd NotSaved ("Not saved: " ++ loggedOut ++ ". " ++ quoted (iiName copy) ++ " is in your inventory, but so"
                                ++ " far it is only a copy of " ++ quoted (iiName worn) ++ ". " ++ wearing) Nothing)
  where
    notSure said = do
      wearing <- wearLine fx
      pure (SaveEnd NotSure (said ++ " " ++ wearing) Nothing)

-- | What the outfit folder says about the new shape.
data Worn
  = WornNow !InventoryItem ![String] !(Maybe Int)
    -- ^ It is linked: its record, the names of other shapes that are linked too, the version of the outfit.
  | WornNot ![String]   -- ^ It is not: the names of the shapes that are.
  | WornOther           -- ^ Somebody has put on another shape since the save began, and that one stays on.
  | WornUnread          -- ^ The last look failed.

-- | Put the new shape on, unless somebody has put on another one since the save began: that one stays on, as in
-- 'showAgain'. The ids are those of the shapes that were on when it began.
wearNew :: SaveEffects -> [LLUUID] -> NewText -> InventoryItem -> IO SaveEnd
wearNew fx atStart text saved = do
  fxStep fx StepWear
  before <- fxShown fx
  outfit <- fxReadOutfit fx
  worn <- if either (const False) (anotherThan known) outfit then pure WornOther else putOn fx known saved
  case worn of
    WornOther -> notWorn ". You put on another shape in the meantime, and that one stays on."
    WornNow it others version -> do
      seen <- everyoneSees fx it before version (ntWanted text)
      let end  = wornEnd seen ("Saved as " ++ quoted (iiName it) ++ ".") text it
          also = if null others then "" else " Your outfit still lists " ++ listed others ++ " too."
      pure end { endText = endText end ++ also }
    WornNot others -> notWorn (", but we couldn't put it on." ++ concat [ ' ' : stillWearing others | not (null others) ])
    WornUnread     -> notWorn ". We couldn't check if you are wearing it."
  where
    known = iiItemId saved : atStart
    notWorn rest = pure (SaveEnd SavedNotWorn (inInventory ++ rest) Nothing)
    inInventory = "The new shape " ++ quoted (iiName saved) ++ " is in your inventory"

-- | Is a shape on that is none of these?
anotherThan :: [LLUUID] -> Outfit -> Bool
anotherThan known = any ((`notElem` known) . iiItemId) . wornShapes

-- | Ask to put it on, and look until it is on alone. A shape that is none of the known ones ends that at once: asking
-- again would take it off.
putOn :: SaveEffects -> [LLUUID] -> InventoryItem -> IO Worn
putOn fx known saved = go 2 (WornNot [])
  where
    go :: Int -> Worn -> IO Worn
    go n seen
      | n <= 0    = pure seen
      | otherwise = ifSameLogin fx (pure seen) $ do
          asked fx ("wear item " ++ short (iiItemId saved)) (fxWear fx saved)
          now <- look WornUnread wearWaits
          case now of
            WornNot _           -> go (n - 1) now
            WornNow _ (_ : _) _ -> go (n - 1) now   -- another shape is still linked: asking again takes it off
            _                   -> pure now
    look seen [] = pure seen
    look _ (w : more) = do
      fxSleep fx w
      outfit <- fxReadOutfit fx
      case outfit of
        Left _ -> look WornUnread more
        Right o
          | anotherThan known o   -> pure WornOther
          | linked && null others -> pure now
          | linked                -> look now more
          | otherwise             -> look (WornNot others) more
          where
            linked = any ((== iiItemId saved) . crTarget) (cofRecords (ofFolder o) (ofItems o))
            others = map iiName (filter ((/= iiItemId saved) . iiItemId) (wornShapes o))
            now    = WornNow (fromMaybe saved (itemById (iiItemId saved) (ofItems o))) others (ofVersion o)

-- | Wait for the server's own answer. The numbers alone prove nothing, because a small change fits the old answer
-- too. So the answer must be newer than the last one before the change, and made from an outfit that is at least
-- as new as the one that was read after it.
--
-- A request to paint us can get lost, and the server never does it by itself: without an answer it is asked once more.
everyoneSees :: SaveEffects -> InventoryItem -> Maybe Shown -> Maybe Int -> Weights -> IO Bool
everyoneSees fx worn before version numbers = fxStep fx StepShow >> go showLooks
  where
    go :: Int -> IO Bool
    go n = do
      now <- fxShown fx
      if maybe False proves now
        then pure True
        else if n <= 0 then pure False else do
          when (n == showLooks - askAgainAfter) (bakeAgain fx worn)
          fxSleep fx showEverySecs >> go (n - 1)
    proves s =
      (isJust before || isJust version)
        && all ((< shVersion s) . shVersion) before
        && all (<= shVersion s) version
        && shownByServer numbers (shBytes s)

saveInWorn :: SaveEffects -> InventoryItem -> NewText -> IO SaveEnd
saveInWorn fx worn text
  -- A save whose end nobody could see may have worked. Then only the bake is missing.
  | not (ntIsNew text) = fxShown fx >>= \before -> showAgain fx text before worn
  | otherwise = keepOld fx worn text `andThen` \file -> naming file <$> (
      store fx text `andThen` \stored ->
      stillTheSame fx worn `andThen` \(item, _) -> do
        fxStep fx StepWrite
        before <- fxShown fx
        proof <- putNumbers fx item stored
        case proof of
          Holds saved  -> showAgain fx text before saved
          NotAsked     -> pure (refused loggedOut)
          StillOld it  -> pure (SaveEnd NotSure (mayArrive it "it still had its old numbers") Nothing)
          CantTell why -> pure (SaveEnd NotSure (unsure item why) Nothing))
  where
    -- Not saved = nothing was sent to the shape. It is as it was, and nobody needs the file.
    naming file end
      | endResult end == NotSaved = end
      | otherwise = end { endText = endText end ++ " The numbers it had before are in this file: " ++ file }

-- | The worn shape has its numbers; now the server has to look at it again. The outfit is read first: somebody who
-- put on another shape in the meantime keeps that one.
showAgain :: SaveEffects -> NewText -> Maybe Shown -> InventoryItem -> IO SaveEnd
showAgain fx text before saved = do
  outfit <- patiently fx (fxReadOutfit fx)
  case isJust . itemById (iiItemId saved) . wornShapes <$> outfit of
    Left _      -> pure (wornEnd False "Saved." text saved)
    Right False -> pure (SaveEnd SavedNotWorn ("Saved in " ++ quoted (iiName saved)
                                               ++ ", but you are not wearing it any more.") (Just (savedShape text saved)))
    Right True  -> do
      bakeAgain fx saved
      after <- patiently fx (fxReadOutfit fx)
      seen <- everyoneSees fx saved before (either (const Nothing) ofVersion after) (ntWanted text)
      pure (wornEnd seen "Saved." text saved)

-- | Ask the server to paint us from the outfit once more. A shape that was taken off in the meantime stays off.
bakeAgain :: SaveEffects -> InventoryItem -> IO ()
bakeAgain fx worn = ifSameLogin fx (pure ()) $
  asked fx ("bake again with item " ++ short (iiItemId worn)) (fxBakeAgain fx worn)

-- ---------------------------------------------------------------------------
-- Effects that misbehave
-- ---------------------------------------------------------------------------

-- | The same effects with a time limit in seconds, and with a Left instead of an exception. Each one that talks to
-- the server runs on a thread of its own, because a network read that hangs can't be interrupted on Windows. What
-- such an effect still does after its time is up is for the next read to find out.
--
-- None of them is called in another login, not even a read: it would show what somebody else has and wears.
tamed :: Double -> SaveEffects -> SaveEffects
tamed scale fx = fx
  { fxReadOutfit = within 70 (fxReadOutfit fx)
  , fxReadFolder = within 40 . fxReadFolder fx
  , fxReadText   = within 40 . fxReadText fx
  , fxKeepOld    = \it text -> within 40 (fxKeepOld fx it text)
  , fxNewId      = orElse nullUUID (fxNewId fx)
  , fxUpload     = \upload text -> within 310 (fxUpload fx upload text)
  , fxCopyItem   = \item name -> within 10 (fxCopyItem fx item name)
  , fxSetAsset   = \item upload -> within 40 (fxSetAsset fx item upload)
  , fxWear       = within 60 . fxWear fx
  , fxBakeAgain  = within 60 . fxBakeAgain fx
  , fxShown      = inLogin Nothing (orElse Nothing (fxShown fx))
  , fxSameLogin  = same
  , fxStep       = orElse () . fxStep fx
  , fxLog        = say
  }
  where
    say = orElse () . fxLog fx
    same = orElse False (fxSameLogin fx)

    inLogin :: a -> IO a -> IO a
    inLogin gone act = same >>= \yes -> if yes then act else pure gone

    within :: Double -> IO (Either String a) -> IO (Either String a)
    within secs act = inLogin (Left loggedOut) $ do
      box <- newEmptyMVar
      _ <- forkIO (try act >>= putMVar box)
      came <- timeout (ceiling (secs * scale * 1000000)) (takeMVar box)
      case came of
        Just (Right r) -> pure r
        Just (Left e)  -> do
          say ("an effect threw: " ++ take 200 (showHttpError e))
          pure (Left "something went wrong inside OpenGirl")
        Nothing        -> do
          say "an effect did not come back in time"
          pure (Left noAnswer)

    orElse :: a -> IO a -> IO a
    orElse instead act = do
      r <- try act
      case r of
        Right x -> pure x
        Left e | isAsync e -> throwIO e
               | otherwise -> pure instead

    isAsync :: SomeException -> Bool
    isAsync e = isJust (fromException e :: Maybe SomeAsyncException)
