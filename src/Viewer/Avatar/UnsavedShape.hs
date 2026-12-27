{-# LANGUAGE OverloadedStrings #-}
-- | Viewer.Avatar.UnsavedShape (lane-AVATAR, 2026-12-22): the changes in "My avatar" that are not saved yet, as a file on
-- this computer, so they outlive a log-out and a crash. They belong to the shape they were made on, and the file says
-- which one that is by its numbers.
--
-- The text: a first line with the version; for every shape the line "shape" and one line for each of its sliders, the id
-- and the saved weight and, behind an arrow, the changed one; a last line with the count of those lines.
--
-- Threads: the pure part is FREE. 'readUnsaved' and 'writeUnsaved' wait for the disk, so each call has a thread of its
-- own (Viewer.GUI.AvatarEditor); the 'Keeper' says when it is time for one.
-- Test: app/UnsavedShapeSelftest.hs.
module Viewer.Avatar.UnsavedShape
  ( -- * The changes
    Unsaved(..)
  , unsavedOf
  , fitsShape
  , tidy
  , mostUnsaved
  , forceUnsaved
    -- * Their text
  , encodeUnsaved
  , decodeUnsaved
    -- * Their file
  , unsavedFile
  , readUnsaved
  , writeUnsaved
    -- * When it is read and written
  , Keeper(..)
  , Stand(..)
  , Wish(..)
  , Task(..)
  , newKeeper
  , wish
  , nextTask
  , fileSays
  , unsettled
  , keeps
  , timeToWrite
  , keepAfterSecs
  ) where

import Control.Exception (SomeException, evaluate, fromException, onException, try)
import Control.Monad (guard, mfilter)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as B8
import Data.Char (isDigit)
import qualified Data.IntMap.Strict as IM
import Data.List (partition)
import Data.Maybe (isJust)
import Data.Word (Word8)
import Numeric (readFloat, readSigned, showFFloat)
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (ioeGetErrorString, ioeGetLocation)

import LLCommon.UUID (LLUUID, uuidToString)
import Viewer.Avatar.ShapeEdit (ShapeEdit, Weights, changedWeights, sameNumbers, savedWeights, shownByServer)
import Viewer.Avatar.ShapeTable (ShapeParam(..), shapeParam, shapeParams)
import Viewer.DevRoot (userBaseDir)
import qualified Viewer.SafeFile as SafeFile

-- ---------------------------------------------------------------------------
-- The changes
-- ---------------------------------------------------------------------------

-- | The unsaved changes of one shape.
data Unsaved = Unsaved
  { unBase    :: !Weights   -- ^ The saved weight of every slider. The shape is known by them.
  , unChanges :: !Weights   -- ^ The changed sliders and no others.
  } deriving (Eq, Show)

-- | The changes on the sliders. Every weight is held to the range of its slider, because the reader takes no other: the
-- highest byte of Height reads as 2.0000002, and the text of a shape can hold any number.
unsavedOf :: ShapeEdit -> Unsaved
unsavedOf e = Unsaved (held (savedWeights e)) (held (changedWeights e))
  where held = IM.mapWithKey (\k w -> maybe w (\p -> max (spMin p) (min (spMax p) w)) (shapeParam k))

-- | Were the changes made on the shape in these slider bytes? A step of rounding is no difference, and a list that lacks
-- the byte of a slider never fits.
fitsShape :: Unsaved -> [Word8] -> Bool
fitsShape = shownByServer . unBase

-- | The file holds this many shapes at most.
mostUnsaved :: Int
mostUnsaved = 8

-- | Changes, newest first, as the file holds them: one entry for a shape, and none without a change. Of two entries for
-- the same shape the first takes in what only the second has.
tidy :: [Unsaved] -> [Unsaved]
tidy = take mostUnsaved . foldr put [] . filter (not . IM.null . unChanges)
  where
    put u rest = u { unChanges = IM.unions (map unChanges (u : same)) } : others
      where (same, others) = partition (sameNumbers (unBase u) . unBase) rest

-- | All of it evaluated, for another thread.
forceUnsaved :: [Unsaved] -> ()
forceUnsaved = foldr (\u rest -> numbers (unBase u) `seq` numbers (unChanges u) `seq` rest) ()
  where numbers = IM.foldr seq ()

-- ---------------------------------------------------------------------------
-- Their text
-- ---------------------------------------------------------------------------

firstLine, shapeLine :: ByteString
firstLine = "OpenGirl: changes of a shape that are not saved yet. Version 1."
shapeLine = "shape"

-- | Every change needs its slider in 'unBase', as 'unsavedOf' makes it.
encodeUnsaved :: [Unsaved] -> ByteString
encodeUnsaved us = B8.unlines ([firstLine] ++ concatMap shapeText us ++ [lastLine])
  where
    shapeText u = shapeLine : [ sliderLine k w (IM.lookup k (unChanges u)) | (k, w) <- IM.toList (unBase u) ]
    sliderLine k w changed = B8.pack (show k ++ " " ++ number w ++ maybe "" ((" -> " ++) . number) changed)
    lastLine = B8.pack ("end " ++ show (sum (map (IM.size . unBase) us)))
    -- As many digits as it takes to tell this Float from every other one.
    number w = showFFloat Nothing w ""

-- | The changes in such a text. Only the very text 'encodeUnsaved' writes is taken, so one that was cut short or edited
-- never counts with half of its changes. Neither is another version, a slider we don't know, a shape that lacks one, or
-- a weight outside the range of its slider.
decodeUnsaved :: ByteString -> Maybe [Unsaved]
decodeUnsaved text = case B8.lines text of
  first : rest | first == firstLine -> do
    us <- shapesIn rest
    guard (length us <= mostUnsaved && encodeUnsaved us == text)
    Just us
  _ -> Nothing
  where
    shapesIn ls = case ls of
      l : more | l == shapeLine -> do
        let (mine, rest) = span startsWithDigit more
        numbers <- mapM sliderIn mine
        let base = IM.fromList [ (k, w) | (k, w, _) <- numbers ]
        guard (IM.size base == length shapeParams)
        others <- shapesIn rest
        Just (Unsaved base (IM.fromList [ (k, w) | (k, _, Just w) <- numbers ]) : others)
      [_] -> Just []      -- the last line; the comparison with our own text looks at it
      _   -> Nothing
    startsWithDigit = maybe False (isDigit . fst) . B8.uncons

-- | The line of a slider: its id, the saved weight, and the changed one if it has one.
sliderIn :: ByteString -> Maybe (Int, Float, Maybe Float)
sliderIn line = case B8.words line of
  k : w : more -> do
    (i, behind) <- B8.readInt k
    guard (B.null behind)
    p <- shapeParam i
    let weight = mfilter (\v -> v >= spMin p && v <= spMax p) . numberIn
    saved <- weight w
    changed <- case more of
      []     -> Just Nothing
      [_, v] -> Just <$> weight v
      _      -> Nothing
    Just (i, saved, changed)
  _ -> Nothing

-- | A number as 'encodeUnsaved' writes it. The Float next to its digits is the one that was written.
numberIn :: ByteString -> Maybe Float
numberIn w
  | B.length w > 60 || B8.any (`B8.notElem` "-.0123456789") w = Nothing
  | otherwise = case readSigned readFloat (B8.unpack w) of
      [(v, "")] -> Just v
      _         -> Nothing

-- ---------------------------------------------------------------------------
-- Their file
-- ---------------------------------------------------------------------------

-- | The file of an account, beside the old numbers a save keeps (Viewer.Avatar.SaveWiring.keptShapes). The name is
-- evaluated here, because other threads use it.
unsavedFile :: LLUUID -> IO FilePath
unsavedFile agent = file <$ evaluate (length file)
  where file = userBaseDir </> "shapes" </> ("unsaved " ++ uuidToString agent ++ ".txt")

-- | What is in the file; no file means nothing. A text that is damaged or none of ours is put aside under another name:
-- in its place it would keep every later change out. Left = there is a file, and it can't be read or moved. It must not
-- be written over then.
readUnsaved :: FilePath -> IO (Either String [Unsaved])
readUnsaved file = caught (SafeFile.readStrictE file >>= understood)
  where
    understood got = case got of
      Right text                     -> maybe (Right [] <$ putAside) (pure . Right) (decodeUnsaved text)
      Left SafeFile.ReadAbsent       -> pure (Right [])
      Left (SafeFile.ReadFailed why) -> pure (Left why)
    putAside = do
      SafeFile.renameReplace file (file ++ ".unreadable")
      putStrLn "[AVKEEP] the text of the unsaved changes could not be understood; the file now ends in .unreadable"

-- | Put this into the file. It is written beside it first and then takes its place, so there is never half a file.
-- Nothing to keep = no file.
writeUnsaved :: FilePath -> [Unsaved] -> IO (Either String ())
writeUnsaved file us
  | null us   = caught (Right <$> SafeFile.removeIfExists file)
  | otherwise = caught $ do
      SafeFile.createDirectoryIfMissing (takeDirectory file)
      (SafeFile.writeStrict "unsaved shape" new (encodeUnsaved us) >> SafeFile.renameReplace new file)
        `onException` (try (SafeFile.removeIfExists new) :: IO (Either SomeException ()))
      pure (Right ())
  where new = file ++ ".new"

-- | An exception becomes a reason for the log, without the name of the file: our agent id is in it, and people send us
-- the log.
caught :: IO (Either String a) -> IO (Either String a)
caught act = either (Left . reason) id <$> try act
  where
    reason :: SomeException -> String
    reason e = case fromException e of
      Just io -> ioeGetLocation io ++ " (" ++ ioeGetErrorString io ++ ")"
      Nothing -> "an error in OpenGirl"

-- ---------------------------------------------------------------------------
-- When it is read and written
-- ---------------------------------------------------------------------------

-- | The file as the window knows it.
data Stand
  = Unread                          -- ^ Nobody has looked into it yet.
  | Reading
  | Holds ![Unsaved]                -- ^ This is in it.
  | Writing ![Unsaved] ![Unsaved]   -- ^ What was in it, and what a thread puts into it now.
  | LeftAlone                       -- ^ It is there and can't be read. Nothing is written over it in this session.
  deriving (Eq, Show)

-- | What the file has to hold and does not yet, and the time in seconds of the first change it lacks. Going by the first
-- one, every change is in the file two seconds later, also when more of them follow without a pause.
data Wish = Wish !Double ![Unsaved]
  deriving (Eq, Show)

data Keeper = Keeper
  { krStand  :: !Stand
  , krWish   :: !(Maybe Wish)
  , krFailed :: !Bool           -- ^ The last write went wrong.
  } deriving (Eq, Show)

newKeeper :: Keeper
newKeeper = Keeper { krStand = Unread, krWish = Nothing, krFailed = False }

keepAfterSecs :: Double
keepAfterSecs = 2

-- | Is it time to write? The arguments: is this the end of the program, the time now, the time of the first change that
-- is not in the file.
timeToWrite :: Bool -> Double -> Double -> Bool
timeToWrite ending now since = ending || now - since >= keepAfterSecs

-- | The window wants this in the file.
wish :: Double -> [Unsaved] -> Keeper -> Keeper
wish now wanted k
  | inHand == Just wanted = k { krWish = Nothing }
  | otherwise             = k { krWish = Just (Wish since wanted) }
  where
    since = case krWish k of
      Just (Wish t _) -> t
      Nothing         -> now
    inHand = case krStand k of
      Holds us     -> Just us
      Writing _ us -> Just us
      _            -> Nothing

data Task
  = ReadIt
  | WriteIt ![Unsaved]
  deriving (Eq, Show)

-- | What to do with the file now, and the keeper from then on. It is one thing at a time, and the first one is the read:
-- before it, a quick first change would take the place of what the file holds.
nextTask :: Bool -> Double -> Keeper -> Maybe (Task, Keeper)
nextTask ending now k = case (krStand k, krWish k) of
  (Unread, _) -> Just (ReadIt, k { krStand = Reading })
  (Holds old, Just (Wish since wanted)) | timeToWrite ending now since ->
    Just (WriteIt wanted, k { krStand = Writing old wanted, krWish = Nothing })
  _ -> Nothing

-- | How the read or the write has ended. Right = this is in the file now. A write that went wrong is tried again two
-- seconds later, with what is wanted by then.
fileSays :: Double -> Either String [Unsaved] -> Keeper -> Keeper
fileSays now said k = case (krStand k, said) of
  (Reading, Right us)      -> k { krStand = Holds us }
  (Reading, Left _)        -> k { krStand = LeftAlone }
  (Writing _ _, Right us)  -> k { krStand = Holds us, krFailed = False }
  (Writing old us, Left _) -> k { krStand = Holds old, krFailed = True, krWish = Just (Wish now (maybe us newer (krWish k))) }
  _                        -> k
  where newer (Wish _ wanted) = wanted

-- | Is there something to wait for?
unsettled :: Keeper -> Bool
unsettled k = case krStand k of
  Holds _   -> isJust (krWish k)
  LeftAlone -> False
  _         -> True

-- | Are unsaved changes kept on this computer, as far as we know?
keeps :: Keeper -> Bool
keeps k = krStand k /= LeftAlone && not (krFailed k)
