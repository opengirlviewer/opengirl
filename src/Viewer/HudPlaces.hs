-- | The places of dragged HUDs on disk, and the one-time change of the numbers in the old file.
--
-- Until 2026-12-23 every HUD was drawn around the MIDDLE of the window, whatever attachment point it hung on, and
-- @hud_positions.json@ held the way of a drag from there. Since then a HUD hangs on the corner of its point
-- ('Viewer.HudHit.hudCorner') and a drag counts from that corner, so a dragged HUD also moves along when the window
-- gets another size. These numbers have a file of their own, @hud_places.json@. The old file is read and never
-- written again: an older OpenGirl in the same folder goes on with it, and nothing can be changed twice.
--
-- A point that stands in the old file only is /waiting/. Its number is changed when its HUD is on the screen, because
-- that needs the shape of the window and the size of the HUD. Until then 'hudPlacesNow' gives drawing and clicking
-- the changed number for the window as it is right now. It is changed for good once the window and the HUDs on the
-- waiting points have stayed the same for 60 frames ('hudPlacesSettle'), or at once when somebody presses the mouse
-- on such a HUD ('hudPlacesTake'). A point whose HUD nobody wears goes on waiting, in the old file.
module Viewer.HudPlaces
  ( hudPlacesLoad
  , hudPlacesNow
  , hudPlacesSettle
  , hudPlacesTake
  , hudPlacesSave
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import qualified Data.ByteString.Char8 as BS8
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word8, Word32)
import Linear (M44)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Camera (Vec3)
import Viewer.HudHit (HudLayout(..), hudPlacesFromMiddle, hudRoots)
import Viewer.HudMove (decodeHudPositions, encodeHudPositions)
import Viewer.SceneTypes (SceneObject)
import qualified Viewer.SmallFileWriter as SFW

type Places = Map.Map Word8 (Float, Float)

data Waiting = Waiting
  { wtPlaces :: !Places                                    -- ^ the old numbers, counted from the middle
  , wtFolder :: !FilePath
  , wtLast   :: !(Maybe (HudLayout, Map.Map Word8 Int))    -- ^ the last frame: window, HUDs on the waiting points
  , wtFrames :: !Int                                       -- ^ for how many frames that has been the same
  }

{-# NOINLINE waitingRef #-}
waitingRef :: IORef Waiting
waitingRef = unsafePerformIO (newIORef (Waiting Map.empty "." Nothing 0))

-- | Read both files in this folder. No file, or one that can't be read = no drags.
{-# INLINE hudPlacesLoad #-}
hudPlacesLoad :: FilePath -> IO Places
hudPlacesLoad folder = do
  places <- readPlaces "hud_places.json"
  old    <- readPlaces "hud_positions.json"
  writeIORef waitingRef $! Waiting (old `Map.difference` places) folder Nothing 0
  pure places
  where
    readPlaces name = either unread (decodeHudPositions . BS8.unpack) <$> try (BS8.readFile (folder </> name))
    unread :: SomeException -> Places
    unread _ = Map.empty

-- | The drags, counted from the corners. Drawing and clicking both read them here.
{-# INLINE hudPlacesNow #-}
hudPlacesNow :: HudLayout
             -> Map.Map Word32 SceneObject                -- ^ objectsRaw
             -> [(SceneObject, M44 Float, Vec3, Float)]   -- ^ hudResolved
             -> IORef Places -> IO Places
hudPlacesNow hl objectsRaw hudRes placesRef = do
  places <- readIORef placesRef
  old    <- wtPlaces <$> readIORef waitingRef
  pure (if Map.null old then places else places `Map.union` hudPlacesFromMiddle hl objectsRaw hudRes old)

-- | Once per frame that shows HUDs (render thread): change the waiting numbers of the HUDs on the screen for good
-- after 60 equal frames. A window that is still being opened, or is minimized, does not count.
{-# INLINE hudPlacesSettle #-}
hudPlacesSettle :: HudLayout -> Map.Map Word32 SceneObject -> [(SceneObject, M44 Float, Vec3, Float)]
                -> IORef Places -> IO ()
hudPlacesSettle hl objectsRaw hudRes placesRef = do
  w <- readIORef waitingRef
  let here = Map.map length (hudRoots objectsRaw hudRes `Map.intersection` wtPlaces w)
  unless (Map.null (wtPlaces w) || Map.null here || hlWinW hl < 320 || hlWinH hl < 240) $
    if wtLast w /= Just (hl, here) then writeIORef waitingRef $! w { wtLast = Just (hl, here), wtFrames = 0 }
    else if wtFrames w < 60        then writeIORef waitingRef $! w { wtFrames = wtFrames w + 1 }
    else do
      change (const True) hl objectsRaw hudRes placesRef
      let file = wtFolder w </> "hud_places.json"
      readIORef placesRef >>= hudPlacesSave file
      putStrLn $ "[HUD-PLACES] " ++ show (Map.size here) ++ " saved HUD places now count from their corners (window "
              ++ show (round (hlWinW hl) :: Int) ++ "x" ++ show (round (hlWinH hl) :: Int) ++ ") and are in " ++ file
              ++ "; hud_positions.json stays as it was"

-- | The mouse went down on a HUD of this point: a number that still waits is changed now. The drag is added to it.
{-# INLINE hudPlacesTake #-}
hudPlacesTake :: HudLayout -> Map.Map Word32 SceneObject -> [(SceneObject, M44 Float, Vec3, Float)]
              -> Word8 -> IORef Places -> IO ()
hudPlacesTake hl objectsRaw hudRes st = change (== st) hl objectsRaw hudRes

change :: (Word8 -> Bool) -> HudLayout -> Map.Map Word32 SceneObject -> [(SceneObject, M44 Float, Vec3, Float)]
       -> IORef Places -> IO ()
change wanted hl objectsRaw hudRes placesRef = do
  w <- readIORef waitingRef
  let new = hudPlacesFromMiddle hl objectsRaw hudRes (Map.filterWithKey (\st _ -> wanted st) (wtPlaces w))
  unless (Map.null new) $ do
    modifyIORef' placesRef (`Map.union` new)
    writeIORef waitingRef $! w { wtPlaces = wtPlaces w `Map.difference` new }

-- | Write the file (queued to the small-file writer: end of every drag, logout, restart for a teleport).
{-# INLINE hudPlacesSave #-}
hudPlacesSave :: FilePath -> Places -> IO ()
hudPlacesSave path places = unless (Map.null places) $
  SFW.swReplace path SFW.EncLocale SFW.NoMkDir (T.pack (encodeHudPositions places))
