-- | A teleport to a region we know only by name (lane-NET 2026-12-24): the map is asked where the region is, and its
-- answer starts the teleport. Until 12-24 that wish had no end: an unanswered question left it standing, and the map
-- answer of a later look at that region teleported the user by itself.
--
-- The rule now: no answer after 'mapWishAskAgainSecs' = the map is asked once more; at 'mapWishEndSecs' the wish ends
-- and the user is told; an answer after that never teleports. Any other teleport, an arrival elsewhere (teleport or
-- region crossing) and logout end it too.
--
-- PIN: 'mapWishStep' and 'mapWishTake' are FREE (values in, values out). The wish itself ('wmsPendingTeleport') is
-- changed only by one atomic step at a time, because the render thread (new wish, end time) and the UDP / event queue
-- threads (map answer, arrival) both do it.
module Viewer.GUI.MapTeleport
  ( mapWishAskAgainSecs
  , mapWishEndSecs
  , MapWishStep(..)
  , mapWishStep
  , MapWishAnswer(..)
  , mapWishTake
  , mapWishGaveUpText
  , mapWishMovedText
  , startMapTeleport
  , mapTeleportTick
  , takeMapTeleport
  , dropMapTeleport
  , dropMapTeleportMoved
  ) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.IORef
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTime)

import Viewer.GUI.PanelState

-- | Seconds without a matching answer until the map is asked once more (one lost packet is enough to need it).
mapWishAskAgainSecs :: Double
mapWishAskAgainSecs = 4

-- | Seconds until the wish ends.
mapWishEndSecs :: Double
mapWishEndSecs = 10

-- | What one look at the clock asks for.
data MapWishStep = WishWait | WishAskAgain !Text | WishGaveUp !MapWish
  deriving (Eq, Show)

{-# INLINE mapWishStep #-}
mapWishStep :: Double -> Maybe MapWish -> (Maybe MapWish, MapWishStep)
mapWishStep now mw = case mw of
  Nothing -> (Nothing, WishWait)
  Just w
    | age >= mapWishEndSecs -> (Nothing, WishGaveUp w)
    | age >= mapWishAskAgainSecs && mwAsks w < 2 ->
        let w' = w { mwAsks = 2 } in w' `seq` (Just w', WishAskAgain (mwRegion w))
    | otherwise -> (mw, WishWait)
    where age = now - mwAskedAt w

-- | What a map answer means for the wish.
data MapWishAnswer a
  = WishGo !MapWish a          -- ^ the region by its exact name: teleport now
  | WishSuggest !MapWish [a]   -- ^ only names that contain the text: never a teleport
  | WishNotYet                 -- ^ no wish, an answer about other regions, or an answer after the end time

-- | An answer at or after the end time leaves the wish to 'mapTeleportTick', which tells the user.
{-# INLINE mapWishTake #-}
mapWishTake :: Double -> (a -> Text) -> [a] -> Maybe MapWish -> (Maybe MapWish, MapWishAnswer a)
mapWishTake now nameOf rows mw = case mw of
  Just w | now - mwAskedAt w < mapWishEndSecs -> case pickRegionByName (mwRegion w) nameOf rows of
    RegionExact r    -> (Nothing, WishGo w r)
    RegionSuggest rs -> (Nothing, WishSuggest w rs)
    RegionNone       -> (mw, WishNotYet)
  _ -> (mw, WishNotYet)

mapWishGaveUpText :: Text -> Text
mapWishGaveUpText region = T.concat
  [ T.pack "Couldn't find \"", region, T.pack "\" on the map, so you stay here. Check the name or try again." ]

mapWishMovedText :: Text -> Text
mapWishMovedText region = T.concat
  [ T.pack "You are in a new place, so the teleport to \"", region, T.pack "\" was dropped. Start it again if you still want it." ]

-- | Ask the map for the region and teleport when it answers. The wish is set before the question goes out.
startMapTeleport :: WorldMapState -> (String -> IO ()) -> Text -> Float -> Float -> Float -> IO ()
startMapTeleport wms askMap region x y z = do
  now <- getMonotonicTime
  atomicWriteIORef (wmsPendingTeleport wms) (Just (MapWish region x y z now 1))
  askMap (T.unpack region)

-- | Once per frame (from 'handleUIEvents', so it also runs while the map window is closed). PIN_RENDER.
{-# INLINE mapTeleportTick #-}
mapTeleportTick :: GUIState -> (String -> IO ()) -> Double -> IO ()
mapTeleportTick gs askMap now = do
  let ref = wmsPendingTeleport (gsWorldMap gs)
  standing <- isJust <$> readIORef ref
  when standing $ do
    step <- atomicModifyIORef' ref (mapWishStep now)
    case step of
      WishWait -> pure ()
      WishAskAgain region -> askMap (T.unpack region)
      WishGaveUp w -> tellUser gs (mapWishGaveUpText (mwRegion w))

-- | A map answer arrived: take the wish if it is meant.
takeMapTeleport :: WorldMapState -> (a -> Text) -> [a] -> IO (MapWishAnswer a)
takeMapTeleport wms nameOf rows = do
  now <- getMonotonicTime
  atomicModifyIORef' (wmsPendingTeleport wms) (mapWishTake now nameOf rows)

-- | Another teleport was asked for, or the user logs out: the wish is over, nothing to say.
dropMapTeleport :: WorldMapState -> IO ()
dropMapTeleport wms = atomicWriteIORef (wmsPendingTeleport wms) Nothing

-- | The user arrived somewhere else while the map was being asked (a teleport begun earlier, one a script or the
-- region did, a region crossing). The wish ends, and the user is told.
dropMapTeleportMoved :: GUIState -> IO ()
dropMapTeleportMoved gs = do
  was <- atomicModifyIORef' (wmsPendingTeleport (gsWorldMap gs)) (\w -> (Nothing, w))
  mapM_ (tellUser gs . mapWishMovedText . mwRegion) was

tellUser :: GUIState -> Text -> IO ()
tellUser gs msg = do
  guiLogWarn gs ("[Teleport] " ++ T.unpack msg)
  secs <- readIORef (gsToastDuration gs)
  _ <- guiAddToast gs (T.pack "Teleport") msg [] BS.empty (max 10 secs)
  pure ()
