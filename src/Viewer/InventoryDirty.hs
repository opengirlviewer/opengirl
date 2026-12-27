-- | [INVPRE] Dependency-free hooks between the network handlers that learn an inventory folder changed
-- (the EventQueue's BulkUpdateInventory, a TP's new fetch cap) and the background inventory preload
-- worker (Viewer.InventoryHandler.startInventoryPreload), which installs them when it starts.
-- Until then, and always under replay (the worker never starts there), both are no-ops.
module Viewer.InventoryDirty
  ( notifyInventoryDirty
  , notifyInventoryCapChanged
  , installInventoryHooks
  , noteNoCopyOffer
  , noCopyOfferAnswered
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (evaluate)
import Control.Monad (unless, void)
import Data.IORef
import Data.List (union)
import qualified Data.Map.Strict as Map
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE dirtyHook #-}
dirtyHook :: IORef ([String] -> IO ())
dirtyHook = unsafePerformIO (newIORef (\_ -> pure ()))

{-# NOINLINE capHook #-}
capHook :: IORef (IO ())
capHook = unsafePerformIO (newIORef (pure ()))

-- | These inventory folders (UUID strings) changed on the server: the preload worker re-fetches them.
notifyInventoryDirty :: [String] -> IO ()
notifyInventoryDirty [] = pure ()
notifyInventoryDirty fids = readIORef dirtyHook >>= \h -> h fids

-- | The region's FetchInventoryDescendents2 cap was replaced (TP): wakes a worker that is backing off.
notifyInventoryCapChanged :: IO ()
notifyInventoryCapChanged = readIORef capHook >>= id

installInventoryHooks :: ([String] -> IO ()) -> IO () -> IO ()
installInventoryHooks onDirty onCap = writeIORef dirtyHook onDirty >> writeIORef capHook onCap

-- | Offers of no-copy items made this session: the person's id -> the folders where the server can show
-- what became of the item (INV-4). A no-copy item leaves the list, or comes back to it, only through the
-- server's own folder listing: these folders are read again after the offer and after the answer.
{-# NOINLINE noCopyOffers #-}
noCopyOffers :: IORef (Map.Map String [String])
noCopyOffers = unsafePerformIO (newIORef Map.empty)

-- | We offered this person a no-copy item. One writer (the render thread); the strings are forced whole
-- here, because the network thread reads them when the answer comes.
noteNoCopyOffer :: String -> [String] -> IO ()
noteNoCopyOffer person fids = do
  known <- Map.findWithDefault [] person <$> readIORef noCopyOffers
  let watch = fids `union` known
  _ <- evaluate (sum [ fromEnum c | s <- person : watch, c <- s ])
  atomicModifyIORef' noCopyOffers (\m -> (Map.insert person watch m, ()))
  dirtyAfter 3 fids

-- | This person accepted or declined an offer of ours. True = we offered them a no-copy item.
noCopyOfferAnswered :: String -> IO Bool
noCopyOfferAnswered person = do
  fids <- Map.findWithDefault [] person <$> readIORef noCopyOffers
  dirtyAfter 2 fids
  pure (not (null fids))

-- | Mark the folders changed after this many seconds: the server needs about one to file an item
-- (InventoryHandler's own moves wait 1.5 s before their re-read).
dirtyAfter :: Int -> [String] -> IO ()
dirtyAfter seconds fids = unless (null fids) $
  void (forkIO (threadDelay (seconds * 1000000) >> notifyInventoryDirty fids))
