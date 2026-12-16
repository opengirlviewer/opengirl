-- | [INVPRE] Dependency-free hooks between the network handlers that learn an inventory folder changed
-- (the EventQueue's BulkUpdateInventory, a TP's new fetch cap) and the background inventory preload
-- worker (Viewer.InventoryHandler.startInventoryPreload), which installs them when it starts.
-- Until then, and always under replay (the worker never starts there), both are no-ops.
module Viewer.InventoryDirty
  ( notifyInventoryDirty
  , notifyInventoryCapChanged
  , installInventoryHooks
  ) where

import Data.IORef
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
