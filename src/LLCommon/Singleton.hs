{-# LANGUAGE ScopedTypeVariables #-}
-- | LLSingleton replacement (82 includers).
-- In Haskell, singletons are IORef globals initialized once.
-- The C++ LLSingleton template pattern maps to module-level IORef + accessor.
module LLCommon.Singleton
  ( -- * Singleton creation and access
    Singleton
  , newSingleton
  , getInstance
  , instanceExists
  , deleteSingleton
  , initSingleton
  ) where

import Data.IORef
-- No unsafePerformIO needed; singletons are explicitly initialized via IO

-- | A Singleton holds an optional value in an IORef.
-- Equivalent to LLSingleton<T> — getInstance returns the shared instance.
newtype Singleton a = Singleton (IORef (Maybe a))

-- | Create a new uninitialized singleton.
newSingleton :: IO (Singleton a)
newSingleton = Singleton <$> newIORef Nothing

-- | Initialize the singleton with a value.
-- Equivalent to LLParamSingleton::initParamSingleton.
initSingleton :: Singleton a -> a -> IO ()
initSingleton (Singleton ref) val = writeIORef ref (Just val)

-- | Get the singleton instance. Returns Nothing if not initialized.
getInstance :: Singleton a -> IO (Maybe a)
getInstance (Singleton ref) = readIORef ref

-- | Check if the singleton has been initialized.
instanceExists :: Singleton a -> IO Bool
instanceExists (Singleton ref) = do
  val <- readIORef ref
  pure (case val of Nothing -> False; Just _ -> True)

-- | Destroy the singleton instance.
deleteSingleton :: Singleton a -> IO ()
deleteSingleton (Singleton ref) = writeIORef ref Nothing
