-- | LLCallbackList replacement (43 includers).
-- Simple callback registration and dispatch.
module LLCommon.CallbackList
  ( -- * Callback list
    CallbackList
  , newCallbackList
  , addCallback
  , removeCallback
  , callCallbacks
  , clearCallbacks

    -- * Scheduling helpers
  , doOnIdleOneTime
  , doAfterInterval
  ) where

import Data.IORef
import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (void)

-- | A list of IO actions to call in order.
newtype CallbackList = CallbackList (IORef [IO ()])

-- | Create an empty callback list.
newCallbackList :: IO CallbackList
newCallbackList = CallbackList <$> newIORef []

-- | Add a callback to the list.
addCallback :: CallbackList -> IO () -> IO ()
addCallback (CallbackList ref) cb =
  modifyIORef' ref (++ [cb])

-- | Remove a specific callback (by reference equality — limited in Haskell).
-- In practice, callers should use the returned key for removal.
removeCallback :: CallbackList -> Int -> IO ()
removeCallback (CallbackList ref) idx =
  modifyIORef' ref (\cbs ->
    let (before, after) = splitAt idx cbs
    in before ++ drop 1 after)

-- | Call all registered callbacks in order.
callCallbacks :: CallbackList -> IO ()
callCallbacks (CallbackList ref) = do
  cbs <- readIORef ref
  sequence_ cbs

-- | Remove all callbacks.
clearCallbacks :: CallbackList -> IO ()
clearCallbacks (CallbackList ref) = writeIORef ref []

-- | Schedule an action to run once on the next idle call.
-- In practice, this just runs the action in a separate thread.
doOnIdleOneTime :: IO () -> IO ()
doOnIdleOneTime action = void (forkIO action)

-- | Schedule an action to run after a delay (seconds).
doAfterInterval :: IO () -> Float -> IO ()
doAfterInterval action seconds = void $ forkIO $ do
  threadDelay (round (seconds * 1000000))
  action
