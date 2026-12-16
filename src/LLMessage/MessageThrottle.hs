{-# LANGUAGE PatternSynonyms #-}
-- | Message throttling — rate limiting for message types.
-- Replaces llmessagethrottle.h. Prevents flooding by tracking
-- send times per message category.
module LLMessage.MessageThrottle
  ( -- * Types
    MessageThrottle(..)
    -- * Construction
  , newMessageThrottle
    -- * Operations
  , mtThrottleMessage
  , mtClearThrottle
    -- * Constants
  , pattern DEFAULT_THROTTLE_PERIOD
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map

-- | Default throttle period in seconds.
pattern DEFAULT_THROTTLE_PERIOD :: Double
pattern DEFAULT_THROTTLE_PERIOD = 1.0

-- | Message throttle — tracks last send time per message category.
data MessageThrottle = MessageThrottle
  { mtLastSendTimes :: !(IORef (Map.Map String Double))
  , mtThrottlePeriod :: !Double
  }

-- | Create a new message throttle with the given period.
newMessageThrottle :: Double -> IO MessageThrottle
newMessageThrottle period = MessageThrottle
  <$> newIORef Map.empty
  <*> pure period

-- | Check if a message should be throttled.
-- Returns True if the message is allowed (not throttled).
-- Updates the last send time if allowed.
mtThrottleMessage :: MessageThrottle -> String -> Double -> IO Bool
mtThrottleMessage mt name currentTime = do
  times <- readIORef (mtLastSendTimes mt)
  case Map.lookup name times of
    Nothing -> do
      modifyIORef' (mtLastSendTimes mt) (Map.insert name currentTime)
      pure True
    Just lastTime
      | currentTime - lastTime >= mtThrottlePeriod mt -> do
          modifyIORef' (mtLastSendTimes mt) (Map.insert name currentTime)
          pure True
      | otherwise -> pure False

-- | Clear throttle state for a message type.
mtClearThrottle :: MessageThrottle -> String -> IO ()
mtClearThrottle mt name =
  modifyIORef' (mtLastSendTimes mt) (Map.delete name)
