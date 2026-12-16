-- | LLThrottle replacement — bandwidth throttling.
-- Replaces llthrottle.h. Used for message system flow control.
module LLMessage.Throttle
  ( -- * Types
    Throttle
  , ThrottleGroup
    -- * Throttle categories
  , ThrottleCat(..)
  , throttleCatCount
    -- * Throttle operations
  , newThrottle
  , throttleSetRate
  , throttleGetRate
  , throttleCheckOverflow
  , throttleOverflow
  , throttleGetAvailable
    -- * ThrottleGroup operations
  , newThrottleGroup
  , throttleGroupSetNominal
  , throttleGroupCheckOverflow
  , throttleGroupThrottleOverflow
  , throttleGroupGetAvailable
  ) where

import Data.IORef
import Data.Word (Word32)

-- | Throttle categories matching C++ EThrottleCats.
data ThrottleCat
  = TC_RESEND
  | TC_LAND
  | TC_WIND
  | TC_CLOUD
  | TC_TASK
  | TC_TEXTURE
  | TC_ASSET
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Number of throttle categories (TC_EOF).
throttleCatCount :: Int
throttleCatCount = 7

-- | Single bandwidth throttle.
data Throttle = Throttle
  { tRate      :: !(IORef Float)   -- ^ BPS available
  , tAvailable :: !(IORef Float)   -- ^ Bits available now
  , tLastSend  :: !(IORef Double)  -- ^ Last send time (seconds)
  }

-- | Create a throttle with a given rate (BPS).
newThrottle :: Float -> IO Throttle
newThrottle rate = Throttle
  <$> newIORef rate
  <*> newIORef 0
  <*> newIORef 0

-- | Set the throttle rate.
throttleSetRate :: Throttle -> Float -> IO ()
throttleSetRate t rate = writeIORef (tRate t) rate

-- | Get the throttle rate.
throttleGetRate :: Throttle -> IO Float
throttleGetRate t = readIORef (tRate t)

-- | Check if sending `amount` bits would overflow.
throttleCheckOverflow :: Throttle -> Float -> Double -> IO Bool
throttleCheckOverflow t amount now = do
  rate <- readIORef (tRate t)
  avail <- readIORef (tAvailable t)
  lastT <- readIORef (tLastSend t)
  let elapsed = now - lastT
      newAvail = min rate (avail + rate * realToFrac elapsed)
  pure (amount > newAvail)

-- | Record that `amount` bits were sent. Returns True if overflow.
throttleOverflow :: Throttle -> Float -> Double -> IO Bool
throttleOverflow t amount now = do
  rate <- readIORef (tRate t)
  avail <- readIORef (tAvailable t)
  lastT <- readIORef (tLastSend t)
  let elapsed = now - lastT
      newAvail = min rate (avail + rate * realToFrac elapsed) - amount
  writeIORef (tAvailable t) newAvail
  writeIORef (tLastSend t) now
  pure (newAvail < 0)

-- | Get bits currently available.
throttleGetAvailable :: Throttle -> Double -> IO Float
throttleGetAvailable t now = do
  rate <- readIORef (tRate t)
  avail <- readIORef (tAvailable t)
  lastT <- readIORef (tLastSend t)
  let elapsed = now - lastT
  pure $ min rate (avail + rate * realToFrac elapsed)

-- | Throttle group — one throttle per category.
data ThrottleGroup = ThrottleGroup
  { tgThrottles :: ![Throttle]  -- ^ One per category (7 elements)
  }

-- | Create a throttle group with all rates at 0.
newThrottleGroup :: IO ThrottleGroup
newThrottleGroup = ThrottleGroup <$> mapM (\_ -> newThrottle 0) [1..throttleCatCount]

-- | Set nominal BPS for each category.
throttleGroupSetNominal :: ThrottleGroup -> [Float] -> IO ()
throttleGroupSetNominal tg rates =
  mapM_ (\(t, r) -> throttleSetRate t r) (zip (tgThrottles tg) rates)

-- | Check overflow for a category.
throttleGroupCheckOverflow :: ThrottleGroup -> ThrottleCat -> Float -> Double -> IO Bool
throttleGroupCheckOverflow tg cat amount now =
  throttleCheckOverflow (tgThrottles tg !! fromEnum cat) amount now

-- | Record send for a category.
throttleGroupThrottleOverflow :: ThrottleGroup -> ThrottleCat -> Float -> Double -> IO Bool
throttleGroupThrottleOverflow tg cat amount now =
  throttleOverflow (tgThrottles tg !! fromEnum cat) amount now

-- | Get available bits for a category.
throttleGroupGetAvailable :: ThrottleGroup -> ThrottleCat -> Double -> IO Float
throttleGroupGetAvailable tg cat now =
  throttleGetAvailable (tgThrottles tg !! fromEnum cat) now
