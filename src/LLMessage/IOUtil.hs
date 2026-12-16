-- | IO utility helpers for pipe operations.
-- Replaces llioutil.h. Flush, sleep, add-chain, and channel change helpers.
module LLMessage.IOUtil
  ( -- * IO utility types
    IOFlush(..)
  , IOSleep(..)
  , IOAddChain(..)
  , ChangeChannel(..)
  ) where

-- | Pipe that drains the buffer.
data IOFlush = IOFlush
  deriving (Show, Eq)

-- | Pipe that holds a chain and processes it later.
data IOSleep = IOSleep
  { ioSleepSeconds :: !Double
  } deriving (Show, Eq)

-- | Pipe that adds a chain to a pump.
data IOAddChain = IOAddChain
  { ioacTimeout :: !Float
  } deriving (Show, Eq)

-- | Functor that changes segment channel.
data ChangeChannel = ChangeChannel
  { ccIs      :: !Int
  , ccBecomes :: !Int
  } deriving (Show, Eq)
