-- | Buffer types for I/O operations.
-- Replaces llbuffer.h. Channel descriptors, segments, and buffer array.
module LLMessage.Buffer
  ( -- * Channel descriptors
    LLChannelDescriptors(..)
  , defaultChannelDescriptors
  , channelIn
  , channelOut
  , pattern E_CHANNEL_COUNT
    -- * Segment
  , LLSegment(..)
  , defaultSegment
  , segmentIsOnChannel
    -- * Buffer array constants
  , pattern BUFFER_ARRAY_NPOS
  ) where

import Data.Int (Int32)
import qualified Data.ByteString as BS

-- | Channel descriptor pair (in/out).
data LLChannelDescriptors = LLChannelDescriptors
  { cdBaseChannel :: !Int32
  } deriving (Show, Eq)

pattern E_CHANNEL_COUNT :: Int32
pattern E_CHANNEL_COUNT = 3

-- | Default channel descriptors starting at base 0.
defaultChannelDescriptors :: LLChannelDescriptors
defaultChannelDescriptors = LLChannelDescriptors { cdBaseChannel = 0 }

-- | Get the input channel.
channelIn :: LLChannelDescriptors -> Int32
channelIn = cdBaseChannel

-- | Get the output channel.
channelOut :: LLChannelDescriptors -> Int32
channelOut cd = cdBaseChannel cd + 1

-- | A segment of memory in a buffer.
data LLSegment = LLSegment
  { segChannel :: !Int32
  , segData    :: !BS.ByteString
  } deriving (Show, Eq)

-- | Default empty segment.
defaultSegment :: LLSegment
defaultSegment = LLSegment { segChannel = 0, segData = BS.empty }

-- | Check if segment is on the given channel.
segmentIsOnChannel :: LLSegment -> Int32 -> Bool
segmentIsOnChannel seg ch = segChannel seg == ch

pattern BUFFER_ARRAY_NPOS :: Int
pattern BUFFER_ARRAY_NPOS = 0xFFFFFFFF
