-- | Buffer stream adapter.
-- Replaces llbufferstream.h. Wraps a buffer array as a streaming interface.
module LLMessage.BufferStream
  ( BufferStream(..)
  , newBufferStream
  ) where

import LLMessage.Buffer (LLChannelDescriptors, defaultChannelDescriptors)

-- | A stream interface over a buffer array.
data BufferStream = BufferStream
  { bsChannels :: !LLChannelDescriptors
  } deriving (Show, Eq)

-- | Create a new buffer stream with default channels.
newBufferStream :: BufferStream
newBufferStream = BufferStream
  { bsChannels = defaultChannelDescriptors
  }
