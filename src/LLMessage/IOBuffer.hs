-- | IO buffer pipe for automatic resizing.
-- Replaces lliobuffer.h.
module LLMessage.IOBuffer
  ( IOBufferHead(..)
  , IOBufferPipe(..)
  , newIOBufferPipe
  , iobClear
  , iobBytesLeft
  ) where

import Data.IORef
import qualified Data.ByteString as BS

-- | Seek head type.
data IOBufferHead = IOB_READ | IOB_WRITE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Resizable IO buffer pipe.
data IOBufferPipe = IOBufferPipe
  { iobData      :: !(IORef BS.ByteString)
  , iobReadPos   :: !(IORef Int)
  , iobWritePos  :: !(IORef Int)
  }

-- | Create a new IO buffer pipe.
newIOBufferPipe :: IO IOBufferPipe
newIOBufferPipe = IOBufferPipe
  <$> newIORef BS.empty
  <*> newIORef 0
  <*> newIORef 0

-- | Clear the buffer without reallocating.
iobClear :: IOBufferPipe -> IO ()
iobClear b = do
  writeIORef (iobData b) BS.empty
  writeIORef (iobReadPos b) 0
  writeIORef (iobWritePos b) 0

-- | Number of unprocessed bytes.
iobBytesLeft :: IOBufferPipe -> IO Int
iobBytesLeft b = do
  w <- readIORef (iobWritePos b)
  r <- readIORef (iobReadPos b)
  pure (max 0 (w - r))
