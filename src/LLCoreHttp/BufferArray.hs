-- | Scatter/gather body buffer, replacing LLCore::BufferArray.
-- Simplified Haskell version using IORef + ByteString.
module LLCoreHttp.BufferArray
  ( BufferArray
  , newBufferArray
  , bufferAppend
  , bufferSize
  , bufferRead
  , bufferWrite
  , bufferToByteString
  , bufferFromByteString
  ) where

import Data.IORef
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

-- | Mutable byte buffer for HTTP body data.
newtype BufferArray = BufferArray (IORef ByteString)

-- | Create an empty buffer.
newBufferArray :: IO BufferArray
newBufferArray = BufferArray <$> newIORef BS.empty

-- | Append bytes to the end of the buffer.
bufferAppend :: BufferArray -> ByteString -> IO ()
bufferAppend (BufferArray ref) bs = modifyIORef' ref (`BS.append` bs)

-- | Get the total size of buffered data.
bufferSize :: BufferArray -> IO Int
bufferSize (BufferArray ref) = BS.length <$> readIORef ref

-- | Read bytes from a position in the buffer.
bufferRead :: BufferArray -> Int -> Int -> IO ByteString
bufferRead (BufferArray ref) pos len = do
  bs <- readIORef ref
  pure $ BS.take len (BS.drop pos bs)

-- | Write bytes at a position in the buffer (overwrites existing data).
bufferWrite :: BufferArray -> Int -> ByteString -> IO ()
bufferWrite (BufferArray ref) pos newData = modifyIORef' ref $ \bs ->
  let before = BS.take pos bs
      after  = BS.drop (pos + BS.length newData) bs
  in BS.concat [before, newData, after]

-- | Extract the full buffer contents as a ByteString.
bufferToByteString :: BufferArray -> IO ByteString
bufferToByteString (BufferArray ref) = readIORef ref

-- | Create a buffer from a ByteString.
bufferFromByteString :: ByteString -> IO BufferArray
bufferFromByteString bs = BufferArray <$> newIORef bs
