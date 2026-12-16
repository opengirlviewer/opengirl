{-# LANGUAGE BangPatterns #-}
-- | Bloom filter for fast "do I have this texture?" checks.
-- Used to quickly determine if a peer might have a requested texture
-- without needing to query each UUID individually.
module BabyGrid.BloomFilter
  ( BloomFilter
  , newBloomFilter
  , bloomInsert
  , bloomQuery
  , bloomSerialize
  , bloomDeserialize
  , bloomClear
  ) where

import Data.Word (Word8, Word32)
import Data.Bits (setBit, testBit, (.&.), xor)
import Data.IORef
import qualified Data.ByteString as BS
import qualified Data.Vector.Unboxed.Mutable as MV
import qualified Data.Vector.Unboxed as V

-- | A bloom filter backed by a mutable bit vector.
-- Size is fixed at 8192 bits (1KB) which gives ~1% false positive rate
-- for up to 600 textures (typical region texture count).
data BloomFilter = BloomFilter
  { bfBits  :: !(IORef (V.Vector Word8))
  , bfCount :: !(IORef Int)          -- ^ Number of items inserted
  }

-- | Number of bytes in the bloom filter.
bloomSize :: Int
bloomSize = 1024  -- 8192 bits

-- | Number of hash functions to use.
numHashes :: Int
numHashes = 3

-- | Create a new empty bloom filter.
{-# INLINE newBloomFilter #-}
newBloomFilter :: IO BloomFilter
newBloomFilter = do
  bits <- newIORef (V.replicate bloomSize 0)
  count <- newIORef 0
  pure (BloomFilter bits count)

-- | Insert a UUID (as ByteString) into the bloom filter.
{-# INLINE bloomInsert #-}
bloomInsert :: BloomFilter -> BS.ByteString -> IO ()
bloomInsert bf uuid = do
  let hashes = computeHashes uuid
  bits <- readIORef (bfBits bf)
  let bits' = foldl (\v (byteIdx, bitIdx) ->
        let old = v V.! byteIdx
        in v V.// [(byteIdx, setBit old bitIdx)]
        ) bits hashes
  writeIORef (bfBits bf) bits'
  modifyIORef' (bfCount bf) (+1)

-- | Query whether a UUID might be in the bloom filter.
-- Returns True if possibly present (may be false positive),
-- returns False if definitely not present.
{-# INLINE bloomQuery #-}
bloomQuery :: BloomFilter -> BS.ByteString -> IO Bool
bloomQuery bf uuid = do
  let hashes = computeHashes uuid
  bits <- readIORef (bfBits bf)
  pure $ all (\(byteIdx, bitIdx) ->
    testBit (bits V.! byteIdx) bitIdx
    ) hashes

-- | Serialize the bloom filter to a ByteString for network transfer.
{-# INLINE bloomSerialize #-}
bloomSerialize :: BloomFilter -> IO BS.ByteString
bloomSerialize bf = do
  bits <- readIORef (bfBits bf)
  pure $ BS.pack (V.toList bits)

-- | Deserialize a bloom filter from a ByteString.
{-# INLINE bloomDeserialize #-}
bloomDeserialize :: BS.ByteString -> IO (Maybe BloomFilter)
bloomDeserialize bs
  | BS.length bs /= bloomSize = pure Nothing
  | otherwise = do
      let v = V.fromList (BS.unpack bs)
      bits <- newIORef v
      count <- newIORef (-1)  -- Unknown count from deserialized filter
      pure (Just (BloomFilter bits count))

-- | Clear all bits in the bloom filter.
{-# INLINE bloomClear #-}
bloomClear :: BloomFilter -> IO ()
bloomClear bf = do
  writeIORef (bfBits bf) (V.replicate bloomSize 0)
  writeIORef (bfCount bf) 0

-- | Compute hash positions for a UUID.
-- Uses FNV-1a hash with different seeds for each hash function.
computeHashes :: BS.ByteString -> [(Int, Int)]
computeHashes uuid =
  let h1 = fnv1a 0x811c9dc5 uuid
      h2 = fnv1a 0x01000193 uuid
      h3 = fnv1a 0x050C5D1F uuid
      toPos h = let bitPos = fromIntegral (h .&. 0x1FFF) -- mod 8192
                    byteIdx = bitPos `div` 8
                    bitIdx  = bitPos `mod` 8
                in (byteIdx, bitIdx)
  in [toPos h1, toPos h2, toPos h3]

-- | FNV-1a hash function.
fnv1a :: Word32 -> BS.ByteString -> Word32
fnv1a seed bs = BS.foldl' (\h b ->
  let h' = h `xor` fromIntegral b
  in h' * 0x01000193
  ) seed bs
