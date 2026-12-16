{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE PatternSynonyms #-}
-- | Zero-code encoding/decoding for SL UDP packets.
-- Replaces the zero-coding routines from message.cpp.
-- Zero-coding compresses runs of zero bytes after the packet header.
--
-- Format: The first LL_PACKET_ID_SIZE (6) bytes are header and are NOT encoded.
-- After the header:
--   - Non-zero bytes pass through unchanged.
--   - Zero bytes become: 0x00 followed by a count byte (1-255).
module LLMessage.ZeroCoding
  ( -- * Encoding/decoding
    zeroCodeEncode
  , zeroCodeDecode
    -- * Test references
  , zeroCodeEncodeSpec
  , zeroCodeDecodeSpec
    -- * Header flag helpers
  , hasZeroCodingFlag
  , setZeroCodingFlag
  , clearZeroCodingFlag
  ) where

import Data.Word (Word8)
import Data.Bits ((.&.), (.|.), complement)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Unsafe as BSU
import Data.ByteString (ByteString)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (castPtr, plusPtr)
import Foreign.Storable (pokeByteOff)

import LLMessage.Circuit (pattern LL_PACKET_ID_SIZE, pattern LL_ZERO_CODE_FLAG)

-- | Encode a packet using zero-coding.
-- The first LL_PACKET_ID_SIZE bytes (header) are copied as-is.
-- After the header, runs of zero bytes are compressed to 0x00 followed by count.
zeroCodeEncode :: ByteString -> ByteString
zeroCodeEncode pkt
  | BS.length pkt <= LL_PACKET_ID_SIZE = pkt
  | otherwise = BSI.unsafeCreate encodedSize $ \dst ->
      BSU.unsafeUseAsCStringLen pkt $ \(src, _) -> do
        copyBytes dst (castPtr src) LL_PACKET_ID_SIZE
        fillEncodedBody dst LL_PACKET_ID_SIZE LL_PACKET_ID_SIZE
  where
    !inputSize = BS.length pkt
    !encodedSize = encodedLength LL_PACKET_ID_SIZE LL_PACKET_ID_SIZE

    encodedLength !srcOffset !outOffset
      | srcOffset >= inputSize = outOffset
      | BSU.unsafeIndex pkt srcOffset == 0 =
          let !count = zeroRunLength srcOffset
          in encodedLength (srcOffset + count) (outOffset + 2)
      | otherwise = encodedLength (srcOffset + 1) (outOffset + 1)

    fillEncodedBody !dst !srcOffset !outOffset
      | srcOffset >= inputSize = pure ()
      | otherwise =
          let !byte = BSU.unsafeIndex pkt srcOffset
          in if byte == 0
               then do
                 let !count = zeroRunLength srcOffset
                 pokeByteOff dst outOffset (0 :: Word8)
                 pokeByteOff dst (outOffset + 1) (fromIntegral count :: Word8)
                 fillEncodedBody dst (srcOffset + count) (outOffset + 2)
               else do
                 pokeByteOff dst outOffset byte
                 fillEncodedBody dst (srcOffset + 1) (outOffset + 1)

    zeroRunLength !start = go (start + 1) 1
      where
        go !offset !count
          | offset < inputSize && count < 255 && BSU.unsafeIndex pkt offset == 0 =
              go (offset + 1) (count + 1)
          | otherwise = count

-- | List-based reference implementation retained as a bit-exact test oracle.
zeroCodeEncodeSpec :: ByteString -> ByteString
zeroCodeEncodeSpec pkt
  | BS.length pkt <= LL_PACKET_ID_SIZE = pkt
  | otherwise =
    let (header, body) = BS.splitAt LL_PACKET_ID_SIZE pkt
        encoded = encodeBody (BS.unpack body)
    in header <> BS.pack encoded
  where
    encodeBody :: [Word8] -> [Word8]
    encodeBody [] = []
    encodeBody (0:rest) =
      let zeros = takeWhile (== 0) rest
          count = min 255 (1 + length zeros)
          remaining = drop (count - 1) rest
      in 0 : fromIntegral count : encodeBody remaining
    encodeBody (b:rest) = b : encodeBody rest

-- | Decode a zero-coded packet.
-- The first LL_PACKET_ID_SIZE bytes (header) are copied as-is.
-- After the header, 0x00 followed by count is expanded to that many zero bytes.
zeroCodeDecode :: ByteString -> ByteString
zeroCodeDecode pkt
  | BS.length pkt <= LL_PACKET_ID_SIZE = pkt
  | otherwise = BSI.unsafeCreate decodedSize $ \dst ->
      BSU.unsafeUseAsCStringLen pkt $ \(src, _) -> do
        copyBytes dst (castPtr src) LL_PACKET_ID_SIZE
        fillDecodedBody dst LL_PACKET_ID_SIZE LL_PACKET_ID_SIZE
  where
    !inputSize = BS.length pkt
    !decodedSize = LL_PACKET_ID_SIZE + decodedBodyLength LL_PACKET_ID_SIZE 0

    decodedBodyLength !srcOffset !outLength
      | srcOffset >= inputSize || outLength >= maxDecodedBodySize = outLength
      | BSU.unsafeIndex pkt srcOffset /= 0 =
          decodedBodyLength (srcOffset + 1) (outLength + 1)
      | srcOffset + 1 >= inputSize = outLength + 1
      | otherwise =
          let !count = fromIntegral (BSU.unsafeIndex pkt (srcOffset + 1))
              !emitted = min count (maxDecodedBodySize - outLength)
          in decodedBodyLength (srcOffset + 2) (outLength + emitted)

    fillDecodedBody !dst !srcOffset !outOffset
      | srcOffset >= inputSize || outOffset >= decodedSize = pure ()
      | otherwise =
          let !byte = BSU.unsafeIndex pkt srcOffset
          in if byte /= 0
               then do
                 pokeByteOff dst outOffset byte
                 fillDecodedBody dst (srcOffset + 1) (outOffset + 1)
               else if srcOffset + 1 >= inputSize
                 then pokeByteOff dst outOffset (0 :: Word8)
                 else do
                   let !count = fromIntegral (BSU.unsafeIndex pkt (srcOffset + 1))
                       !emitted = min count (decodedSize - outOffset)
                   fillBytes (dst `plusPtr` outOffset) 0 emitted
                   fillDecodedBody dst (srcOffset + 2) (outOffset + emitted)

maxDecodedBodySize :: Int
maxDecodedBodySize = 65536

-- | List-based reference implementation retained as a bit-exact test oracle.
zeroCodeDecodeSpec :: ByteString -> ByteString
zeroCodeDecodeSpec pkt
  | BS.length pkt <= LL_PACKET_ID_SIZE = pkt
  | otherwise =
    let (header, body) = BS.splitAt LL_PACKET_ID_SIZE pkt
        decoded = decodeBody (BS.unpack body)
    -- R2-35: cap the decoded body. A crafted run-length stream (0x00 0xFF
    -- pairs) amplifies ~127x; `take` over the lazy list stops materializing the
    -- `replicate` runs at the cap, so a decompression-bomb packet can't blow up
    -- off-heap memory. 65536 = the recv-buffer ceiling; legit packets fit well
    -- under it.
    in header <> BS.pack (take maxDecodedBodySize decoded)
  where
    decodeBody :: [Word8] -> [Word8]
    decodeBody [] = []
    -- count==0 is malformed (the encoder never emits a zero-length run); the
    -- run-length read still consumes the pair and emits nothing.
    decodeBody (0:count:rest) =
      replicate (fromIntegral count) 0 ++ decodeBody rest
    decodeBody (0:[]) = [0]  -- Malformed: trailing zero with no count
    decodeBody (b:rest) = b : decodeBody rest

-- | Check if a packet has the zero-coding flag set.
hasZeroCodingFlag :: ByteString -> Bool
hasZeroCodingFlag pkt
  | BS.null pkt = False
  | otherwise   = (BS.index pkt 0 .&. LL_ZERO_CODE_FLAG) /= 0

-- | Set the zero-coding flag in the packet header.
setZeroCodingFlag :: ByteString -> ByteString
setZeroCodingFlag pkt
  | BS.null pkt = pkt
  | otherwise   =
    let flags = BS.index pkt 0 .|. LL_ZERO_CODE_FLAG
    in BS.cons flags (BS.tail pkt)

-- | Clear the zero-coding flag in the packet header.
clearZeroCodingFlag :: ByteString -> ByteString
clearZeroCodingFlag pkt
  | BS.null pkt = pkt
  | otherwise   =
    let flags = BS.index pkt 0 .&. complement LL_ZERO_CODE_FLAG
    in BS.cons flags (BS.tail pkt)
