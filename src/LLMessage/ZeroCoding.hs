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
--
-- Decoding follows the reference viewer's decoder (LLZeroCode::decode in
-- indra/llmessage/llzerocode.h of the Second Life viewer, LGPL-2.1, Copyright
-- Linden Research, Inc.; restated here, no code copied):
--   - @00 N@ (N /= 0)        -> N zeros;
--   - each further @00@ read before the count adds 256 zeros, so
--     @00 00 N@ -> 256 + N zeros and @00 00 00 N@ -> 512 + N zeros;
--   - input that ends inside a run keeps the zeros read so far
--     (a trailing lone @00@ -> 1 zero, a trailing @00 00@ -> 257 zeros).
-- Our encoder never writes a @00@ count (it splits runs into counts of 1-255),
-- so well-formed traffic decodes the same under either reading; the long-run
-- form only matters for input a sender other than ours produced.
module LLMessage.ZeroCoding
  ( -- * Encoding/decoding
    zeroCodeEncode
  , zeroCodeDecode
    -- * Strict framing check (no allocation)
  , ZeroRunProblem(..)
  , zeroCodeCheckRuns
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
-- After the header, a run token is a 0x00, any number of further 0x00 bytes
-- (256 zeros each), then a non-zero count N: 1 + 256*k + (N - 1) zeros in all.
-- The decoded body is capped at 'maxDecodedBodySize' bytes (a run may straddle
-- the cap: it is cut there).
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

    -- A run starts at the 0x00 at srcOffset. Returns (zeros owed, offset of
    -- the next token). Each further 0x00 adds 256; the first non-zero byte N
    -- ends the run with N - 1 more; the end of input ends it with none more.
    -- The owed count is clamped at maxDecodedBodySize + 1 so it cannot grow
    -- without bound on a long all-zero input (anything above the cap is cut).
    runAt !srcOffset = go (srcOffset + 1) 1
      where
        go !i !owed
          | i >= inputSize = (owed, i)
          | otherwise =
              let !c = BSU.unsafeIndex pkt i
              in if c == 0
                   then go (i + 1) (min (maxDecodedBodySize + 1) (owed + 256))
                   else (owed + fromIntegral c - 1, i + 1)

    decodedBodyLength !srcOffset !outLength
      | srcOffset >= inputSize || outLength >= maxDecodedBodySize = outLength
      | BSU.unsafeIndex pkt srcOffset /= 0 =
          decodedBodyLength (srcOffset + 1) (outLength + 1)
      | otherwise =
          let (!owed, !next) = runAt srcOffset
              !emitted = min owed (maxDecodedBodySize - outLength)
          in decodedBodyLength next (outLength + emitted)

    fillDecodedBody !dst !srcOffset !outOffset
      | srcOffset >= inputSize || outOffset >= decodedSize = pure ()
      | otherwise =
          let !byte = BSU.unsafeIndex pkt srcOffset
          in if byte /= 0
               then do
                 pokeByteOff dst outOffset byte
                 fillDecodedBody dst (srcOffset + 1) (outOffset + 1)
               else do
                 let (!owed, !next) = runAt srcOffset
                     !emitted = min owed (decodedSize - outOffset)
                 fillBytes (dst `plusPtr` outOffset) 0 emitted
                 fillDecodedBody dst next (outOffset + emitted)

-- | Cap on the decoded BODY (the bytes after the 6-byte header). 65536 is the
-- largest datagram our UDP receive takes (@recv sock 65536@) and the bound the
-- child-region framing checks. The reference viewer decodes into an 8 KiB
-- buffer (header included) and treats a packet that would pass it as mangled
-- network data (it disconnects). Ours cuts the body at the cap instead; the
-- cap is a memory bound against run-length bombs, not a validity rule.
maxDecodedBodySize :: Int
maxDecodedBodySize = 65536

-- | Why 'zeroCodeCheckRuns' refuses a packet.
data ZeroRunProblem
  = ZeroRunPastLimit   -- ^ the decoded packet (header included) would pass the limit
  | ZeroRunCutOff      -- ^ the input ends inside a run (no count byte)
  deriving (Eq, Show)

-- | Walk the run tokens of a zero-coded packet the way 'zeroCodeDecode' reads
-- them (same 256-per-extra-0x00 rule), without allocating, for a reader that
-- wants to refuse a packet rather than cut it. @Right n@ = the decoded size,
-- header included (equal to @BS.length (zeroCodeDecode pkt)@ whenever
-- @n - LL_PACKET_ID_SIZE <= maxDecodedBodySize@). Stricter than the decoder:
-- a run cut off by the end of the input is refused, and so is any packet that
-- would decode past @limit@ bytes (checked as the walk goes, so a long
-- all-zero input stops early).
zeroCodeCheckRuns :: Int -> ByteString -> Either ZeroRunProblem Int
zeroCodeCheckRuns limit pkt
  | inputSize <= LL_PACKET_ID_SIZE = if inputSize > limit then Left ZeroRunPastLimit else Right inputSize
  | otherwise = outside LL_PACKET_ID_SIZE LL_PACKET_ID_SIZE
  where
    !inputSize = BS.length pkt
    outside !i !n
      | n > limit = Left ZeroRunPastLimit
      | i >= inputSize = Right n
      | BSU.unsafeIndex pkt i /= 0 = outside (i + 1) (n + 1)
      | otherwise = inRun (i + 1) (n + 1)
    inRun !i !n
      | n > limit = Left ZeroRunPastLimit
      | i >= inputSize = Left ZeroRunCutOff
      | otherwise =
          let !c = BSU.unsafeIndex pkt i
          in if c == 0
               then inRun (i + 1) (n + 256)
               else outside (i + 1) (n + fromIntegral c - 1)

-- | List-based reference implementation retained as a bit-exact test oracle.
zeroCodeDecodeSpec :: ByteString -> ByteString
zeroCodeDecodeSpec pkt
  | BS.length pkt <= LL_PACKET_ID_SIZE = pkt
  | otherwise =
    let (header, body) = BS.splitAt LL_PACKET_ID_SIZE pkt
        decoded = decodeBody (BS.unpack body)
    -- R2-35: cap the decoded body. A crafted run-length stream amplifies (each
    -- extra 0x00 inside a run is worth 256 zeros); `take` over the lazy list
    -- stops materializing the `replicate` runs at the cap, so a
    -- decompression-bomb packet can't blow up off-heap memory. 65536 = the
    -- recv-buffer ceiling; legit packets fit well under it.
    in header <> BS.pack (take maxDecodedBodySize decoded)
  where
    decodeBody :: [Word8] -> [Word8]
    decodeBody [] = []
    decodeBody (0:rest) = run 1 rest
    decodeBody (b:rest) = b : decodeBody rest

    -- Inside a run: `owed` zeros so far. A further 0x00 adds 256; the first
    -- non-zero count N ends the run with N - 1 more; the end of input ends it.
    run :: Int -> [Word8] -> [Word8]
    run owed [] = replicate owed 0
    run owed (0:rest) = run (owed + 256) rest
    run owed (c:rest) = replicate (owed + fromIntegral c - 1) 0 ++ decodeBody rest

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
