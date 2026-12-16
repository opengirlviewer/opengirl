{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE BangPatterns #-}
-- | Terrain patch bitstream decode (Stage B2).
--
-- Port of the decode path from Firestorm's LL viewer, specifically:
--   indra/llmessage/patch_code.cpp   (decode_patch_group_header,
--                                     decode_patch_header, decode_patch)
--   indra/llmessage/patch_code.h
--   indra/llcommon/llbitpack.h       (LLBitPack — MSB-first bit reader)
--
-- The bitstream packs bits MSB-first into bytes. Multi-byte fields are split
-- into 8-bit chunks that populate successive bytes of the destination value
-- from LSB upward (so a little-endian U16 is reconstructed as
-- byte0 | (byte1 << 8)).
--
-- Prefix codes for coefficient stream:
--   0      → ZERO        (single zero coefficient)
--   10     → ZERO_EOB    (end-of-block: all remaining zero)
--   110    → POSITIVE    (sign 0) then wbits magnitude
--   111    → NEGATIVE    (sign 1) then wbits magnitude
--
-- quant_wbits layout: high nibble = prequant - 2, low nibble = wbits - 2.
-- END_OF_PATCHES (97) as quant_wbits signals no more patches in this group.
module LLMessage.PatchCode
  ( -- * Constants
    pattern PATCH_SIZE
  , pattern LARGE_PATCH_SIZE
  , pattern NORMAL_PATCH_SIZE
  , pattern TERRAIN_PATCH_STRIDE
  , pattern END_OF_PATCHES
  , pattern ZERO_CODE
  , pattern ZERO_EOB
  , pattern POSITIVE_VALUE
  , pattern NEGATIVE_VALUE
    -- * Headers
  , PatchHeader(..)
  , PatchGroupHeader(..)
  , defaultPatchHeader
  , defaultPatchGroupHeader
    -- * Bit reader
  , BitReader(..)
  , mkBitReader
  , readBits
  , readBits8
    -- * Decoders
  , decodePatchGroupHeader
  , decodePatchHeader
  , decodePatch
  ) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Int (Int32)
import Data.Word (Word8, Word16, Word32)
import GHC.Float (castWord32ToFloat)

-- ============================================================
-- Constants
-- ============================================================

pattern PATCH_SIZE :: Int32
pattern PATCH_SIZE = 16

pattern LARGE_PATCH_SIZE :: Int32
pattern LARGE_PATCH_SIZE = 32

pattern NORMAL_PATCH_SIZE :: Int32
pattern NORMAL_PATCH_SIZE = 16

pattern TERRAIN_PATCH_STRIDE :: Int32
pattern TERRAIN_PATCH_STRIDE = 264

pattern END_OF_PATCHES :: Word8
pattern END_OF_PATCHES = 97

pattern ZERO_CODE :: Word8
pattern ZERO_CODE = 0x0

pattern ZERO_EOB :: Word8
pattern ZERO_EOB = 0x2

pattern POSITIVE_VALUE :: Word8
pattern POSITIVE_VALUE = 0x6

pattern NEGATIVE_VALUE :: Word8
pattern NEGATIVE_VALUE = 0x7

-- ============================================================
-- Patch headers (wire types)
-- ============================================================

-- | Corresponds to LLGroupHeader.
data PatchGroupHeader = PatchGroupHeader
  { pghStride      :: !Word16
  , pghPatchSize   :: !Word8
  , pghLayerType   :: !Word8
  } deriving (Show, Eq)

defaultPatchGroupHeader :: PatchGroupHeader
defaultPatchGroupHeader = PatchGroupHeader
  { pghStride = fromIntegral TERRAIN_PATCH_STRIDE
  , pghPatchSize = fromIntegral PATCH_SIZE
  , pghLayerType = 0
  }

-- | Corresponds to LLPatchHeader. phPatchIDs is U32 (Aurora Sim compat,
-- matches the FS <FS:CR> patch widening from U16).
data PatchHeader = PatchHeader
  { phQuantWBits :: !Word8     -- ^ bits 0-3 = wbits-2; bits 4-7 = prequant-2.
  , phDCOffset   :: !Float
  , phRange      :: !Word16
  , phPatchIDs   :: !Word32    -- ^ packed X/Y patch coords.
  } deriving (Show, Eq)

defaultPatchHeader :: PatchHeader
defaultPatchHeader = PatchHeader
  { phQuantWBits = 136
  , phDCOffset = 0.0
  , phRange = 0
  , phPatchIDs = 0
  }

-- ============================================================
-- Bit reader — MSB-first, byte-aligned start.
-- ============================================================

-- | Invariant: brBitOff ∈ [0..7]. brBitOff = bits already consumed from
-- the MSB of brBytes[brByteOff], so 0 means we're about to read the MSB.
data BitReader = BitReader
  { brBytes   :: !ByteString
  , brByteOff :: !Int
  , brBitOff  :: !Int
  } deriving (Show)

mkBitReader :: ByteString -> BitReader
mkBitReader bs = BitReader bs 0 0

-- | Bits not yet consumed.
bitsLeft :: BitReader -> Int
bitsLeft (BitReader bs bo bi) = max 0 ((BS.length bs - bo) * 8 - bi)

-- | Read up to 8 bits from the stream MSB-first, returned in the LOW n
-- positions of the result. Underflow past end-of-buffer returns zero bits
-- (LLBitPack would overread on the encoder side; decoder protection here).
readBits8 :: Int -> BitReader -> (Word8, BitReader)
readBits8 n0 br0 = go n0 0 br0
  where
    go 0 !acc !br = (acc, br)
    go n !acc (BitReader bs bo bi)
      | bo >= BS.length bs = (acc `shiftL` n, BitReader bs bo bi)
      | otherwise =
          let !byte = BS.index bs bo
              !bit  = (byte `shiftR` (7 - bi)) .&. 1
              !acc' = (acc `shiftL` 1) .|. bit
              !bi'  = bi + 1
              (!bo', !bi'') = if bi' == 8 then (bo + 1, 0) else (bo, bi')
          in go (n - 1) acc' (BitReader bs bo' bi'')

-- | Read an arbitrary 0..32 bit field, matching LLBitPack semantics:
-- the stream is processed 8 bits at a time, each chunk populating the
-- next byte of the output value from LSB upward. Result holds the
-- decoded value in its low 'total_dsize' bits.
--
-- For fields ≤ 8 bits, this is just readBits8 promoted to Word32.
-- For fields 9..16, byte0 gets first 8 bits, byte1 gets next (total-8).
-- etc. Matches the decode_patch_header U16 range / U32 dc_offset reads.
readBits :: Int -> BitReader -> (Word32, BitReader)
readBits totalN br0 = go totalN 0 0 br0
  where
    go 0 _ !acc !br = (acc, br)
    go n !byteIdx !acc !br
      | n <= 8 =
          let (chunk, br') = readBits8 n br
          in (acc .|. (fromIntegral chunk `shiftL` (byteIdx * 8)), br')
      | otherwise =
          let (chunk, br') = readBits8 8 br
              !acc' = acc .|. (fromIntegral chunk `shiftL` (byteIdx * 8))
          in go (n - 8) (byteIdx + 1) acc' br'

-- ============================================================
-- Header decoders
-- ============================================================

-- | Decode the group header: stride (U16), patch_size (U8), layer_type (U8).
-- Mirrors decode_patch_group_header (little-endian branch).
decodePatchGroupHeader :: BitReader -> (PatchGroupHeader, BitReader)
decodePatchGroupHeader br0 =
  let (stride,    br1) = readBits 16 br0
      (patchSize, br2) = readBits  8 br1
      (layerType, br3) = readBits  8 br2
  in  ( PatchGroupHeader
          { pghStride    = fromIntegral stride
          , pghPatchSize = fromIntegral patchSize
          , pghLayerType = fromIntegral layerType
          }
      , br3
      )

-- | Decode a single patch header: quant_wbits(U8); unless END_OF_PATCHES,
-- also dc_offset(F32), range(U16), patchids(U10 normal / U32 large).
-- Returns Nothing when the leading byte is END_OF_PATCHES (caller stops).
decodePatchHeader
  :: Bool            -- ^ True for large 32×32 patches (FS Aurora Sim).
  -> BitReader
  -> (Maybe PatchHeader, BitReader)
decodePatchHeader isLarge br0
  -- Fewer than 8 bits left: the stream ended without END_OF_PATCHES. Stop here. readBits8 pads past the end
  -- with zero bits and does not advance, so reading on gave quant_wbits 0 and an all-zero patch forever,
  -- and the caller's patch loop never ended (one cut-short LayerData packet hung its thread).
  | bitsLeft br0 < 8 = (Nothing, br0)
  | otherwise =
  let (qwb, br1) = readBits8 8 br0
  in if qwb == END_OF_PATCHES
       then (Nothing, br1)
       else
         let (dcBits, br2) = readBits 32 br1
             !dcOff        = castWord32ToFloat dcBits
             (range,  br3) = readBits 16 br2
             idsBits       = if isLarge then 32 else 10
             (pids,   br4) = readBits idsBits br3
         in  ( Just PatchHeader
                 { phQuantWBits = qwb
                 , phDCOffset   = dcOff
                 , phRange      = fromIntegral range
                 , phPatchIDs   = pids
                 }
             , br4
             )

-- ============================================================
-- Patch coefficient decoder
-- ============================================================

-- | Decode patchSize*patchSize signed-int coefficients from the
-- bitstream using the prefix tree. wbits == (ph.quant_wbits & 0xf) + 2.
-- Returns the coefficient list (length == patchSize*patchSize) and the
-- advanced reader. Mirrors decode_patch (little-endian branch).
decodePatch
  :: Int            -- ^ patchSize (16 for normal SL region)
  -> Int            -- ^ wbits magnitude width per nonzero coefficient
  -> BitReader
  -> ([Int32], BitReader)
decodePatch patchSize wbits = go 0 []
  where
    total = patchSize * patchSize
    go :: Int -> [Int32] -> BitReader -> ([Int32], BitReader)
    go !i !acc !br
      | i >= total = (reverse acc, br)
      | otherwise =
          let (b1, br1) = readBits8 1 br
          in if b1 == 0
               then go (i + 1) (0 : acc) br1
               else
                 let (b2, br2) = readBits8 1 br1
                 in if b2 == 0
                      then (reverse acc ++ replicate (total - i) 0, br2)
                      else
                        let (sgn, br3) = readBits8 1 br2
                            (mag, br4) = readBits wbits br3
                            !signed = if sgn == 0
                                        then fromIntegral mag :: Int32
                                        else negate (fromIntegral mag)
                        in go (i + 1) (signed : acc) br4
