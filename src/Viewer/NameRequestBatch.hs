-- | UUIDNameRequest batching (BoxName-A 2026-10-24) — the PURE half.
--
-- message_template.msg line 5245: @UUIDNameRequest Low 235 NotTrusted Unencoded@ with one
-- @UUIDNameBlock Variable { ID LLUUID }@. A Variable block's count is ONE byte, so the old
-- sender, which put every id it was given into one packet, wrote a wrapped count past 255
-- (a garbage packet) and, well before that, a packet far bigger than one UDP datagram
-- should be (the buddy list at login, a whole group's member list).
--
-- Now: at most 'nameRequestBatchSize' ids per packet, each packet with its own count.
-- One packet's bytes are exactly the old builder's: flags 0x40, seq U32 BE, extra 0,
-- @FF FF 00 EB@, count U8, count x 16 id bytes. 50 ids = 811 bytes.
--
-- Leaf module (bytestring only) so the test binary's link graph is unchanged. All exports
-- carry @{-# INLINE #-}@ per the CLAUDE.md extraction rule.
module Viewer.NameRequestBatch
  ( nameRequestBatchSize
  , nameRequestBatches
  , nameRequestPacket
  ) where

import qualified Data.ByteString as BS
import Data.Bits (shiftR)
import Data.Word (Word8, Word32)

-- | Most ids in one UUIDNameRequest.
{-# INLINE nameRequestBatchSize #-}
nameRequestBatchSize :: Int
nameRequestBatchSize = 50

-- | The ids, in order, split into packets of at most 'nameRequestBatchSize'. No empty packet.
{-# INLINE nameRequestBatches #-}
nameRequestBatches :: [a] -> [[a]]
nameRequestBatches [] = []
nameRequestBatches xs = let (a, b) = splitAt nameRequestBatchSize xs in a : nameRequestBatches b

-- | One UUIDNameRequest (reliable) carrying the given raw 16-byte ids. The count byte is the
-- list length, so callers pass one batch from 'nameRequestBatches'.
{-# INLINE nameRequestPacket #-}
nameRequestPacket :: Word32 -> [[Word8]] -> BS.ByteString
nameRequestPacket seqNum ids = BS.pack $ concat
  [ [0x40]                                              -- LL_RELIABLE_FLAG
  , [ fromIntegral (seqNum `shiftR` k) | k <- [24, 16, 8, 0] ]
  , [0]
  , [0xFF, 0xFF, 0x00, 0xEB]                            -- Low 235
  , [fromIntegral (length ids)]                         -- Block count
  , concat ids
  ]
