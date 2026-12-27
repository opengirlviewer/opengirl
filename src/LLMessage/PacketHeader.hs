{-# LANGUAGE PatternSynonyms #-}
-- | The receive side of the UDP packet header, in one place.
--
-- A datagram, as Linden's viewer builds and reads it (message.cpp checkMessages,
-- lltemplatemessagereader.cpp decodeTemplate / decodeData, lltemplatemessagebuilder.cpp
-- buildMessage):
--
-- @
--   byte 0      flags (0x80 zero-coded, 0x40 reliable, 0x20 resent, 0x10 ACKs appended)
--   bytes 1-4   sequence number, U32 big-endian
--   byte 5      offset: the number of extra-header bytes
--   ---- zero-coded from here on when the flag is set ----
--   message number: High 1 byte, Medium FF n, Low and Fixed FF FF + U16 big-endian
--   extra header: 'offset' bytes, AFTER the message number
--   body
--   ---- not zero-coded ----
--   appended ACKs: U32 big-endian each, then a U8 count (only with the ACK flag)
-- @
--
-- So the order on receive is: take the ACK tail off the RAW datagram, zero-decode, read the
-- message number at decoded byte 6, skip 'offset' decoded bytes, then the body. Byte 5 is in the
-- six plain bytes, so it is the same before and after zero-decoding.
--
-- Every function here is total: an offset that runs past the datagram is a 'Left', never an
-- index error. With offset 0 every function returns exactly the bytes a fixed 6-byte header drop
-- returns, so traffic without an extra header (all of it today) is read as before.
module LLMessage.PacketHeader
  ( -- * The whole receive split
    Received(..)
  , RecvReject(..)
  , decodeReceived
    -- * The pieces, in the order the receive path calls them
  , pattern PACKET_OFFSET_BYTE
  , extraHeaderLen
  , stripAppendedAcks
  , decodeAfterAcks
  , messageNumberWidth
  , splitExtraHeader
  ) where

import Data.Bits (shiftL, testBit, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Word (Word8, Word32)

import LLMessage.Circuit (pattern LL_ACK_FLAG, pattern LL_PACKET_ID_SIZE)
import LLMessage.ZeroCoding (zeroCodeDecode)

-- | Index of the offset byte (Linden's PHL_OFFSET).
pattern PACKET_OFFSET_BYTE :: Int
pattern PACKET_OFFSET_BYTE = 5

-- | One received datagram, split.
data Received = Received
  { rcvFlags  :: !Word8
  , rcvSeq    :: !Word32
  , rcvOffset :: !Int          -- ^ byte 5
  , rcvAcks   :: [Word32]      -- ^ appended ACKs, in wire order
  , rcvExtra  :: ByteString    -- ^ the extra header (zero-decoded); empty when the offset is 0
  , rcvBody   :: ByteString    -- ^ message number ++ body, the extra header taken out
  } deriving (Eq, Show)

-- | Why a datagram cannot be split.
data RecvReject
  = RecvRunt !Int                -- ^ fewer than 6 bytes (the length)
  | RecvExtraPastEnd !Int !Int   -- ^ the offset, and the decoded bytes after the 6-byte header:
                                 --   the message number plus the extra header do not fit
  deriving (Eq, Show)

-- | Byte 5, or 0 for a datagram too short to have one.
extraHeaderLen :: ByteString -> Int
extraHeaderLen raw
  | BS.length raw > PACKET_OFFSET_BYTE = fromIntegral (BS.index raw PACKET_OFFSET_BYTE)
  | otherwise                          = 0
{-# INLINE extraHeaderLen #-}

-- | Take the appended ACKs off the end of the RAW datagram (before zero-decoding). A count that
-- would reach into the 6-byte header leaves the datagram as it is, with no ACKs.
stripAppendedAcks :: Word8 -> ByteString -> (ByteString, [Word32])
stripAppendedAcks flags pkt
  | (flags .&. LL_ACK_FLAG) == 0 = (pkt, [])
  | BS.length pkt < LL_PACKET_ID_SIZE + 1 = (pkt, [])
  | otherwise =
    let len = BS.length pkt
        ackCount = fromIntegral (BS.index pkt (len - 1)) :: Int
        ackBytes = ackCount * 4
        ackStart = len - 1 - ackBytes
    in if ackStart < LL_PACKET_ID_SIZE
       then (pkt, [])
       else let stripped = BS.take ackStart pkt
                acks = [ be32 pkt (ackStart + i * 4) | i <- [0..ackCount-1] ]
            in (stripped, acks)
{-# INLINE stripAppendedAcks #-}

-- | Zero-decode (when flag bit 7 is set) a datagram whose ACK tail is already off, then split
-- what follows the 6 plain header bytes into (extra header, message number ++ body).
-- The second argument is the offset (byte 5). With offset 0 nothing is forced here: the
-- decoded bytes are evaluated only when the caller reads them.
decodeAfterAcks :: Word8 -> Int -> ByteString -> Either RecvReject (ByteString, ByteString)
decodeAfterAcks flags off stripped =
  let decoded     = if testBit flags 7 then zeroCodeDecode stripped else stripped
      afterHeader = BS.drop LL_PACKET_ID_SIZE decoded
  in case splitExtraHeader off afterHeader of
       Just r  -> Right r
       Nothing -> Left (RecvExtraPastEnd off (BS.length afterHeader))
{-# INLINE decodeAfterAcks #-}

-- | Width of the message number at the start of a decoded message: 1 (High), 2 (Medium,
-- @FF n@ with n /= FF) or 4 (@FF FF@ + U16). 'Nothing' when the bytes end inside it.
messageNumberWidth :: ByteString -> Maybe Int
messageNumberWidth b
  | BS.null b             = Nothing
  | BS.index b 0 /= 0xFF  = Just 1
  | BS.length b < 2       = Nothing
  | BS.index b 1 /= 0xFF  = Just 2
  | BS.length b < 4       = Nothing
  | otherwise             = Just 4
{-# INLINE messageNumberWidth #-}

-- | @splitExtraHeader offset msg@: msg = the decoded bytes after the 6-byte header (message
-- number, extra header, body). Returns (extra header, message number ++ body).
-- Offset 0 returns msg unchanged, whatever it holds. A non-zero offset needs a whole message
-- number and at least 'offset' bytes after it, else 'Nothing'.
splitExtraHeader :: Int -> ByteString -> Maybe (ByteString, ByteString)
splitExtraHeader off msg
  | off <= 0  = Just (BS.empty, msg)
  | otherwise = case messageNumberWidth msg of
      Nothing -> Nothing
      Just w
        | BS.length msg - w < off -> Nothing
        | otherwise ->
            let (num, rest)     = BS.splitAt w msg
                (extra, body)   = BS.splitAt off rest
            in Just (extra, num <> body)
{-# INLINE splitExtraHeader #-}

-- | The whole receive split of one raw datagram: 'stripAppendedAcks', then 'decodeAfterAcks'
-- with byte 5. The live receive path ('Viewer.UdpCircuit.handlePacket') calls the same two
-- functions in the same order.
decodeReceived :: ByteString -> Either RecvReject Received
decodeReceived raw
  | BS.length raw < LL_PACKET_ID_SIZE = Left (RecvRunt (BS.length raw))
  | otherwise =
      let flags           = BS.index raw 0
          off             = extraHeaderLen raw
          (stripped, acks) = stripAppendedAcks flags raw
      in case decodeAfterAcks flags off stripped of
           Left e              -> Left e
           Right (extra, body) -> Right (Received flags (be32 raw 1) off acks extra body)
{-# INLINE decodeReceived #-}

-- Big-endian U32 at an offset the caller has bounds-checked.
be32 :: ByteString -> Int -> Word32
be32 bs o =
  (fromIntegral (BS.index bs o) `shiftL` 24) .|.
  (fromIntegral (BS.index bs (o + 1)) `shiftL` 16) .|.
  (fromIntegral (BS.index bs (o + 2)) `shiftL` 8) .|.
   fromIntegral (BS.index bs (o + 3))
{-# INLINE be32 #-}
