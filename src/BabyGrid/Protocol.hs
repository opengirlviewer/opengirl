{-# LANGUAGE BangPatterns #-}
-- | BabyGrid wire protocol: message types and serialization.
-- Defines the UDP packet format for peer-to-peer texture exchange.
module BabyGrid.Protocol
  ( MsgType(..)
  , ProtocolMsg(..)
  , encodeMsg
  , decodeMsg
  , protocolVersion
  ) where

import Data.Word (Word8, Word16, Word32, Word64)
import qualified Data.ByteString as BS

-- | Protocol version for compatibility checking.
{-# INLINE protocolVersion #-}
protocolVersion :: Word8
protocolVersion = 1

-- | Message types in the BabyGrid protocol.
data MsgType
  = MsgPing           -- ^ Keepalive / peer discovery
  | MsgPong           -- ^ Response to ping
  | MsgHaveTexture    -- ^ Announce texture availability (bloom filter)
  | MsgWantTexture    -- ^ Request a texture by UUID
  | MsgTextureData    -- ^ Texture data chunk
  | MsgTextureEnd     -- ^ End of texture transfer
  | MsgRegionUpdate   -- ^ Peer moved to a new region
  | MsgGoodbye        -- ^ Graceful disconnect
  deriving (Show, Eq, Ord)

-- | Protocol message with payload.
data ProtocolMsg = ProtocolMsg
  { pmType    :: !MsgType
  , pmSeqNum  :: !Word32        -- ^ Sequence number for ordering
  , pmPayload :: !BS.ByteString -- ^ Variable-length payload
  } deriving (Show)

-- | Encode a protocol message to wire format.
-- Format: [version:1][type:1][seq:4][len:2][payload:N]
{-# INLINE encodeMsg #-}
encodeMsg :: ProtocolMsg -> BS.ByteString
encodeMsg msg = BS.pack
  [ protocolVersion
  , msgTypeByte (pmType msg)
  , fromIntegral (pmSeqNum msg)
  , fromIntegral (pmSeqNum msg `div` 256)
  , fromIntegral (pmSeqNum msg `div` 65536)
  , fromIntegral (pmSeqNum msg `div` 16777216)
  , fromIntegral (BS.length (pmPayload msg))
  , fromIntegral (BS.length (pmPayload msg) `div` 256)
  ] <> pmPayload msg

-- | Decode a protocol message from wire format.
{-# INLINE decodeMsg #-}
decodeMsg :: BS.ByteString -> Maybe ProtocolMsg
decodeMsg bs
  | BS.length bs < 8 = Nothing
  | BS.index bs 0 /= protocolVersion = Nothing
  | otherwise = do
      mt <- byteMsgType (BS.index bs 1)
      let seqn = fromIntegral (BS.index bs 2)
               + fromIntegral (BS.index bs 3) * 256
               + fromIntegral (BS.index bs 4) * 65536
               + fromIntegral (BS.index bs 5) * 16777216
          plen = fromIntegral (BS.index bs 6)
               + fromIntegral (BS.index bs 7) * 256
          payload = BS.take plen (BS.drop 8 bs)
      Just (ProtocolMsg mt seqn payload)

-- | Convert message type to byte.
msgTypeByte :: MsgType -> Word8
msgTypeByte MsgPing         = 0x01
msgTypeByte MsgPong         = 0x02
msgTypeByte MsgHaveTexture  = 0x10
msgTypeByte MsgWantTexture  = 0x11
msgTypeByte MsgTextureData  = 0x12
msgTypeByte MsgTextureEnd   = 0x13
msgTypeByte MsgRegionUpdate = 0x20
msgTypeByte MsgGoodbye      = 0xFF

-- | Convert byte to message type.
byteMsgType :: Word8 -> Maybe MsgType
byteMsgType 0x01 = Just MsgPing
byteMsgType 0x02 = Just MsgPong
byteMsgType 0x10 = Just MsgHaveTexture
byteMsgType 0x11 = Just MsgWantTexture
byteMsgType 0x12 = Just MsgTextureData
byteMsgType 0x13 = Just MsgTextureEnd
byteMsgType 0x20 = Just MsgRegionUpdate
byteMsgType 0xFF = Just MsgGoodbye
byteMsgType _    = Nothing
