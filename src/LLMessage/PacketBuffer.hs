-- | Packet buffer for delayed/resent packets.
-- Replaces llpacketbuffer.h.
module LLMessage.PacketBuffer
  ( PacketBuffer(..)
  , newPacketBuffer
  ) where

import qualified Data.ByteString as BS
import LLMessage.Host (LLHost, nullHost)

-- | A buffered packet with host info.
data PacketBuffer = PacketBuffer
  { pbData         :: !BS.ByteString
  , pbHost         :: !LLHost
  , pbReceivingIF  :: !LLHost
  } deriving (Show, Eq)

-- | Create a new packet buffer from data and host.
newPacketBuffer :: LLHost -> BS.ByteString -> PacketBuffer
newPacketBuffer host dat = PacketBuffer
  { pbData = dat
  , pbHost = host
  , pbReceivingIF = nullHost
  }
