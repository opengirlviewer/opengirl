{-# LANGUAGE PatternSynonyms #-}
-- | Reliable packet acknowledgment tracking.
-- Replaces llpacketack.h. Tracks reliable packets awaiting acknowledgment,
-- with timeout-based retransmission support.
module LLMessage.PacketAck
  ( -- * Types
    PacketID
  , ReliablePacketParams(..)
  , ReliablePacket(..)
    -- * Construction
  , defaultReliableParams
  , newReliablePacket
    -- * Constants
  , pattern LL_MAX_OUT_PACKET_ID
  , pattern LL_MAX_RESENT_PACKETS_PER_FRAME
  , pattern LL_MAX_ACKED_PACKETS_PER_FRAME
  , pattern LL_COLLECT_ACK_TIME_MAX
  , pattern LL_ERR_CIRCUIT_GONE
  , pattern LL_ERR_TCP_TIMEOUT
    -- * Ping constants
  , pattern LL_AVERAGED_PING_ALPHA
  , pattern LL_AVERAGED_PING_MAX
  , pattern LL_AVERAGED_PING_MIN
  , pattern INITIAL_PING_VALUE_MSEC
  ) where

import Data.Word (Word8, Word32)
import Data.Int (Int32)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import LLMessage.Host (LLHost, nullHost)

-- | Packet ID type (same as TPACKETID in C++).
type PacketID = Word32

-- ============================================================
-- Constants
-- ============================================================

pattern LL_MAX_OUT_PACKET_ID :: Word32
pattern LL_MAX_OUT_PACKET_ID = 0x01000000

pattern LL_MAX_RESENT_PACKETS_PER_FRAME :: Int32
pattern LL_MAX_RESENT_PACKETS_PER_FRAME = 100

pattern LL_MAX_ACKED_PACKETS_PER_FRAME :: Int32
pattern LL_MAX_ACKED_PACKETS_PER_FRAME = 200

pattern LL_COLLECT_ACK_TIME_MAX :: Float
pattern LL_COLLECT_ACK_TIME_MAX = 2.0

pattern LL_ERR_CIRCUIT_GONE :: Int32
pattern LL_ERR_CIRCUIT_GONE = -23017

pattern LL_ERR_TCP_TIMEOUT :: Int32
pattern LL_ERR_TCP_TIMEOUT = -23016

pattern LL_AVERAGED_PING_ALPHA :: Float
pattern LL_AVERAGED_PING_ALPHA = 0.2

pattern LL_AVERAGED_PING_MAX :: Float
pattern LL_AVERAGED_PING_MAX = 2000.0

pattern LL_AVERAGED_PING_MIN :: Float
pattern LL_AVERAGED_PING_MIN = 100.0

pattern INITIAL_PING_VALUE_MSEC :: Word32
pattern INITIAL_PING_VALUE_MSEC = 1000

-- ============================================================
-- Reliable packet parameters
-- ============================================================

-- | Parameters for a reliable packet transmission.
data ReliablePacketParams = ReliablePacketParams
  { rppHost          :: !LLHost
  , rppRetries       :: !Int32
  , rppPingBasedRetry :: !Bool
  , rppTimeout       :: !Float   -- ^ Timeout in seconds
  , rppMessageName   :: !String
  } deriving (Show, Eq)

-- | Default reliable packet parameters.
defaultReliableParams :: ReliablePacketParams
defaultReliableParams = ReliablePacketParams
  { rppHost = nullHost
  , rppRetries = 0
  , rppPingBasedRetry = True
  , rppTimeout = 0.0
  , rppMessageName = ""
  }

-- ============================================================
-- Reliable packet
-- ============================================================

-- | A packet awaiting acknowledgment.
data ReliablePacket = ReliablePacket
  { rpBuffer         :: !ByteString
  , rpHost           :: !LLHost
  , rpPacketID       :: !PacketID
  , rpRetries        :: !Int32
  , rpPingBasedRetry :: !Bool
  , rpTimeout        :: !Float
  , rpExpirationTime :: !Double
  , rpMessageName    :: !String
  } deriving (Show, Eq)

-- | Create a new reliable packet from buffer and params.
newReliablePacket :: ByteString -> ReliablePacketParams -> PacketID -> Double -> ReliablePacket
newReliablePacket buf params pid expTime = ReliablePacket
  { rpBuffer = buf
  , rpHost = rppHost params
  , rpPacketID = pid
  , rpRetries = rppRetries params
  , rpPingBasedRetry = rppPingBasedRetry params
  , rpTimeout = rppTimeout params
  , rpExpirationTime = expTime
  , rpMessageName = rppMessageName params
  }
