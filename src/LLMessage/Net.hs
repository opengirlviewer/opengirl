-- | Network constants and utility functions.
-- Replaces net.h.
module LLMessage.Net
  ( -- * Constants
    pattern NET_USE_OS_ASSIGNED_PORT
  , pattern ETHERNET_MTU_BYTES
  , pattern PORT_DISCOVERY_RANGE_MIN
  , pattern PORT_DISCOVERY_RANGE_MAX
    -- * Address constants
  , loopbackAddressString
  , broadcastAddressString
  ) where

import Data.Word (Word32)

pattern NET_USE_OS_ASSIGNED_PORT :: Int
pattern NET_USE_OS_ASSIGNED_PORT = 0

pattern ETHERNET_MTU_BYTES :: Int
pattern ETHERNET_MTU_BYTES = 1500

pattern PORT_DISCOVERY_RANGE_MIN :: Word32
pattern PORT_DISCOVERY_RANGE_MIN = 13000

pattern PORT_DISCOVERY_RANGE_MAX :: Word32
pattern PORT_DISCOVERY_RANGE_MAX = 13050

-- | Loopback address string.
loopbackAddressString :: String
loopbackAddressString = "127.0.0.1"

-- | Broadcast address string.
broadcastAddressString :: String
broadcastAddressString = "255.255.255.255"
