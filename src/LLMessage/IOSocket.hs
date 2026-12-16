-- | Socket wrapper types.
-- Replaces lliosocket.h.
module LLMessage.IOSocket
  ( SocketType(..)
  , contextRemoteHostStr
  , contextRemotePortStr
  ) where

-- | Socket type.
data SocketType = STREAM_TCP | DATAGRAM_UDP
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Context key for remote host.
contextRemoteHostStr :: String
contextRemoteHostStr = "remote-host"

-- | Context key for remote port.
contextRemotePortStr :: String
contextRemotePortStr = "remote-port"
