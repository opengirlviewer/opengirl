{-# LANGUAGE PatternSynonyms #-}
-- | Network constants and types.
-- Replaces net.h + machine.h. Cross-platform networking constants.
module LLMessage.NetConstants
  ( -- * Buffer sizes
    pattern NET_BUFFER_SIZE
  , pattern NET_CODED_BUF_SIZE
  , pattern MTUBYTES
  , pattern ETHERNET_MTU_BYTES
    -- * Socket constants
  , pattern NET_USE_OS_ASSIGNED_PORT
  , pattern INVALID_SOCKET
    -- * Error codes
  , pattern NET_SOCKET_ERROR
    -- * Message flags
  , pattern MSG_NOSIGNAL
    -- * Timing
  , pattern SEC_PER_DAY
  , pattern SEC_PER_HOUR
  , pattern SEC_PER_MIN
  , pattern USEC_PER_SEC
  , pattern USEC_PER_MIN
  , pattern USEC_PER_FRAME_TARGET
    -- * Conversions
  , pattern SEC_TO_MICROSEC
  , pattern MICROSEC_TO_SEC
  ) where

import Data.Word (Word32)
import Data.Int (Int32)

-- Buffer sizes
pattern NET_BUFFER_SIZE :: Int32
pattern NET_BUFFER_SIZE = 0x2000  -- 8192

pattern NET_CODED_BUF_SIZE :: Int32
pattern NET_CODED_BUF_SIZE = 0x4000  -- 16384 (double for zero coding)

pattern MTUBYTES :: Int32
pattern MTUBYTES = 1200

pattern ETHERNET_MTU_BYTES :: Int32
pattern ETHERNET_MTU_BYTES = 1500

-- Socket constants
pattern NET_USE_OS_ASSIGNED_PORT :: Int32
pattern NET_USE_OS_ASSIGNED_PORT = 0

pattern INVALID_SOCKET :: Int32
pattern INVALID_SOCKET = -1

pattern NET_SOCKET_ERROR :: Int32
pattern NET_SOCKET_ERROR = -1

-- Message flag (suppress SIGPIPE on Unix)
pattern MSG_NOSIGNAL :: Int32
pattern MSG_NOSIGNAL = 0

-- Timing constants
pattern SEC_PER_DAY :: Word32
pattern SEC_PER_DAY = 86400

pattern SEC_PER_HOUR :: Word32
pattern SEC_PER_HOUR = 3600

pattern SEC_PER_MIN :: Word32
pattern SEC_PER_MIN = 60

pattern USEC_PER_SEC :: Word32
pattern USEC_PER_SEC = 1000000

pattern USEC_PER_MIN :: Word32
pattern USEC_PER_MIN = 60000000

pattern USEC_PER_FRAME_TARGET :: Word32
pattern USEC_PER_FRAME_TARGET = 16667  -- ~60fps

-- Conversion factors
pattern SEC_TO_MICROSEC :: Double
pattern SEC_TO_MICROSEC = 1000000.0

pattern MICROSEC_TO_SEC :: Double
pattern MICROSEC_TO_SEC = 0.000001
