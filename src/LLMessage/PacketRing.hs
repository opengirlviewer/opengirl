{-# LANGUAGE PatternSynonyms #-}
-- | LLPacketRing replacement — ring buffer for network packet I/O.
-- Replaces llpacketring.h + llpacketbuffer.h.
-- Buffers incoming packets and tracks byte statistics.
module LLMessage.PacketRing
  ( -- * Types
    PacketBuffer(..)
  , PacketRing(..)
    -- * Construction
  , newPacketBuffer
  , newPacketRing
    -- * Buffer operations
  , ringAddInbound
  , ringGetNextInbound
  , ringGetNumBuffered
  , ringGetNumBufferedBytes
    -- * Statistics
  , ringGetActualInBytes
  , ringGetActualOutBytes
  , ringResetActualIn
  , ringResetActualOut
  , ringAddActualIn
  , ringAddActualOut
    -- * Packet drop simulation
  , ringSetDropPercentage
  , ringGetDropPercentage
    -- * Constants
  , pattern NET_BUFFER_SIZE
  ) where

import Data.IORef
import Data.Int (Int32)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import LLMessage.Host (LLHost, nullHost)

-- | Network buffer size constant.
pattern NET_BUFFER_SIZE :: Int
pattern NET_BUFFER_SIZE = 0x2000  -- 8192

-- ============================================================
-- Packet buffer — a single received packet
-- ============================================================

-- | A buffered network packet with payload and source host.
data PacketBuffer = PacketBuffer
  { pbData     :: !ByteString
  , pbHost     :: !LLHost
  , pbRecvIF   :: !LLHost    -- ^ Receiving interface
  } deriving (Show, Eq)

-- | Create a packet buffer from raw data and host.
newPacketBuffer :: ByteString -> LLHost -> PacketBuffer
newPacketBuffer dat host = PacketBuffer
  { pbData = dat
  , pbHost = host
  , pbRecvIF = nullHost
  }

-- ============================================================
-- Packet ring — ring buffer for network I/O
-- ============================================================

-- | Ring buffer managing inbound packet buffering and statistics.
data PacketRing = PacketRing
  { prBuffered       :: !(IORef [PacketBuffer])  -- ^ Buffered inbound packets
  , prNumBuffered    :: !(IORef Int32)
  , prNumBufferedBytes :: !(IORef Int32)
  , prNumDropped     :: !(IORef Int32)
  , prActualBytesIn  :: !(IORef Int32)
  , prActualBytesOut :: !(IORef Int32)
  , prDropPercentage :: !(IORef Float)
  , prLastSender     :: !(IORef LLHost)
  , prLastRecvIF     :: !(IORef LLHost)
  }

-- | Create a new empty packet ring.
newPacketRing :: IO PacketRing
newPacketRing = PacketRing
  <$> newIORef []
  <*> newIORef 0
  <*> newIORef 0
  <*> newIORef 0
  <*> newIORef 0
  <*> newIORef 0
  <*> newIORef 0.0
  <*> newIORef nullHost
  <*> newIORef nullHost

-- | Add an inbound packet to the ring buffer.
ringAddInbound :: PacketRing -> PacketBuffer -> IO ()
ringAddInbound pr pb = do
  modifyIORef' (prBuffered pr) (++ [pb])
  modifyIORef' (prNumBuffered pr) (+ 1)
  modifyIORef' (prNumBufferedBytes pr) (+ fromIntegral (BS.length (pbData pb)))

-- | Get the next inbound packet from the ring buffer (FIFO).
ringGetNextInbound :: PacketRing -> IO (Maybe PacketBuffer)
ringGetNextInbound pr = do
  buf <- readIORef (prBuffered pr)
  case buf of
    []     -> pure Nothing
    (p:ps) -> do
      writeIORef (prBuffered pr) ps
      modifyIORef' (prNumBuffered pr) (subtract 1)
      modifyIORef' (prNumBufferedBytes pr) (subtract (fromIntegral (BS.length (pbData p))))
      writeIORef (prLastSender pr) (pbHost p)
      writeIORef (prLastRecvIF pr) (pbRecvIF p)
      pure (Just p)

-- | Get the number of buffered packets.
ringGetNumBuffered :: PacketRing -> IO Int32
ringGetNumBuffered pr = readIORef (prNumBuffered pr)

-- | Get total bytes buffered.
ringGetNumBufferedBytes :: PacketRing -> IO Int32
ringGetNumBufferedBytes pr = readIORef (prNumBufferedBytes pr)

-- ============================================================
-- Byte statistics
-- ============================================================

-- | Get actual bytes received.
ringGetActualInBytes :: PacketRing -> IO Int32
ringGetActualInBytes pr = readIORef (prActualBytesIn pr)

-- | Get actual bytes sent.
ringGetActualOutBytes :: PacketRing -> IO Int32
ringGetActualOutBytes pr = readIORef (prActualBytesOut pr)

-- | Get and reset actual inbound bytes.
ringResetActualIn :: PacketRing -> IO Int32
ringResetActualIn pr = do
  v <- readIORef (prActualBytesIn pr)
  writeIORef (prActualBytesIn pr) 0
  pure v

-- | Get and reset actual outbound bytes.
ringResetActualOut :: PacketRing -> IO Int32
ringResetActualOut pr = do
  v <- readIORef (prActualBytesOut pr)
  writeIORef (prActualBytesOut pr) 0
  pure v

-- | Add to actual inbound byte counter.
ringAddActualIn :: PacketRing -> Int32 -> IO ()
ringAddActualIn pr n = modifyIORef' (prActualBytesIn pr) (+ n)

-- | Add to actual outbound byte counter.
ringAddActualOut :: PacketRing -> Int32 -> IO ()
ringAddActualOut pr n = modifyIORef' (prActualBytesOut pr) (+ n)

-- ============================================================
-- Packet drop simulation
-- ============================================================

-- | Set the percentage of packets to drop (0.0 - 100.0).
ringSetDropPercentage :: PacketRing -> Float -> IO ()
ringSetDropPercentage pr pct = writeIORef (prDropPercentage pr) pct

-- | Get the current drop percentage.
ringGetDropPercentage :: PacketRing -> IO Float
ringGetDropPercentage pr = readIORef (prDropPercentage pr)
