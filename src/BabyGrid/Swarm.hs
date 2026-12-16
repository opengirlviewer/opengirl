{-# LANGUAGE BangPatterns #-}
-- | BabyGrid swarm management: peer discovery, lifecycle, statistics.
-- This is the main entry point for the BabyGrid P2P texture system.
module BabyGrid.Swarm
  ( SwarmHandle
  , startSwarm
  , stopSwarm
  , swarmUpdateRegion
  , swarmGetStats
  , swarmIsRunning
  , swarmCheckTexture
  , swarmOfferTexture
  ) where

import Data.IORef
import Data.Word (Word64)
import qualified Data.ByteString as BS

import BabyGrid.Types
import BabyGrid.Transfer
import BabyGrid.BloomFilter
import BabyGrid.DiskCache

-- | Handle to a running BabyGrid swarm instance.
data SwarmHandle = SwarmHandle
  { shConfig       :: !SwarmConfig
  , shRunning      :: !(IORef Bool)
  , shPeerCount    :: !(IORef Int)
  , shBloom        :: !BloomFilter
  , shDiskCache    :: !DiskCache
  , shTransfer     :: !TransferStats
  , shRegion       :: !(IORef Word64)
  }

-- | Start the BabyGrid swarm with the given configuration.
-- Initializes peer discovery, DHT, bloom filter, and disk cache.
-- Returns a handle for interacting with the swarm.
{-# INLINE startSwarm #-}
startSwarm :: SwarmConfig -> IO SwarmHandle
startSwarm cfg = do
  running <- newIORef True
  peerCount <- newIORef 0
  bloom <- newBloomFilter
  diskCache <- newDiskCache (scCacheDir cfg)
  transfer <- newTransferStats
  region <- newIORef (scRegionHandle cfg)
  -- In production, this would:
  -- 1. Bind a UDP socket on scListenPort
  -- 2. Start the peer discovery thread (DHT bootstrap)
  -- 3. Start the receive loop for incoming messages
  -- 4. Start the keepalive/heartbeat thread
  pure SwarmHandle
    { shConfig    = cfg
    , shRunning   = running
    , shPeerCount = peerCount
    , shBloom     = bloom
    , shDiskCache = diskCache
    , shTransfer  = transfer
    , shRegion    = region
    }

-- | Stop the BabyGrid swarm gracefully.
-- Sends goodbye messages to all connected peers, closes sockets,
-- and flushes the disk cache index.
{-# INLINE stopSwarm #-}
stopSwarm :: SwarmHandle -> IO ()
stopSwarm sh = do
  wasRunning <- readIORef (shRunning sh)
  if not wasRunning then pure ()
  else do
    writeIORef (shRunning sh) False
    writeIORef (shPeerCount sh) 0
    bloomClear (shBloom sh)
    -- In production: send MsgGoodbye to all peers, close UDP socket

-- | Update the current region in the swarm.
-- Called on teleport to update peer locality.
{-# INLINE swarmUpdateRegion #-}
swarmUpdateRegion :: SwarmHandle -> Word64 -> IO ()
swarmUpdateRegion sh regionHandle = do
  writeIORef (shRegion sh) regionHandle
  -- In production: broadcast MsgRegionUpdate to connected peers

-- | Get current swarm statistics.
{-# INLINE swarmGetStats #-}
swarmGetStats :: SwarmHandle -> IO SwarmStats
swarmGetStats sh = do
  peers <- readIORef (shPeerCount sh)
  (served, received, bwSaved) <- getTransferStats (shTransfer sh)
  pure SwarmStats
    { ssConnectedPeers   = peers
    , ssTexturesServed   = served
    , ssTexturesReceived = received
    , ssBandwidthSaved   = bwSaved
    }

-- | Check if the swarm is currently running.
{-# INLINE swarmIsRunning #-}
swarmIsRunning :: SwarmHandle -> IO Bool
swarmIsRunning sh = readIORef (shRunning sh)

-- | Check the swarm for a texture before falling back to CDN.
-- Returns the texture data if found on a peer, Nothing otherwise.
{-# INLINE swarmCheckTexture #-}
swarmCheckTexture :: SwarmHandle -> BS.ByteString -> IO TransferResult
swarmCheckTexture sh uuid = do
  running <- readIORef (shRunning sh)
  if not running then pure TransferNotFound
  else do
    -- First check local disk cache
    let uuidStr = show (BS.unpack uuid)  -- simplified UUID string
    cached <- diskCacheLookup (shDiskCache sh) uuidStr
    case cached of
      Just texData -> pure (TransferOk texData)
      Nothing -> requestFromPeers (shTransfer sh) uuid

-- | Offer a decoded texture to the swarm for distribution.
{-# INLINE swarmOfferTexture #-}
swarmOfferTexture :: SwarmHandle -> BS.ByteString -> BS.ByteString -> IO ()
swarmOfferTexture sh uuid texData = do
  running <- readIORef (shRunning sh)
  if not running then pure ()
  else do
    bloomInsert (shBloom sh) uuid
    offerTexture (shTransfer sh) uuid texData
