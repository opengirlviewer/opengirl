{-# LANGUAGE BangPatterns #-}
-- | Texture transfer logic for BabyGrid P2P system.
-- Handles requesting textures from peers and serving textures to peers.
module BabyGrid.Transfer
  ( requestFromPeers
  , offerTexture
  , TransferStats(..)
  , newTransferStats
  , getTransferStats
  ) where

import Data.IORef
import Data.Word (Word64)
import qualified Data.ByteString as BS
import BabyGrid.Types

-- | Transfer statistics tracking.
data TransferStats = TransferStats
  { tsServed      :: !(IORef Int)     -- ^ Textures served to peers
  , tsReceived    :: !(IORef Int)     -- ^ Textures received from peers
  , tsBytesServed :: !(IORef Word64)  -- ^ Total bytes served
  , tsBytesRecvd  :: !(IORef Word64)  -- ^ Total bytes received
  }

-- | Create new transfer stats.
{-# INLINE newTransferStats #-}
newTransferStats :: IO TransferStats
newTransferStats = do
  served <- newIORef 0
  recvd <- newIORef 0
  bServed <- newIORef 0
  bRecvd <- newIORef 0
  pure (TransferStats served recvd bServed bRecvd)

-- | Get current transfer statistics as a SwarmStats subset.
{-# INLINE getTransferStats #-}
getTransferStats :: TransferStats -> IO (Int, Int, Word64)
getTransferStats ts = do
  s <- readIORef (tsServed ts)
  r <- readIORef (tsReceived ts)
  bw <- readIORef (tsBytesRecvd ts)
  pure (s, r, bw)

-- | Request a texture from connected peers.
-- Returns the texture data if any peer has it, or Nothing.
-- This is a non-blocking check that queries the bloom filters of
-- connected peers before attempting a full transfer.
{-# INLINE requestFromPeers #-}
requestFromPeers :: TransferStats -> BS.ByteString -> IO TransferResult
requestFromPeers _ts _uuid = do
  -- In the current implementation, we don't have an active swarm yet.
  -- This stub returns TransferNotFound, causing fallback to CDN.
  -- When the swarm is active, this will:
  -- 1. Check bloom filters of connected peers
  -- 2. Send MsgWantTexture to peers that might have it
  -- 3. Wait briefly for MsgTextureData response
  -- 4. Return TransferOk with the data, or TransferNotFound
  pure TransferNotFound

-- | Offer a decoded texture to the BabyGrid swarm.
-- After we decode a texture (from CDN or peer), we announce availability
-- to connected peers by updating our bloom filter and sending MsgHaveTexture.
{-# INLINE offerTexture #-}
offerTexture :: TransferStats -> BS.ByteString -> BS.ByteString -> IO ()
offerTexture _ts _uuid _texData = do
  -- In the current implementation, this is a no-op.
  -- When the swarm is active, this will:
  -- 1. Insert the UUID into our local bloom filter
  -- 2. Store texture data in the disk cache
  -- 3. Broadcast updated bloom filter to connected peers
  pure ()
