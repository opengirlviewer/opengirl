{-# LANGUAGE BangPatterns #-}
-- | Core types for the BabyGrid P2P texture distribution system.
module BabyGrid.Types
  ( PeerId(..)
  , PeerInfo(..)
  , SwarmConfig(..)
  , SwarmStats(..)
  , TransferResult(..)
  , defaultSwarmConfig
  ) where

import Data.Word (Word16, Word64)
import qualified Data.ByteString as BS

-- | Unique identifier for a peer in the swarm.
data PeerId = PeerId
  { pidAddr :: !BS.ByteString   -- ^ IP address bytes
  , pidPort :: !Word16          -- ^ UDP port
  } deriving (Show, Eq, Ord)

-- | Information about a connected peer.
data PeerInfo = PeerInfo
  { piId        :: !PeerId
  , piRegion    :: !Word64      -- ^ Region handle (for locality)
  , piTexCount  :: !Int         -- ^ Number of textures this peer has
  , piLastSeen  :: !Int         -- ^ Epoch seconds of last activity
  } deriving (Show)

-- | Configuration for the BabyGrid swarm.
data SwarmConfig = SwarmConfig
  { scListenPort   :: !Word16       -- ^ Local UDP listen port
  , scMaxPeers     :: !Int          -- ^ Maximum connected peers
  , scCacheDir     :: !FilePath     -- ^ Directory for disk texture cache
  , scRegionHandle :: !Word64       -- ^ Current region handle
  } deriving (Show)

-- | Aggregated swarm statistics.
data SwarmStats = SwarmStats
  { ssConnectedPeers   :: !Int     -- ^ Number of connected peers
  , ssTexturesServed   :: !Int     -- ^ Textures sent to peers
  , ssTexturesReceived :: !Int     -- ^ Textures received from peers
  , ssBandwidthSaved   :: !Word64  -- ^ Estimated bytes saved vs CDN
  } deriving (Show)

-- | Result of a texture transfer attempt.
data TransferResult
  = TransferOk !BS.ByteString     -- ^ Got the texture data
  | TransferNotFound               -- ^ No peer has this texture
  | TransferTimeout                -- ^ Peer had it but timed out
  | TransferError !String          -- ^ Transfer failed
  deriving (Show)

-- | Default swarm configuration.
{-# INLINE defaultSwarmConfig #-}
defaultSwarmConfig :: SwarmConfig
defaultSwarmConfig = SwarmConfig
  { scListenPort   = 13370
  , scMaxPeers     = 32
  , scCacheDir     = "cache/babygrid"
  , scRegionHandle = 0
  }
