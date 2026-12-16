{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | BabyGrid P2P texture system lifecycle integration.
-- Wires the BabyGrid swarm into the viewer:
--   - Start swarm after login (initialize peer discovery, DHT)
--   - Before CDN texture download: check BabyGrid peers first
--   - After texture decode: offer decoded texture to swarm
--   - On teleport: update region in swarm (peer locality)
--   - Stats panel: connected peers, textures served/received, bandwidth saved
--   - Graceful shutdown on logout
module Viewer.BabyGridWiring
  ( BabyGridContext(..)
  , initBabyGrid
  , shutdownBabyGrid
  , babyGridCheckTexture
  , babyGridOfferTexture
  , babyGridOnTeleport
  , babyGridGetStats
  , babyGridIsActive
  -- * Stats panel rendering
  , BabyGridStats(..)
  , renderBabyGridStats
  ) where

import Data.IORef
import Data.Word (Word16, Word32, Word64)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString as BS
import System.IO (hFlush, stdout)
import Control.Exception (try, SomeException)

import BabyGrid.Types
import BabyGrid.Swarm
import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand)

-- | Runtime context for BabyGrid integration.
-- Created once at login, destroyed at logout.
data BabyGridContext = BabyGridContext
  { bgSwarm      :: !(IORef (Maybe SwarmHandle))  -- ^ Active swarm (Nothing if stopped)
  , bgConfig     :: !SwarmConfig                   -- ^ Configuration used at startup
  , bgEnabled    :: !(IORef Bool)                  -- ^ User-toggleable enable/disable
  , bgCacheStats :: !(IORef BabyGridStats)         -- ^ Cached stats for UI rendering
  }

-- | Snapshot of BabyGrid stats for panel rendering.
data BabyGridStats = BabyGridStats
  { bgsConnectedPeers   :: !Int
  , bgsTexturesServed   :: !Int
  , bgsTexturesReceived :: !Int
  , bgsBandwidthSaved   :: !Word64
  , bgsSwarmRunning     :: !Bool
  } deriving (Show)

-- | Empty stats for initial state.
{-# INLINE emptyStats #-}
emptyStats :: BabyGridStats
emptyStats = BabyGridStats 0 0 0 0 False

-- | Initialize the BabyGrid P2P texture system.
-- Called after login, once the region handle is known.
-- Creates the swarm and starts peer discovery.
{-# INLINE initBabyGrid #-}
initBabyGrid :: Word64 -> Word16 -> FilePath -> IO BabyGridContext
initBabyGrid regionHandle listenPort cacheDir = do
  let cfg = SwarmConfig
        { scListenPort   = listenPort
        , scMaxPeers     = 32
        , scCacheDir     = cacheDir
        , scRegionHandle = regionHandle
        }
  swarm <- startSwarm cfg
  swarmRef <- newIORef (Just swarm)
  enabledRef <- newIORef True
  statsRef <- newIORef emptyStats
  putStrLn $ "[BABYGRID] Swarm started, region=" ++ show regionHandle
           ++ " port=" ++ show listenPort
  hFlush stdout
  pure BabyGridContext
    { bgSwarm      = swarmRef
    , bgConfig     = cfg
    , bgEnabled    = enabledRef
    , bgCacheStats = statsRef
    }

-- | Shut down the BabyGrid swarm gracefully.
-- Called on logout or viewer exit.
{-# INLINE shutdownBabyGrid #-}
shutdownBabyGrid :: BabyGridContext -> IO ()
shutdownBabyGrid ctx = do
  mSwarm <- readIORef (bgSwarm ctx)
  case mSwarm of
    Nothing -> pure ()
    Just sh -> do
      stopSwarm sh
      writeIORef (bgSwarm ctx) Nothing
      writeIORef (bgCacheStats ctx) emptyStats
      putStrLn "[BABYGRID] Swarm stopped"
      hFlush stdout

-- | Check BabyGrid peers for a texture before CDN download.
-- Returns the texture data if found on a peer, Nothing otherwise.
-- Called from the texture request path before starting an HTTP download.
{-# INLINE babyGridCheckTexture #-}
babyGridCheckTexture :: BabyGridContext -> BS.ByteString -> IO (Maybe BS.ByteString)
babyGridCheckTexture ctx uuid = do
  enabled <- readIORef (bgEnabled ctx)
  if not enabled then pure Nothing
  else do
    mSwarm <- readIORef (bgSwarm ctx)
    case mSwarm of
      Nothing -> pure Nothing
      Just sh -> do
        result <- swarmCheckTexture sh uuid
        case result of
          TransferOk texData -> pure (Just texData)
          _                  -> pure Nothing

-- | Offer a decoded texture to the BabyGrid swarm for P2P distribution.
-- Called after a texture is successfully decoded (from CDN or peer).
{-# INLINE babyGridOfferTexture #-}
babyGridOfferTexture :: BabyGridContext -> BS.ByteString -> BS.ByteString -> IO ()
babyGridOfferTexture ctx uuid texData = do
  enabled <- readIORef (bgEnabled ctx)
  if not enabled then pure ()
  else do
    mSwarm <- readIORef (bgSwarm ctx)
    case mSwarm of
      Nothing -> pure ()
      Just sh -> swarmOfferTexture sh uuid texData

-- | Update the swarm's current region on teleport.
-- Called from the teleport handler when entering a new region.
{-# INLINE babyGridOnTeleport #-}
babyGridOnTeleport :: BabyGridContext -> Word64 -> IO ()
babyGridOnTeleport ctx regionHandle = do
  mSwarm <- readIORef (bgSwarm ctx)
  case mSwarm of
    Nothing -> pure ()
    Just sh -> do
      swarmUpdateRegion sh regionHandle
      putStrLn $ "[BABYGRID] Region updated: " ++ show regionHandle
      hFlush stdout

-- | Get current BabyGrid statistics, updating the cached stats.
-- Called each frame to provide data for the stats panel.
{-# INLINE babyGridGetStats #-}
babyGridGetStats :: BabyGridContext -> IO BabyGridStats
babyGridGetStats ctx = do
  mSwarm <- readIORef (bgSwarm ctx)
  stats <- case mSwarm of
    Nothing -> pure emptyStats
    Just sh -> do
      ss <- swarmGetStats sh
      running <- swarmIsRunning sh
      pure BabyGridStats
        { bgsConnectedPeers   = ssConnectedPeers ss
        , bgsTexturesServed   = ssTexturesServed ss
        , bgsTexturesReceived = ssTexturesReceived ss
        , bgsBandwidthSaved   = ssBandwidthSaved ss
        , bgsSwarmRunning     = running
        }
  writeIORef (bgCacheStats ctx) stats
  pure stats

-- | Check if BabyGrid is currently active and running.
{-# INLINE babyGridIsActive #-}
babyGridIsActive :: BabyGridContext -> IO Bool
babyGridIsActive ctx = do
  enabled <- readIORef (bgEnabled ctx)
  if not enabled then pure False
  else do
    mSwarm <- readIORef (bgSwarm ctx)
    case mSwarm of
      Nothing -> pure False
      Just sh -> swarmIsRunning sh

-- | Render the BabyGrid stats panel.
-- Shows connected peers, textures served/received, bandwidth saved.
-- Button ID range: 28000-28099
{-# INLINE renderBabyGridStats #-}
renderBabyGridStats :: BabyGridContext -> IO [UICmd]
renderBabyGridStats ctx = do
  stats <- readIORef (bgCacheStats ctx)
  enabled <- readIORef (bgEnabled ctx)
  let running = bgsSwarmRunning stats
      statusText = if not enabled then "Disabled"
                   else if running then "Running"
                   else "Stopped"
      statusR = if running then 0.4 else 0.8
      statusG = if running then 0.8 else 0.4
      statusB = 0.4
      bwSaved = bgsBandwidthSaved stats
      bwText  = formatBytes bwSaved
  pure
    [ SetWindowSize 280 0
    , panelWindowCommand "BabyGrid"
    -- Status header
    , UIText "Status: "
    , SameLine
    , ColorText (T.pack statusText) statusR statusG statusB
    , Separator
    -- Toggle button
    , Checkbox 28000 "Enable P2P Textures" enabled
    , Separator
    -- Stats
    , UIText (T.pack $ "Connected Peers: " ++ show (bgsConnectedPeers stats))
    , UIText (T.pack $ "Textures Served: " ++ show (bgsTexturesServed stats))
    , UIText (T.pack $ "Textures Received: " ++ show (bgsTexturesReceived stats))
    , UIText (T.pack $ "Bandwidth Saved: " ++ T.unpack bwText)
    , Separator
    -- Progress-style bandwidth bar
    , let totalPossible = max 1 (bgsTexturesServed stats + bgsTexturesReceived stats)
          peerRatio = if totalPossible > 0
                      then fromIntegral (bgsTexturesReceived stats) / fromIntegral totalPossible
                      else 0.0 :: Float
      in ProgressBar peerRatio (T.pack $ show (round (peerRatio * 100) :: Int) ++ "% from peers")
    , EndWindow
    ]

-- | Format bytes into human-readable string.
formatBytes :: Word64 -> Text
formatBytes b
  | b < 1024        = T.pack (show b ++ " B")
  | b < 1048576     = T.pack (show (b `div` 1024) ++ " KB")
  | b < 1073741824  = T.pack (show (b `div` 1048576) ++ " MB")
  | otherwise       = T.pack (show (b `div` 1073741824) ++ " GB")
