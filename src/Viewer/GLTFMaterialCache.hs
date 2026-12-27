{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE BangPatterns #-}
-- | Cache for GLTF/PBR material assets.
-- Fetches material assets via ViewerAsset capability, parses the GLTF JSON
-- inside the LLSD wrapper, and extracts per-slot texture UUIDs
-- (base color, normal, metallic-roughness, occlusion, emissive).
module Viewer.GLTFMaterialCache
  ( GLTFMatCache
  , GLTFMatEntry(..)
  , GLTFMaterialFactors(..)
  , GLTFSampler(..)
  , gltfSamplerCode
  , gltfMatTextureUUIDs
  , GLTFRejectReason(..)
  , GltfMatEvent(..)
  , newGLTFMatCache
  , requestGLTFMaterial
  , requestGLTFMaterials
  , lookupGLTFMaterial
  , snapshotGLTFMaterials
  , snapshotGLTFMaterialsVersioned
  , drainGltfMatEvents
  , gltfMatCacheStats
  , parseGLTFJSON
  , parseGLTFJSONDetailed
  , parseGLTFMaterialFactors
  , parseGLTFTextureTransform
  , parseGLTFSampler
  , gltfMaterialRootExtensionsSupported
  , gltfMaterialTextureInfosSupported
  , exactIndex   -- for the Gate
  ) where

import Viewer.LaunchManifest (redactCapUrl)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (SomeException, try)
import Control.Monad (guard, when, unless)
import Data.List (sortOn)
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import System.IO (hFlush, stdout)

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AK
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Vector as V
import qualified Data.Text as T
import Data.Scientific (toBoundedInteger, toRealFloat)

import Control.DeepSeq (force)

import LLCommon.UUID (LLUUID, nullUUID, uuidToString, uuidFromString, isNull)
import LLCommon.LLSD (LLSD(..), asString)
import LLCommon.LLSDSerialize (deserialize)
import Viewer.HttpThrottle (HttpThrottle, withHttpSlot, httpLbsCaptured)

-- | Retained glTF sampler object. 'Nothing' on an individual field means the
-- field was defaulted/implementation-selected; 'Nothing' on a texture slot's
-- sampler means the texture itself had no sampler index.
data GLTFSampler = GLTFSampler
  { gmsMagFilter :: !(Maybe Int)
  , gmsMinFilter :: !(Maybe Int)
  , gmsWrapS     :: !(Maybe Int)
  , gmsWrapT     :: !(Maybe Int)
  } deriving (Eq, Show)

-- | Effective 0..107 code shared with engine/pbr_sampler_policy.h. Code zero
-- is the renderer's historical linear/trilinear/repeat state.
gltfSamplerCode :: Maybe GLTFSampler -> Maybe Int
gltfSamplerCode Nothing = Just 0
gltfSamplerCode (Just sampler) = do
  mag <- indexOf [9728, 9729] (maybe 9729 id (gmsMagFilter sampler))
  minF <- indexOf [9728, 9729, 9984, 9985, 9986, 9987]
            (maybe 9987 id (gmsMinFilter sampler))
  ws <- indexOf [33071, 33648, 10497] (maybe 10497 id (gmsWrapS sampler))
  wt <- indexOf [33071, 33648, 10497] (maybe 10497 id (gmsWrapT sampler))
  let lexical = (((mag * 6) + minF) * 3 + ws) * 3 + wt
  Just (if lexical == 107 then 0 else if lexical == 0 then 107 else lexical)
 where
  indexOf values wanted = go 0 values
   where
    go _ [] = Nothing
    go n (value:rest)
      | value == wanted = Just n
      | otherwise = go (n + 1) rest

-- | Parsed GLTF material: texture UUIDs per slot.
data GLTFMatEntry = GLTFMatEntry
  { gmeBaseColorTex   :: !LLUUID   -- ^ Base color (albedo) texture
  , gmeNormalTex      :: !LLUUID   -- ^ Normal map texture
  , gmeMetRoughTex    :: !LLUUID   -- ^ Metallic-roughness texture
  , gmeOcclusionTex   :: !LLUUID   -- ^ Occlusion texture (stored separately even when packed with MR)
  , gmeEmissiveTex    :: !LLUUID   -- ^ Emissive texture
  , gmeClearcoatTex   :: !LLUUID
  , gmeClearcoatRoughnessTex :: !LLUUID
  , gmeClearcoatNormalTex :: !LLUUID
  , gmeTransmissionTex :: !LLUUID
  , gmeThicknessTex :: !LLUUID
  , gmeBaseColorR     :: !Float
  , gmeBaseColorG     :: !Float
  , gmeBaseColorB     :: !Float
  , gmeBaseColorA     :: !Float
  , gmeMetallicFactor :: !Float
  , gmeRoughnessFactor :: !Float
  , gmeNormalScale    :: !Float
  , gmeOcclusionStrength :: !Float
  , gmeEmissiveR      :: !Float
  , gmeEmissiveG      :: !Float
  , gmeEmissiveB      :: !Float
  , gmeAlphaMode      :: !Int      -- ^ 0=opaque, 1=blend, 2=mask
  , gmeAlphaCutoff    :: !Float
  , gmeDoubleSided    :: !Bool
  , gmeUnlit          :: !Bool
  , gmeClearcoat      :: !Bool
  , gmeClearcoatFactor :: !Float
  , gmeClearcoatRoughnessFactor :: !Float
  , gmeClearcoatNormalScale :: !Float
  , gmeTransmission :: !Bool
  , gmeTransmissionFactor :: !Float
  , gmeVolume :: !Bool
  , gmeThicknessFactor :: !Float
  , gmeAttenuationDistance :: !Float
  , gmeAttenuationR :: !Float
  , gmeAttenuationG :: !Float
  , gmeAttenuationB :: !Float
  , gmeIor :: !Float
    -- The following transform fields carry KHR_texture_transform as
    -- (offS, offT, rotation, scaleS, scaleT) in raw glTF asset-UV convention.
  , gmeBaseColorXform :: !(Maybe (Float, Float, Float, Float, Float))
  , gmeNormalXform    :: !(Maybe (Float, Float, Float, Float, Float))
  , gmeMetRoughXform  :: !(Maybe (Float, Float, Float, Float, Float))
  , gmeOcclusionXform :: !(Maybe (Float, Float, Float, Float, Float))
  , gmeEmissiveXform  :: !(Maybe (Float, Float, Float, Float, Float))
  , gmeClearcoatXform :: !(Maybe (Float, Float, Float, Float, Float))
  , gmeClearcoatRoughnessXform :: !(Maybe (Float, Float, Float, Float, Float))
  , gmeClearcoatNormalXform :: !(Maybe (Float, Float, Float, Float, Float))
  , gmeTransmissionXform :: !(Maybe (Float, Float, Float, Float, Float))
  , gmeThicknessXform :: !(Maybe (Float, Float, Float, Float, Float))
  , gmeBaseColorSampler :: !(Maybe GLTFSampler)
  , gmeNormalSampler    :: !(Maybe GLTFSampler)
  , gmeMetRoughSampler  :: !(Maybe GLTFSampler)
  , gmeOcclusionSampler :: !(Maybe GLTFSampler)
  , gmeEmissiveSampler  :: !(Maybe GLTFSampler)
  , gmeClearcoatSampler :: !(Maybe GLTFSampler)
  , gmeClearcoatRoughnessSampler :: !(Maybe GLTFSampler)
  , gmeClearcoatNormalSampler :: !(Maybe GLTFSampler)
  , gmeTransmissionSampler :: !(Maybe GLTFSampler)
  , gmeThicknessSampler :: !(Maybe GLTFSampler)
  , gmeUnsupportedOptionalExtensions :: ![T.Text]
    -- ^ Bounded, sorted unsupported names declared by @extensionsUsed@.
    -- The list contains at most 16 printable ASCII identifiers, each at most
    -- 64 characters. Supported material extensions are never included.
  , gmeUnsupportedOptionalOmitted :: !Int
    -- ^ Invalid/oversize declarations plus unique valid names beyond the cap.
    -- The transform fields above use (offS, offT, rotation,
    -- scaleS, scaleT) in RAW glTF asset-UV convention (origin pivot, v-down,
    -- CCW rotation). Nothing = no transform. Dropping this silently was the
    -- 2026-06-11 stove/sink "45°-diamond" bug — creators counter-rotate
    -- diagonally-packed UV islands here. Conversion to our center-pivot
    -- shader space happens at material creation (Materials.khrToCenterXform,
    -- THE documented choke point per yeuph's single-convention directive).
  } deriving (Eq, Show)

-- | Texture-identity-independent glTF core material values.  World assets and
-- local glTF/GLB mesh upload intentionally share this parser so schema
-- defaults, numeric bounds, alpha dependency, and malformed-type behavior
-- cannot drift between ingestion routes.
data GLTFMaterialFactors = GLTFMaterialFactors
  { gmfBaseColorR :: !Float
  , gmfBaseColorG :: !Float
  , gmfBaseColorB :: !Float
  , gmfBaseColorA :: !Float
  , gmfMetallicFactor :: !Float
  , gmfRoughnessFactor :: !Float
  , gmfNormalScale :: !Float
  , gmfOcclusionStrength :: !Float
  , gmfEmissiveR :: !Float
  , gmfEmissiveG :: !Float
  , gmfEmissiveB :: !Float
  , gmfAlphaMode :: !Int
  , gmfAlphaCutoff :: !Float
  , gmfDoubleSided :: !Bool
  , gmfUnlit :: !Bool
  , gmfClearcoat :: !Bool
  , gmfClearcoatFactor :: !Float
  , gmfClearcoatRoughnessFactor :: !Float
  , gmfClearcoatNormalScale :: !Float
  , gmfTransmission :: !Bool
  , gmfTransmissionFactor :: !Float
  , gmfVolume :: !Bool
  , gmfThicknessFactor :: !Float
  , gmfAttenuationDistance :: !Float
  , gmfAttenuationR :: !Float
  , gmfAttenuationG :: !Float
  , gmfAttenuationB :: !Float
  , gmfIor :: !Float
  } deriving (Eq, Show)

-- | Every non-null image UUID referenced by one decoded glTF material, in
-- stable slot order: base color, normal, metallic-roughness, occlusion,
-- emissive. This is the single asset-admission projection; callers use a Set
-- when slot aliasing (especially packed MR/occlusion) must deduplicate demand.
gltfMatTextureUUIDs :: GLTFMatEntry -> [LLUUID]
gltfMatTextureUUIDs entry = filter (not . isNull)
  [ gmeBaseColorTex entry
  , gmeNormalTex entry
  , gmeMetRoughTex entry
  , gmeOcclusionTex entry
  , gmeEmissiveTex entry
  , gmeClearcoatTex entry
  , gmeClearcoatRoughnessTex entry
  , gmeClearcoatNormalTex entry
  , gmeTransmissionTex entry
  , gmeThicknessTex entry
  ]
{-# INLINE gltfMatTextureUUIDs #-}

-- | Bounded, non-sensitive policy reason for a rejected glTF material.
-- Constructors deliberately carry no UUID, URI, JSON, or body content.
data GLTFRejectReason
  = GLTFUnsupportedRequiredExtension
  | GLTFUnsupportedTexCoord
  | GLTFUnsupportedSampler
  | GLTFMalformed
  deriving (Eq, Show)

rejectReasonLabel :: GLTFRejectReason -> String
rejectReasonLabel GLTFUnsupportedRequiredExtension = "unsupported_required_extension"
rejectReasonLabel GLTFUnsupportedTexCoord = "unsupported_texcoord"
rejectReasonLabel GLTFUnsupportedSampler = "unsupported_sampler"
rejectReasonLabel GLTFMalformed = "malformed"

-- | Default entry (null textures, white, opaque).
defaultGLTFMatEntry :: GLTFMatEntry
defaultGLTFMatEntry = GLTFMatEntry
  { gmeBaseColorTex = nullUUID
  , gmeNormalTex    = nullUUID
  , gmeMetRoughTex  = nullUUID
  , gmeOcclusionTex = nullUUID
  , gmeEmissiveTex  = nullUUID
  , gmeClearcoatTex = nullUUID
  , gmeClearcoatRoughnessTex = nullUUID
  , gmeClearcoatNormalTex = nullUUID
  , gmeTransmissionTex = nullUUID
  , gmeThicknessTex = nullUUID
  , gmeBaseColorR   = 1.0
  , gmeBaseColorG   = 1.0
  , gmeBaseColorB   = 1.0
  , gmeBaseColorA   = 1.0
  , gmeMetallicFactor = 1.0
  , gmeRoughnessFactor = 1.0
  , gmeNormalScale = 1.0
  , gmeOcclusionStrength = 1.0
  , gmeEmissiveR = 0.0
  , gmeEmissiveG = 0.0
  , gmeEmissiveB = 0.0
  , gmeAlphaMode    = 0
  , gmeAlphaCutoff  = 0.5
  , gmeDoubleSided  = False
  , gmeUnlit        = False
  , gmeClearcoat = False
  , gmeClearcoatFactor = 0
  , gmeClearcoatRoughnessFactor = 0
  , gmeClearcoatNormalScale = 1
  , gmeTransmission = False
  , gmeTransmissionFactor = 0
  , gmeVolume = False
  , gmeThicknessFactor = 0
  , gmeAttenuationDistance = 1/0
  , gmeAttenuationR = 1
  , gmeAttenuationG = 1
  , gmeAttenuationB = 1
  , gmeIor = 1.5
  , gmeBaseColorXform = Nothing
  , gmeNormalXform = Nothing
  , gmeMetRoughXform = Nothing
  , gmeOcclusionXform = Nothing
  , gmeEmissiveXform = Nothing
  , gmeClearcoatXform = Nothing
  , gmeClearcoatRoughnessXform = Nothing
  , gmeClearcoatNormalXform = Nothing
  , gmeTransmissionXform = Nothing
  , gmeThicknessXform = Nothing
  , gmeBaseColorSampler = Nothing
  , gmeNormalSampler = Nothing
  , gmeMetRoughSampler = Nothing
  , gmeOcclusionSampler = Nothing
  , gmeEmissiveSampler = Nothing
  , gmeClearcoatSampler = Nothing
  , gmeClearcoatRoughnessSampler = Nothing
  , gmeClearcoatNormalSampler = Nothing
  , gmeTransmissionSampler = Nothing
  , gmeThicknessSampler = Nothing
  , gmeUnsupportedOptionalExtensions = []
  , gmeUnsupportedOptionalOmitted = 0
  }

-- | A change event for the engine-owned GLTF material table (Ship-of-Theseus
-- item 4 / d). 'markReady' enqueues a 'GMEUpsert' (a material became Ready) plus a
-- 'GMERemove' per FIFO-evicted material, in the SAME STM transaction that mutates
-- 'gmcEntries' — so the event stream is an exact, ordered mirror of the cache's
-- Ready-set mutations. The render thread drains it ('drainGltfMatEvents') and pushes
-- each event to the engine @g_gltfMatTable@ via @scene_set_gltf_material@ /
-- @scene_remove_gltf_material@, replacing the per-frame clear+refeed. Worker-thread
-- producer (the async fetch/parse) / render-thread consumer; the TVar is the
-- thread-safe channel (same discipline as the palette-invalidation queue — engine
-- state is only ever MUTATED on the render thread, during the drain).
data GltfMatEvent
  = GMEUpsert !LLUUID !GLTFMatEntry  -- ^ material became Ready (insert or overwrite)
  | GMERemove !LLUUID                -- ^ material FIFO-evicted from the cache
  deriving (Show)

-- | Cache state. Ready entries carry a monotonic insertion-sequence number
-- (the eviction key for capping); in-flight/failed entries are NOT evictable.
-- NOTE: INSERTION-ORDER (FIFO), an approximation of LRU — the seq is bumped
-- only on Ready-insert (markReady), NOT on lookupGLTFMaterial/snapshotGLTFMaterials.
-- The eviction victim is the oldest-INSERTED Ready entry, not the
-- least-recently-USED (a read-side touch would add STM writes on the per-frame
-- snapshot path; the cheap cold-miss re-fetch makes that not worth it).
data CacheEntry
  = GCEDownloading
  | GCEReady !Int !GLTFMatEntry   -- ^ (insertion seq, parsed material)
  | GCEFailed !String
  deriving (Show)

-- | LRU count cap for the GLTF material cache. Smaller per-entry payload than
-- the anim cache, but still unbounded + never TP-cleared, so it accretes every
-- distinct material across every visited region for the whole session. 1024
-- holds a dense region's material set plus crossed neighbours; an evicted
-- material re-arrives via the normal cold-miss fetch on re-request. Eviction is
-- insertion-order (FIFO); under cap pressure an evicted-but-still-visible
-- material renders default for the 1-3 frames until the same-frame re-fetch
-- completes (transient flicker, not permanent). Opt-OUT via
-- OPENGIRL_GLTF_CACHE_CAP (default-ON per FEATURES-SHIP-DEFAULT-ON).
gltfCacheCap :: Int
gltfCacheCap = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_GLTF_CACHE_CAP"
  pure $! case mv >>= readMaybe of
    Just k | k > 0 -> k
    -- 2026-06-19: raised 1024 -> 8192 (precaution alongside the ANIM cap, which
    -- thrashed at 512 on a busy TestVenue). 1024 held at TestVenue (0 evicts) but a
    -- material-heavier region could thrash the same way; 8192 sits above any
    -- single region's material set while still bounding the cross-region session.
    _              -> 8192
{-# NOINLINE gltfCacheCap #-}

-- | GLTF material asset cache.
data GLTFMatCache = GLTFMatCache
  { gmcEntries  :: !(TVar (Map.Map LLUUID CacheEntry))
  , gmcManager  :: !HC.Manager
  , gmcDecoded  :: !(IORef Int)
  , gmcFailed   :: !(IORef Int)
  , gmcActive   :: !(TVar Int)
  , gmcThrottle :: !HttpThrottle  -- ^ Global HTTP connection limiter
  , gmcAttempts   :: !(TVar (Map.Map LLUUID Int))  -- ^ Per-UUID retry attempt count
  , gmcInsertSeq  :: !(TVar Int)  -- ^ Monotonic insertion clock (bumped per Ready insert; FIFO eviction key)
  , gmcEventQueue :: !(TVar [GltfMatEvent])  -- ^ Ship-of-Theseus item 4 (d): pending engine-table change events (drained render-thread)
  , gmcVersion    :: !(TVar Int)  -- ^ COLLECT RIP rung 1 (2026-09-04): bumped on every Ready-set mutation (markReady insert+evict, markFailed). The collect's C++ material table re-feeds from 'snapshotGLTFMaterials' when this moves.
  }

-- | Create a new cache.
newGLTFMatCache :: HttpThrottle -> IO GLTFMatCache
newGLTFMatCache throttle = do
  mgr <- HC.newManager (TLS.tlsManagerSettings { HC.managerConnCount = 16 })
  GLTFMatCache
    <$> newTVarIO Map.empty
    <*> pure mgr
    <*> newIORef 0
    <*> newIORef 0
    <*> newTVarIO 0
    <*> pure throttle
    <*> newTVarIO Map.empty
    <*> newTVarIO 0
    <*> newTVarIO []
    <*> newTVarIO 0

-- | Request a GLTF material by asset UUID. Returns True if a new fetch started.
-- Retries failed materials up to 3 times.
requestGLTFMaterial :: GLTFMatCache -> String -> LLUUID -> IO Bool
requestGLTFMaterial gmc capUrl uuid
  | isNull uuid = pure False
  | null capUrl = pure False
  | otherwise = do
      (entries, active, attemptCounts) <- atomically $ do
        e <- readTVar (gmcEntries gmc)
        a <- readTVar (gmcActive gmc)
        att <- readTVar (gmcAttempts gmc)
        pure (e, a, att)
      if active >= 32 then pure False
      else do
        let maxRetries = 3 :: Int
            isRetryable = case Map.lookup uuid entries of
              Just (GCEFailed _) -> Map.findWithDefault 0 uuid attemptCounts < maxRetries
              _                  -> False
        case Map.lookup uuid entries of
          Just _ | not isRetryable -> pure False
          _ -> do
            atomically $ do
              modifyTVar' (gmcEntries gmc) $ Map.insert uuid GCEDownloading
              modifyTVar' (gmcActive gmc) (+1)
            _ <- forkIO $ do
              -- Backoff for retries
              attempts <- atomically $ Map.findWithDefault 0 uuid <$> readTVar (gmcAttempts gmc)
              when (attempts > 0) $ do
                let delaySec = if attempts == 1 then 5 else 15 :: Int
                threadDelay (delaySec * 1000000)
              fetchAndParse gmc capUrl uuid
              atomically $ modifyTVar' (gmcActive gmc) (subtract 1)
            pure True

-- | Look up a cached GLTF material.
lookupGLTFMaterial :: GLTFMatCache -> LLUUID -> IO (Maybe GLTFMatEntry)
lookupGLTFMaterial gmc uuid = do
  entries <- atomically $ readTVar (gmcEntries gmc)
  case Map.lookup uuid entries of
    Just (GCEReady _ e) -> pure (Just e)
    _                   -> pure Nothing

-- | Snapshot all ready GLTF materials as a pure Map.
-- Call once per frame, then use pure Map.lookup for per-object queries.
-- Eliminates thousands of per-frame STM reads.
snapshotGLTFMaterials :: GLTFMatCache -> IO (Map.Map LLUUID GLTFMatEntry)
snapshotGLTFMaterials gmc = do
  entries <- atomically $ readTVar (gmcEntries gmc)
  pure $! Map.mapMaybe (\case GCEReady _ e -> Just e; _ -> Nothing) entries

-- | COLLECT RIP rung 1: atomically pair the Ready-set mutation counter with the
-- exact Ready snapshot it describes.  The C++ material table must never record a
-- version from one STM state beside entries from another: even a one-frame skew
-- would permanently change that sweep window's accumulated texture/dist lanes.
{-# INLINE snapshotGLTFMaterialsVersioned #-}
snapshotGLTFMaterialsVersioned :: GLTFMatCache -> IO (Int, Map.Map LLUUID GLTFMatEntry)
snapshotGLTFMaterialsVersioned gmc = atomically $ do
  version <- readTVar (gmcVersion gmc)
  entries <- readTVar (gmcEntries gmc)
  let !ready = Map.mapMaybe (\case GCEReady _ e -> Just e; _ -> Nothing) entries
  pure (version, ready)

-- | Ship-of-Theseus item 4 (d): atomically take + clear the pending engine-table
-- change events. Called once per cache-miss frame on the RENDER thread; the caller
-- applies each event to the engine g_gltfMatTable (scene_set/remove_gltf_material).
-- Steady state (nothing loading) the queue is empty → a pure read, no write.
drainGltfMatEvents :: GLTFMatCache -> IO [GltfMatEvent]
drainGltfMatEvents gmc = atomically $ do
  evs <- readTVar (gmcEventQueue gmc)
  case evs of
    [] -> pure []
    _  -> writeTVar (gmcEventQueue gmc) [] >> pure evs

-- | Batch request multiple GLTF materials. Deduplicates and reads TVar once.
-- Includes retry of failed entries up to 3 times.
requestGLTFMaterials :: GLTFMatCache -> String -> [LLUUID] -> IO ()
requestGLTFMaterials _gmc _capUrl [] = pure ()
requestGLTFMaterials gmc capUrl uuids
  | null capUrl = pure ()
  | otherwise = do
      let validUUIDs = filter (not . isNull) uuids
      (entries, active, attemptCounts) <- atomically $ do
        e <- readTVar (gmcEntries gmc)
        a <- readTVar (gmcActive gmc)
        att <- readTVar (gmcAttempts gmc)
        pure (e, a, att)
      let maxRetries = 3 :: Int
          isRetryable u = case Map.lookup u entries of
            Just (GCEFailed _) -> Map.findWithDefault 0 u attemptCounts < maxRetries
            _                  -> False
          needed = filter (\u -> not (Map.member u entries) || isRetryable u) validUUIDs
          unique = Set.toList (Set.fromList needed)
          canStart = max 0 (32 - active)
          toFetch = take canStart unique
      unless (null toFetch) $ do
        -- Content-free reachability witness for the S6 material-restoration
        -- gate. The request worker records the exact URL through
        -- httpLbsCaptured before network I/O; this line proves the batch queue
        -- handed it non-empty work without printing asset identities.
        putStrLn $ "[PBR-MAT-REQUEST] offered=" ++ show (length validUUIDs)
                ++ " queued=" ++ show (length toFetch)
                ++ " activeBefore=" ++ show active
        hFlush stdout
        atomically $ do
          modifyTVar' (gmcEntries gmc) $ \m ->
            foldl' (\acc u -> Map.insert u GCEDownloading acc) m toFetch
          modifyTVar' (gmcActive gmc) (+ length toFetch)
        mapM_ (\uuid -> forkIO $ do
          -- Backoff for retries
          attempts <- atomically $ Map.findWithDefault 0 uuid <$> readTVar (gmcAttempts gmc)
          when (attempts > 0) $ do
            let delaySec = if attempts == 1 then 5 else 15 :: Int
            threadDelay (delaySec * 1000000)
          fetchAndParse gmc capUrl uuid
          atomically $ modifyTVar' (gmcActive gmc) (subtract 1)
          ) toFetch

-- | Get cache statistics: (decoded, failed, active).
gltfMatCacheStats :: GLTFMatCache -> IO (Int, Int, Int)
gltfMatCacheStats gmc = do
  d <- readIORef (gmcDecoded gmc)
  f <- readIORef (gmcFailed gmc)
  a <- atomically (readTVar (gmcActive gmc))
  pure (d, f, a)

-- | Fetch a material asset and parse the GLTF JSON.
fetchAndParse :: GLTFMatCache -> String -> LLUUID -> IO ()
fetchAndParse gmc capUrl uuid = do
  let url = capUrl ++ "/?material_id=" ++ uuidToString uuid
  result <- try' $ do
    req <- HC.parseRequest url
    -- Route through httpLbsCaptured (not raw HC.httpLbs) so the GLTF/PBR
    -- material JSON is tee'd into the .nrpcap when OPENGIRL_NETCAPTURE_PATH is
    -- set, and served from the capture (lookupReplayHttpResponse, keyed by the
    -- reqToUrl form of <ViewerAssetCap>/?material_id=<uuid>) under replay. This
    -- was the lone visual-asset fetch still bypassing the capture wrapper, so
    -- replay re-fetched GLTF from the live Linden CDN with the capture's expired
    -- auth -> HTTP 403 -> the building's effective baseColorTex never resolved
    -- (the 2026-06-22/23 NRRETAIN TestVenue-building determinism-bench blocker). At
    -- replay the ViewerAsset cap base is reconstructed from the captured seed-cap
    -- LLSD response (Capabilities.requestCapabilities -> httpLbsCaptured ->
    -- harvestCapsByName), so the per-material URL key matches exactly. Zero
    -- behaviour change in normal live mode (capture funcs no-op when unset).
    withHttpSlot (gmcThrottle gmc) httpLbsCaptured req (gmcManager gmc)
  case result of
    Left e -> do
      failed <- readIORef (gmcFailed gmc)
      when (failed < 3) $ do
        putStrLn $ "[GLTF] Fetch error: " ++ take 200 (show e)
        hFlush stdout
      markFailed gmc uuid ("fetch: " ++ take 200 (show e))
    Right resp -> do
      let status = HT.statusCode (HC.responseStatus resp)
          body = LBS.toStrict (HC.responseBody resp)
      if status < 200 || status >= 300
        then do
          failed <- readIORef (gmcFailed gmc)
          when (failed < 3) $ do
            putStrLn $ "[GLTF] HTTP " ++ show status ++ " for " ++ take 8 (uuidToString uuid)
                     ++ " url=" ++ redactCapUrl url
            hFlush stdout
          markFailed gmc uuid ("HTTP " ++ show status)
        else parseAssetData gmc uuid body
  where
    try' :: IO a -> IO (Either SomeException a)
    try' = try

-- | Parse the asset data. Try LLSD wrapper first, then raw JSON.
parseAssetData :: GLTFMatCache -> LLUUID -> BS.ByteString -> IO ()
parseAssetData gmc uuid body = do
  -- Try 1: LLSD wrapper with "data" field containing JSON string
  case deserialize body of
    Right (LLSDMap m) ->
      case Map.lookup "data" m of
        Just dataField -> do
          -- Fix#3 Path A: force asString spine at decode-time. Transient in
          -- this call (BS8.pack below would force the spine anyway), but
          -- applied for structural-closure consistency across the Fix#3 set.
          let !jsonStr = force (asString dataField)
          if null jsonStr
            then tryRawJSON gmc uuid body
            else case parseGLTFJSONDetailed (BS8.pack jsonStr) of
              Right entry -> markReady gmc uuid entry
              Left reason -> markFailed gmc uuid
                ("GLTF JSON rejected (LLSD): " ++ rejectReasonLabel reason)
        Nothing -> tryRawJSON gmc uuid body
    _ -> tryRawJSON gmc uuid body

-- | Try parsing body as raw GLTF JSON (fallback).
tryRawJSON :: GLTFMatCache -> LLUUID -> BS.ByteString -> IO ()
tryRawJSON gmc uuid body =
  case parseGLTFJSONDetailed body of
    Right entry -> markReady gmc uuid entry
    Left reason -> do
      -- Log first few bytes for debugging
      decoded <- readIORef (gmcDecoded gmc)
      failed <- readIORef (gmcFailed gmc)
      when (decoded + failed < 5) $ do
        putStrLn $ "[GLTF] Parse failed for " ++ take 8 (uuidToString uuid)
                 ++ " body[0..80]=" ++ take 80 (show (BS.take 80 body))
        hFlush stdout
      markFailed gmc uuid ("GLTF JSON rejected: " ++ rejectReasonLabel reason)

-- | Parse GLTF JSON and extract material data.
-- Standard GLTF 2.0 structure:
--   materials[0].pbrMetallicRoughness.baseColorTexture.index → textures[i].source → images[j].uri
-- | Compatibility API: exact historical Just/Nothing decisions.
parseGLTFJSON :: BS.ByteString -> Maybe GLTFMatEntry
parseGLTFJSON bs = either (const Nothing) Just (parseGLTFJSONDetailed bs)

-- | Detailed policy result. The legacy parser remains authoritative for the
-- accept/reject decision; classification runs only after that parser rejects.
parseGLTFJSONDetailed :: BS.ByteString -> Either GLTFRejectReason GLTFMatEntry
parseGLTFJSONDetailed bs = case parseGLTFJSONMaybe bs of
  Just entry -> Right entry
  Nothing -> Left (classifyGLTFReject bs)

classifyGLTFReject :: BS.ByteString -> GLTFRejectReason
classifyGLTFReject bs = case A.decodeStrict' bs :: Maybe A.Value of
  Just (A.Object root)
    | hasUnsupportedRequiredExtension root -> GLTFUnsupportedRequiredExtension
    | any hasUnsupportedEffectiveTexCoord (materialTextureInfos root) ->
        GLTFUnsupportedTexCoord
    | hasUnsupportedReferencedSampler root -> GLTFUnsupportedSampler
    | otherwise -> GLTFMalformed
  _ -> GLTFMalformed

hasUnsupportedRequiredExtension :: A.Object -> Bool
hasUnsupportedRequiredExtension root = case AKM.lookup "extensionsRequired" root of
  Just (A.Array values) -> case mapM asText (V.toList values) of
    Just names -> any (`notElem` supportedMaterialExtensions) names
    Nothing -> False
  _ -> False
 where
  asText (A.String t) = Just t
  asText _ = Nothing

materialTextureInfos :: A.Object -> [A.Object]
materialTextureInfos root = case AKM.lookup "materials" root of
  Just (A.Array values) -> concatMap fromMaterial (V.toList values)
  _ -> []
 where
  fromMaterial (A.Object mat) =
    let pbr = objectField "pbrMetallicRoughness" mat
        clearcoat = objectField "extensions" mat >>= objectField "KHR_materials_clearcoat"
        transmission = objectField "extensions" mat >>= objectField "KHR_materials_transmission"
        volume = objectField "extensions" mat >>= objectField "KHR_materials_volume"
        pbrInfos = case pbr of
          Just obj -> present
            [ objectField "baseColorTexture" obj
            , objectField "metallicRoughnessTexture" obj
            ]
          Nothing -> []
        clearcoatInfos = case clearcoat of
          Just obj -> present
            [ objectField "clearcoatTexture" obj
            , objectField "clearcoatRoughnessTexture" obj
            , objectField "clearcoatNormalTexture" obj
            ]
          Nothing -> []
        transmissionInfos = maybe [] (present . pure . objectField "transmissionTexture") transmission
        volumeInfos = maybe [] (present . pure . objectField "thicknessTexture") volume
    in pbrInfos ++ present
         [ objectField "normalTexture" mat
         , objectField "occlusionTexture" mat
         , objectField "emissiveTexture" mat
         ] ++ clearcoatInfos ++ transmissionInfos ++ volumeInfos
  fromMaterial _ = []
  objectField key obj = case AKM.lookup key obj of
    Just (A.Object value) -> Just value
    _ -> Nothing
  present = foldr (maybe id (:)) []

hasUnsupportedEffectiveTexCoord :: A.Object -> Bool
hasUnsupportedEffectiveTexCoord info = case textureInfoEffectiveTexCoord info of
  Just coord -> coord /= 0
  Nothing -> False

hasUnsupportedReferencedSampler :: A.Object -> Bool
hasUnsupportedReferencedSampler root =
  any samplerUnsupported (materialTextureInfos root)
 where
  textures = arrayField "textures"
  samplers = arrayField "samplers"
  arrayField key = case AKM.lookup key root of
    Just (A.Array values) -> values
    _ -> V.empty
  samplerUnsupported info = case AKM.lookup "index" info >>= exactIndex of
    Just textureIndex
      | textureIndex >= 0 && textureIndex < V.length textures ->
          case textures V.! textureIndex of
            A.Object texture -> case AKM.lookup "sampler" texture of
              Nothing -> False
              Just value -> case exactIndex value of
                Just samplerIndex -> parseGLTFSampler samplers (Just samplerIndex) == Nothing
                Nothing -> False
            _ -> False
    _ -> False

parseGLTFJSONMaybe :: BS.ByteString -> Maybe GLTFMatEntry
parseGLTFJSONMaybe bs = do
  A.Object root <- A.decodeStrict' bs :: Maybe A.Value
  guard (gltfMaterialRootExtensionsSupported root)
  guard (gltfMaterialTextureInfosSupported root)
  let (unsupportedOptionalExtensions, unsupportedOptionalOmitted) =
        optionalExtensionDiagnostics root

  -- Preserve array positions. Invalid unreferenced members remain holes; an
  -- invalid referenced member fails instead of renumbering later entries.
  images <- optionalArray root "images"
  textures <- optionalArray root "textures"
  samplers <- optionalArray root "samplers"
  let imageURIs = V.map parseImageUUID images
      texEntries = V.map parseTextureEntry textures
      resolveTexture texIdx = do
        guard (texIdx >= 0 && texIdx < V.length texEntries)
        (imgIdx, samplerIdx) <- texEntries V.! texIdx
        sampler <- parseGLTFSampler samplers samplerIdx
        guard (imgIdx >= 0 && imgIdx < V.length imageURIs)
        uuid <- imageURIs V.! imgIdx
        Just (uuid, sampler)
      textureInfo info = do
        idx <- AKM.lookup "index" info >>= exactIndex
        (u, sampler) <- resolveTexture idx
        xf <- parseGLTFTextureTransform info
        Just (u, xf, sampler)
      textureAt container key = case AKM.lookup key container of
        Nothing -> Just (nullUUID, Nothing, Nothing)
        Just (A.Object info) -> textureInfo info
        _ -> Nothing
      pbrMrTexture Nothing = Just (nullUUID, Nothing, Nothing)
      pbrMrTexture (Just p) = case AKM.lookup "metallicRoughnessTexture" p of
        Nothing -> Just (nullUUID, Nothing, Nothing)
        Just (A.Object info) -> textureInfo info
        _ -> Nothing

  -- SL material assets use one material. A multi-material payload is not
  -- silently truncated to materials[0].
  A.Array materials <- AKM.lookup "materials" root
  guard (V.length materials == 1)
  A.Object mat <- Just (V.head materials)
  pbr <- case AKM.lookup "pbrMetallicRoughness" mat of
    Nothing -> Just Nothing
    Just (A.Object p) -> Just (Just p)
    _ -> Nothing

  (baseColorTex, baseColorXform, baseColorSampler) <- case pbr >>= AKM.lookup "baseColorTexture" of
    Nothing -> Just (nullUUID, Nothing, Nothing)
    Just (A.Object info) -> textureInfo info
    _ -> Nothing
  (normalTex, normalXform, normalSampler) <- case AKM.lookup "normalTexture" mat of
    Nothing -> Just (nullUUID, Nothing, Nothing)
    Just (A.Object info) -> do
      (u, xf, sampler) <- textureInfo info
      Just (u, xf, sampler)
    _ -> Nothing
  (metRoughTex, metRoughXform, metRoughSampler) <- pbrMrTexture pbr
  (occlusionTex, occlusionXform, occlusionSampler) <- case AKM.lookup "occlusionTexture" mat of
    Nothing -> Just (nullUUID, Nothing, Nothing)
    Just (A.Object info) -> do
      (u, xf, sampler) <- textureInfo info
      Just (u, xf, sampler)
    _ -> Nothing
  (emissiveTex, emissiveXform, emissiveSampler) <- textureAt mat "emissiveTexture"
  (_, clearcoatObj) <- materialClearcoat mat
  (clearcoatTex, clearcoatXform, clearcoatSampler) <- case clearcoatObj of
    Nothing -> Just (nullUUID, Nothing, Nothing)
    Just obj -> textureAt obj "clearcoatTexture"
  (clearcoatRoughnessTex, clearcoatRoughnessXform,
   clearcoatRoughnessSampler) <- case clearcoatObj of
    Nothing -> Just (nullUUID, Nothing, Nothing)
    Just obj -> textureAt obj "clearcoatRoughnessTexture"
  (clearcoatNormalTex, clearcoatNormalXform,
   clearcoatNormalSampler) <- case clearcoatObj of
    Nothing -> Just (nullUUID, Nothing, Nothing)
    Just obj -> textureAt obj "clearcoatNormalTexture"
  (_, transmissionObj) <- materialTransmission mat
  (transmissionTex, transmissionXform, transmissionSampler) <- case transmissionObj of
    Nothing -> Just (nullUUID, Nothing, Nothing)
    Just obj -> textureAt obj "transmissionTexture"
  (_, volumeObj) <- materialVolume mat
  (thicknessTex, thicknessXform, thicknessSampler) <- case volumeObj of
    Nothing -> Just (nullUUID, Nothing, Nothing)
    Just obj -> textureAt obj "thicknessTexture"

  factors <- parseGLTFMaterialFactors mat

  Just GLTFMatEntry
    { gmeBaseColorTex = baseColorTex
    , gmeNormalTex = normalTex
    , gmeMetRoughTex = metRoughTex
    , gmeOcclusionTex = occlusionTex
    , gmeEmissiveTex = emissiveTex
    , gmeClearcoatTex = clearcoatTex
    , gmeClearcoatRoughnessTex = clearcoatRoughnessTex
    , gmeClearcoatNormalTex = clearcoatNormalTex
    , gmeTransmissionTex = transmissionTex
    , gmeThicknessTex = thicknessTex
    , gmeBaseColorR = gmfBaseColorR factors
    , gmeBaseColorG = gmfBaseColorG factors
    , gmeBaseColorB = gmfBaseColorB factors
    , gmeBaseColorA = gmfBaseColorA factors
    , gmeMetallicFactor = gmfMetallicFactor factors
    , gmeRoughnessFactor = gmfRoughnessFactor factors
    , gmeNormalScale = gmfNormalScale factors
    , gmeOcclusionStrength = gmfOcclusionStrength factors
    , gmeEmissiveR = gmfEmissiveR factors
    , gmeEmissiveG = gmfEmissiveG factors
    , gmeEmissiveB = gmfEmissiveB factors
    , gmeAlphaMode = gmfAlphaMode factors
    , gmeAlphaCutoff = gmfAlphaCutoff factors
    , gmeDoubleSided = gmfDoubleSided factors
    , gmeUnlit = gmfUnlit factors
    , gmeClearcoat = gmfClearcoat factors
    , gmeClearcoatFactor = gmfClearcoatFactor factors
    , gmeClearcoatRoughnessFactor = gmfClearcoatRoughnessFactor factors
    , gmeClearcoatNormalScale = gmfClearcoatNormalScale factors
    , gmeTransmission = gmfTransmission factors
    , gmeTransmissionFactor = gmfTransmissionFactor factors
    , gmeVolume = gmfVolume factors
    , gmeThicknessFactor = gmfThicknessFactor factors
    , gmeAttenuationDistance = gmfAttenuationDistance factors
    , gmeAttenuationR = gmfAttenuationR factors
    , gmeAttenuationG = gmfAttenuationG factors
    , gmeAttenuationB = gmfAttenuationB factors
    , gmeIor = gmfIor factors
    , gmeBaseColorXform = baseColorXform
    , gmeNormalXform = normalXform
    , gmeMetRoughXform = metRoughXform
    , gmeOcclusionXform = occlusionXform
    , gmeEmissiveXform = emissiveXform
    , gmeClearcoatXform = clearcoatXform
    , gmeClearcoatRoughnessXform = clearcoatRoughnessXform
    , gmeClearcoatNormalXform = clearcoatNormalXform
    , gmeTransmissionXform = transmissionXform
    , gmeThicknessXform = thicknessXform
    , gmeBaseColorSampler = baseColorSampler
    , gmeNormalSampler = normalSampler
    , gmeMetRoughSampler = metRoughSampler
    , gmeOcclusionSampler = occlusionSampler
    , gmeEmissiveSampler = emissiveSampler
    , gmeClearcoatSampler = clearcoatSampler
    , gmeClearcoatRoughnessSampler = clearcoatRoughnessSampler
    , gmeClearcoatNormalSampler = clearcoatNormalSampler
    , gmeTransmissionSampler = transmissionSampler
    , gmeThicknessSampler = thicknessSampler
    , gmeUnsupportedOptionalExtensions = unsupportedOptionalExtensions
    , gmeUnsupportedOptionalOmitted = unsupportedOptionalOmitted
    }

-- | Retain the optional-extension diagnostic promised by Phase 4 without
-- letting an asset grow a cache entry without bound. glTF declares extension
-- use at the root; nested extension payloads are deliberately not copied.
optionalExtensionDiagnostics :: A.Object -> ([T.Text], Int)
optionalExtensionDiagnostics root = case AKM.lookup "extensionsUsed" root of
  Nothing -> ([], 0)
  Just (A.Array values) ->
    let declared = map classify (V.toList values)
        invalidCount = length [() | Left () <- declared]
        unknown = Set.toAscList . Set.fromList $
          [ name
          | Right name <- declared
          , name `notElem` supportedMaterialExtensions
          ]
        retained = take optionalExtensionNameCap unknown
        overflow = max 0 (length unknown - optionalExtensionNameCap)
    in (retained, invalidCount + overflow)
  Just _ -> ([], 1)
 where
  classify (A.String name)
    | validExtensionIdentifier name = Right name
    | otherwise = Left ()
  classify _ = Left ()

optionalExtensionNameCap :: Int
optionalExtensionNameCap = 16

validExtensionIdentifier :: T.Text -> Bool
validExtensionIdentifier name =
  not (T.null name)
  && T.length (T.take 65 name) <= 64
  && T.all validChar name
 where
  validChar c =
    (c >= 'A' && c <= 'Z')
    || (c >= 'a' && c <= 'z')
    || (c >= '0' && c <= '9')
    || c == '_' || c == '-' || c == '.'

optionalArray :: A.Object -> AK.Key -> Maybe (V.Vector A.Value)
optionalArray obj key = case AKM.lookup key obj of
  Nothing -> Just V.empty
  Just (A.Array values) -> Just values
  _ -> Nothing

exactIndex :: A.Value -> Maybe Int
exactIndex (A.Number n) = case toBoundedInteger n of   -- with its bound: only a small whole number is an index
  Just i | i >= 0 -> Just i
  _ -> Nothing
exactIndex _ = Nothing

finiteFloat :: A.Value -> Maybe Float
finiteFloat (A.Number n) =
  let x = toRealFloat n
  in if isNaN x || isInfinite x then Nothing else Just x
finiteFloat _ = Nothing

boundedFloat :: A.Value -> Maybe Float
boundedFloat value = do
  x <- finiteFloat value
  guard (x >= 0 && x <= 1)
  Just x

nonNegativeFiniteFloat :: A.Value -> Maybe Float
nonNegativeFiniteFloat value = do
  x <- finiteFloat value
  guard (x >= 0)
  Just x

finiteProduct :: Float -> Float -> Maybe Float
finiteProduct a b =
  let x = a * b
  in if isNaN x || isInfinite x then Nothing else Just x

-- KHR_materials_emissive_strength is folded into the existing effective RGB
-- boundary, avoiding an ABI/layout change downstream. An extension payload
-- uses the schema default 1 when emissiveStrength is omitted; a present member
-- must be finite and nonnegative.
materialEmissiveStrength :: A.Object -> Maybe Float
materialEmissiveStrength mat = case AKM.lookup "extensions" mat of
  Nothing -> Just 1
  Just (A.Object exts) -> case AKM.lookup "KHR_materials_emissive_strength" exts of
    Nothing -> Just 1
    Just (A.Object ext) -> case AKM.lookup "emissiveStrength" ext of
      Nothing -> Just 1
      Just value -> nonNegativeFiniteFloat value
    _ -> Nothing
  _ -> Nothing

parseImageUUID :: A.Value -> Maybe LLUUID
parseImageUUID (A.Object img) = do
  A.String uri <- AKM.lookup "uri" img
  uuidFromString (T.unpack uri)
parseImageUUID _ = Nothing

parseTextureEntry :: A.Value -> Maybe (Int, Maybe Int)
parseTextureEntry (A.Object tex) = do
  source <- AKM.lookup "source" tex >>= exactIndex
  sampler <- case AKM.lookup "sampler" tex of
    Nothing -> Just Nothing
    Just value -> Just <$> exactIndex value
  Just (source, sampler)
parseTextureEntry _ = Nothing

-- Retain explicit/defaulted fields while accepting every legal glTF core
-- sampler state. Effective code generation applies the renderer choice only at
-- the event boundary.
parseGLTFSampler :: V.Vector A.Value -> Maybe Int -> Maybe (Maybe GLTFSampler)
parseGLTFSampler _ Nothing = Just Nothing
parseGLTFSampler samplers (Just idx) = do
  guard (idx >= 0 && idx < V.length samplers)
  A.Object sampler <- Just (samplers V.! idx)
  mag <- legalOptional sampler "magFilter" [9728, 9729]
  minF <- legalOptional sampler "minFilter" [9728, 9729, 9984, 9985, 9986, 9987]
  ws <- legalOptional sampler "wrapS" [33071, 33648, 10497]
  wt <- legalOptional sampler "wrapT" [33071, 33648, 10497]
  Just (Just (GLTFSampler mag minF ws wt))
 where
  legalOptional obj key legal = case AKM.lookup key obj of
    Nothing -> Just Nothing
    Just value -> do
      actual <- exactIndex value
      guard (actual `elem` legal)
      Just (Just actual)

pbrFactor1 :: Maybe A.Object -> AK.Key -> Float -> Maybe Float
pbrFactor1 Nothing _ def = Just def
pbrFactor1 (Just p) key def = case AKM.lookup key p of
  Nothing -> Just def
  Just value -> boundedFloat value

pbrFactor4 :: Maybe A.Object -> AK.Key -> (Float,Float,Float,Float)
           -> Maybe (Float,Float,Float,Float)
pbrFactor4 Nothing _ def = Just def
pbrFactor4 (Just p) key def = case AKM.lookup key p of
  Nothing -> Just def
  Just (A.Array values) | V.length values == 4 -> do
    r <- boundedFloat (values V.! 0)
    g <- boundedFloat (values V.! 1)
    b <- boundedFloat (values V.! 2)
    a <- boundedFloat (values V.! 3)
    Just (r,g,b,a)
  _ -> Nothing

factor3 :: A.Object -> AK.Key -> (Float,Float,Float) -> Maybe (Float,Float,Float)
factor3 obj key def = case AKM.lookup key obj of
  Nothing -> Just def
  Just (A.Array values) | V.length values == 3 -> do
    x <- boundedFloat (values V.! 0)
    y <- boundedFloat (values V.! 1)
    z <- boundedFloat (values V.! 2)
    Just (x,y,z)
  _ -> Nothing

-- Decode one textureInfo's effective coordinate set and optional KHR payload.
-- KHR's inner texCoord overrides the outer value. Unknown optional texture-info
-- extensions are ignored; if required, the root allowlist has already rejected.
parseGLTFTextureTransform :: A.Object -> Maybe (Maybe (Float,Float,Float,Float,Float))
parseGLTFTextureTransform info = do
  outerCoord <- texCoordField info
  (innerCoord, xform) <- case AKM.lookup "extensions" info of
    Nothing -> Just (Nothing, Nothing)
    Just (A.Object exts) -> case AKM.lookup "KHR_texture_transform" exts of
      Nothing -> Just (Nothing, Nothing)
      Just (A.Object kt) -> do
        coord <- texCoordFieldOptional kt
        (oS,oT) <- vec2Field kt "offset" (0,0)
        (sS,sT) <- vec2Field kt "scale" (1,1)
        rot <- case AKM.lookup "rotation" kt of
          Nothing -> Just 0
          Just value -> finiteFloat value
        let xf = if oS == 0 && oT == 0 && rot == 0 && sS == 1 && sT == 1
                   then Nothing else Just (oS,oT,rot,sS,sT)
        Just (coord, xf)
      _ -> Nothing
    _ -> Nothing
  guard (maybe outerCoord id innerCoord == 0)
  Just xform

texCoordField :: A.Object -> Maybe Int
texCoordField obj = case AKM.lookup "texCoord" obj of
  Nothing -> Just 0
  Just value -> exactIndex value

texCoordFieldOptional :: A.Object -> Maybe (Maybe Int)
texCoordFieldOptional obj = case AKM.lookup "texCoord" obj of
  Nothing -> Just Nothing
  Just value -> Just <$> exactIndex value

vec2Field :: A.Object -> AK.Key -> (Float,Float) -> Maybe (Float,Float)
vec2Field obj key def = case AKM.lookup key obj of
  Nothing -> Just def
  Just (A.Array values) | V.length values == 2 ->
    (,) <$> finiteFloat (values V.! 0) <*> finiteFloat (values V.! 1)
  _ -> Nothing

requiredExtsSupported :: A.Object -> Maybe ()
requiredExtsSupported root = case AKM.lookup "extensionsRequired" root of
  Nothing -> Just ()
  Just (A.Array values) -> do
    names <- mapM asText (V.toList values)
    used <- extensionsUsedNames root
    guard (all (`elem` supportedMaterialExtensions) names)
    guard (all (`elem` used) names)
  _ -> Nothing
 where
  asText (A.String t) = Just t
  asText _ = Nothing

supportedMaterialExtensions :: [T.Text]
supportedMaterialExtensions =
  [ "KHR_texture_transform"
  , "KHR_materials_emissive_strength"
  , "KHR_materials_unlit"
  , "KHR_materials_clearcoat"
  , "KHR_materials_transmission"
  , "KHR_materials_volume"
  , "KHR_materials_ior"
  ]

extensionsUsedNames :: A.Object -> Maybe [T.Text]
extensionsUsedNames root = case AKM.lookup "extensionsUsed" root of
  Nothing -> Just []
  Just (A.Array values) -> mapM asText (V.toList values)
  _ -> Nothing
 where
  asText (A.String name) = Just name
  asText _ = Nothing

materialUnlit :: A.Object -> Maybe Bool
materialUnlit mat = case AKM.lookup "extensions" mat of
  Nothing -> Just False
  Just (A.Object exts) -> case AKM.lookup "KHR_materials_unlit" exts of
    Nothing -> Just False
    Just (A.Object _) -> Just True
    _ -> Nothing
  _ -> Nothing

-- | Presence and object payload for KHR_materials_clearcoat. The object is
-- retained only long enough for shared scalar and textureInfo validation.
materialClearcoat :: A.Object -> Maybe (Bool, Maybe A.Object)
materialClearcoat mat = case AKM.lookup "extensions" mat of
  Nothing -> Just (False, Nothing)
  Just (A.Object exts) -> case AKM.lookup "KHR_materials_clearcoat" exts of
    Nothing -> Just (False, Nothing)
    Just (A.Object payload) -> Just (True, Just payload)
    _ -> Nothing
  _ -> Nothing

materialTransmission :: A.Object -> Maybe (Bool, Maybe A.Object)
materialTransmission mat = case AKM.lookup "extensions" mat of
  Nothing -> Just (False, Nothing)
  Just (A.Object exts) -> case AKM.lookup "KHR_materials_transmission" exts of
    Nothing -> Just (False, Nothing)
    Just (A.Object payload) -> Just (True, Just payload)
    _ -> Nothing
  _ -> Nothing

materialVolume :: A.Object -> Maybe (Bool, Maybe A.Object)
materialVolume mat = case AKM.lookup "extensions" mat of
  Nothing -> Just (False, Nothing)
  Just (A.Object exts) -> case AKM.lookup "KHR_materials_volume" exts of
    Nothing -> Just (False, Nothing)
    Just (A.Object payload) -> Just (True, Just payload)
    _ -> Nothing
  _ -> Nothing

materialIor :: A.Object -> Maybe Float
materialIor mat = case AKM.lookup "extensions" mat of
  Nothing -> Just 1.5
  Just (A.Object exts) -> case AKM.lookup "KHR_materials_ior" exts of
    Nothing -> Just 1.5
    Just (A.Object payload) -> case AKM.lookup "ior" payload of
      Nothing -> Just 1.5
      Just value -> do
        result <- finiteFloat value
        -- Ratified KHR_materials_ior admits the exact zero compatibility
        -- value in addition to the physical [1,+inf) domain.  Zero maps to
        -- an effective infinite IOR / dielectric Fresnel reflectance 1.
        guard (result == 0 || result >= 1)
        Just result
    _ -> Nothing
  _ -> Nothing

materialHasSpecGloss :: A.Object -> Maybe Bool
materialHasSpecGloss mat = case AKM.lookup "extensions" mat of
  Nothing -> Just False
  Just (A.Object exts) -> case AKM.lookup "KHR_materials_pbrSpecularGlossiness" exts of
    Nothing -> Just False
    Just (A.Object _) -> Just True
    _ -> Nothing
  _ -> Nothing

unlitDeclarationsSupported :: A.Object -> Maybe ()
unlitDeclarationsSupported root = do
  materials <- optionalArray root "materials"
  unlitFlags <- mapM one (V.toList materials)
  if or unlitFlags
    then do
      used <- extensionsUsedNames root
      guard ("KHR_materials_unlit" `elem` used)
    else Just ()
 where
  one (A.Object mat) = materialUnlit mat
  one _ = Nothing

clearcoatDeclarationsSupported :: A.Object -> Maybe ()
clearcoatDeclarationsSupported root = do
  materials <- optionalArray root "materials"
  uses <- mapM one (V.toList materials)
  if or uses
    then do
      used <- extensionsUsedNames root
      guard ("KHR_materials_clearcoat" `elem` used)
    else Just ()
 where
  one (A.Object mat) = do
    unlit <- materialUnlit mat
    (clearcoat, _) <- materialClearcoat mat
    specGloss <- materialHasSpecGloss mat
    guard (not clearcoat || not unlit)
    guard (not clearcoat || not specGloss)
    Just clearcoat
  one _ = Nothing

transmissionVolumeDeclarationsSupported :: A.Object -> Maybe ()
transmissionVolumeDeclarationsSupported root = do
  materials <- optionalArray root "materials"
  flags <- mapM one (V.toList materials)
  let anyT = any (\(t,_,_) -> t) flags
      anyV = any (\(_,v,_) -> v) flags
      anyI = any (\(_,_,i) -> i) flags
  if anyT || anyV || anyI
    then do
      used <- extensionsUsedNames root
      guard (not anyT || "KHR_materials_transmission" `elem` used)
      guard (not anyV || "KHR_materials_volume" `elem` used)
      guard (not anyI || "KHR_materials_ior" `elem` used)
    else Just ()
 where
  one (A.Object mat) = do
    unlit <- materialUnlit mat
    specGloss <- materialHasSpecGloss mat
    (transmission, _) <- materialTransmission mat
    (volume, _) <- materialVolume mat
    let ior = case AKM.lookup "extensions" mat of
          Just (A.Object exts) -> AKM.member "KHR_materials_ior" exts
          _ -> False
    guard (not transmission || not unlit)
    guard (not transmission || not specGloss)
    guard (not volume || transmission)
    -- IOR applies to every compatible metallic-roughness material; it does
    -- not depend on transmission.  The extension itself excludes both unlit
    -- and the legacy specular-glossiness workflow.
    guard (not ior || not unlit)
    guard (not ior || not specGloss)
    guard (not volume || not unlit)
    guard (not volume || not specGloss)
    Just (transmission, volume, ior)
  one _ = Nothing

-- | Root-level required-extension policy shared with non-world material
-- ingestion. Unknown optional extensions remain valid and are ignored.
gltfMaterialRootExtensionsSupported :: A.Object -> Bool
gltfMaterialRootExtensionsSupported root =
  case requiredExtsSupported root
       >> unlitDeclarationsSupported root
       >> clearcoatDeclarationsSupported root
       >> transmissionVolumeDeclarationsSupported root of
    Just () -> True
    Nothing -> False

-- | Validate the identity and effective coordinate contract of every core
-- material textureInfo.  A present textureInfo must carry an exact,
-- nonnegative in-range texture index.  This renderer currently consumes only
-- TEXCOORD_0, including the effective KHR_texture_transform override; other
-- nonnegative coordinate sets are rejected instead of being silently erased.
gltfMaterialTextureInfosSupported :: A.Object -> Bool
gltfMaterialTextureInfosSupported root =
  case (optionalArray root "textures", optionalArray root "samplers",
        optionalArray root "materials") of
    (Just textures, Just samplers, Just materials) ->
      all (materialValid textures samplers) (V.toList materials)
    _ -> False
 where
  materialValid textures samplers (A.Object mat) =
    pbrValid textures samplers mat
    && all (slotValid textures samplers mat)
         ["normalTexture", "occlusionTexture", "emissiveTexture"]
    && clearcoatValid textures samplers mat
    && transmissionVolumeValid textures samplers mat
  materialValid _ _ _ = False

  pbrValid textures samplers mat = case AKM.lookup "pbrMetallicRoughness" mat of
    Nothing -> True
    Just (A.Object pbr) ->
      all (slotValid textures samplers pbr)
        ["baseColorTexture", "metallicRoughnessTexture"]
    _ -> False

  clearcoatValid textures samplers mat = case materialClearcoat mat of
    Nothing -> False
    Just (_, Nothing) -> True
    Just (_, Just payload) -> all (slotValid textures samplers payload)
      ["clearcoatTexture", "clearcoatRoughnessTexture", "clearcoatNormalTexture"]

  transmissionVolumeValid textures samplers mat =
    case (materialTransmission mat, materialVolume mat) of
      (Just (_, transmission), Just (_, volume)) ->
        maybe True (\payload -> slotValid textures samplers payload "transmissionTexture") transmission
        && maybe True (\payload -> slotValid textures samplers payload "thicknessTexture") volume
      _ -> False

  slotValid textures samplers container key = case AKM.lookup key container of
    Nothing -> True
    Just (A.Object info) -> case textureInfoContract textures samplers info of
      Just () -> True
      Nothing -> False
    _ -> False

  textureInfoContract textures samplers info = do
    textureIndex <- AKM.lookup "index" info >>= exactIndex
    guard (textureIndex < V.length textures)
    A.Object texture <- Just (textures V.! textureIndex)
    samplerIndex <- case AKM.lookup "sampler" texture of
      Nothing -> Just Nothing
      Just value -> Just <$> exactIndex value
    _ <- parseGLTFSampler samplers samplerIndex
    _ <- parseGLTFTextureTransform info
    Just ()

textureInfoEffectiveTexCoord :: A.Object -> Maybe Int
textureInfoEffectiveTexCoord info = do
  outer <- texCoordField info
  case AKM.lookup "extensions" info of
    Nothing -> Just outer
    Just (A.Object exts) -> case AKM.lookup "KHR_texture_transform" exts of
      Nothing -> Just outer
      Just (A.Object transform) -> do
        inner <- texCoordFieldOptional transform
        Just (maybe outer id inner)
      _ -> Nothing
    _ -> Nothing

-- | Parse every core scalar/default/dependency used by the renderer without
-- imposing the world route's UUID texture-URI policy.
parseGLTFMaterialFactors :: A.Object -> Maybe GLTFMaterialFactors
parseGLTFMaterialFactors mat = do
  unlit <- materialUnlit mat
  (clearcoat, clearcoatObj) <- materialClearcoat mat
  (transmission, transmissionObj) <- materialTransmission mat
  (volume, volumeObj) <- materialVolume mat
  guard (not clearcoat || not unlit)
  guard (not transmission || not unlit)
  guard (not volume || transmission)
  specGloss <- materialHasSpecGloss mat
  guard (not clearcoat || not specGloss)
  guard (not transmission || not specGloss)
  let iorPresent = case AKM.lookup "extensions" mat of
        Just (A.Object exts) -> AKM.member "KHR_materials_ior" exts
        _ -> False
  guard (not iorPresent || not unlit)
  guard (not iorPresent || not specGloss)
  pbr <- case AKM.lookup "pbrMetallicRoughness" mat of
    Nothing -> Just Nothing
    Just (A.Object value) -> Just (Just value)
    _ -> Nothing
  (bcR, bcG, bcB, bcA) <- pbrFactor4 pbr "baseColorFactor" (1,1,1,1)
  metallicFactor <- pbrFactor1 pbr "metallicFactor" 1
  roughnessFactor <- pbrFactor1 pbr "roughnessFactor" 1
  normalScale <- textureScalar mat "normalTexture" "scale" finiteFloat
  occlusionStrength <-
    textureScalar mat "occlusionTexture" "strength" boundedFloat
  (emissiveBaseR, emissiveBaseG, emissiveBaseB) <-
    factor3 mat "emissiveFactor" (0,0,0)
  emissiveStrength <- materialEmissiveStrength mat
  emissiveR <- finiteProduct emissiveBaseR emissiveStrength
  emissiveG <- finiteProduct emissiveBaseG emissiveStrength
  emissiveB <- finiteProduct emissiveBaseB emissiveStrength
  alphaMode <- case AKM.lookup "alphaMode" mat of
    Nothing -> Just 0
    Just (A.String "OPAQUE") -> Just 0
    Just (A.String "BLEND") -> Just 1
    Just (A.String "MASK") -> Just 2
    _ -> Nothing
  -- Core glTF deliberately has no maximum alphaCutoff: in MASK mode a value
  -- above one makes every possible base alpha fail the strict cutoff test.
  -- The schema also makes alphaCutoff dependent on an explicitly authored
  -- alphaMode; accepting an orphan cutoff would silently bless invalid glTF.
  alphaCutoff <- case (AKM.lookup "alphaMode" mat,
                       AKM.lookup "alphaCutoff" mat) of
    (Nothing, Nothing) -> Just 0.5
    (Nothing, Just _) -> Nothing
    (Just _, Nothing) -> Just 0.5
    (Just _, Just value) -> nonNegativeFiniteFloat value
  doubleSided <- case AKM.lookup "doubleSided" mat of
    Nothing -> Just False
    Just (A.Bool value) -> Just value
    _ -> Nothing
  clearcoatFactor <- extensionScalar clearcoatObj "clearcoatFactor" 0 boundedFloat
  clearcoatRoughness <- extensionScalar clearcoatObj
    "clearcoatRoughnessFactor" 0 boundedFloat
  clearcoatNormalScale <- case clearcoatObj of
    Nothing -> Just 1
    Just payload -> textureScalar payload "clearcoatNormalTexture" "scale" finiteFloat
  transmissionFactor <- extensionScalar transmissionObj "transmissionFactor" 0 boundedFloat
  thicknessFactor <- extensionScalar volumeObj "thicknessFactor" 0 nonNegativeFiniteFloat
  attenuationDistance <- case volumeObj >>= AKM.lookup "attenuationDistance" of
    Nothing -> Just (1/0)
    Just value -> do
      result <- finiteFloat value
      guard (result > 0)
      Just result
  (attenuationR, attenuationG, attenuationB) <- case volumeObj of
    Nothing -> Just (1,1,1)
    Just payload -> factor3 payload "attenuationColor" (1,1,1)
  ior <- materialIor mat
  Just GLTFMaterialFactors
    { gmfBaseColorR = bcR
    , gmfBaseColorG = bcG
    , gmfBaseColorB = bcB
    , gmfBaseColorA = bcA
    , gmfMetallicFactor = metallicFactor
    , gmfRoughnessFactor = roughnessFactor
    , gmfNormalScale = normalScale
    , gmfOcclusionStrength = occlusionStrength
    , gmfEmissiveR = emissiveR
    , gmfEmissiveG = emissiveG
    , gmfEmissiveB = emissiveB
    , gmfAlphaMode = alphaMode
    , gmfAlphaCutoff = alphaCutoff
    , gmfDoubleSided = doubleSided
    , gmfUnlit = unlit
    , gmfClearcoat = clearcoat
    , gmfClearcoatFactor = clearcoatFactor
    , gmfClearcoatRoughnessFactor = clearcoatRoughness
    , gmfClearcoatNormalScale = clearcoatNormalScale
    , gmfTransmission = transmission
    , gmfTransmissionFactor = transmissionFactor
    , gmfVolume = volume
    , gmfThicknessFactor = thicknessFactor
    , gmfAttenuationDistance = attenuationDistance
    , gmfAttenuationR = attenuationR
    , gmfAttenuationG = attenuationG
    , gmfAttenuationB = attenuationB
    , gmfIor = ior
    }
 where
  extensionScalar Nothing _ def _ = Just def
  extensionScalar (Just payload) key def parser = case AKM.lookup key payload of
    Nothing -> Just def
    Just value -> parser value
  textureScalar container textureKey scalarKey parser =
    case AKM.lookup textureKey container of
      Nothing -> Just 1
      Just (A.Object info) -> case AKM.lookup scalarKey info of
        Nothing -> Just 1
        Just value -> parser value
      _ -> Nothing

markReady :: GLTFMatCache -> LLUUID -> GLTFMatEntry -> IO ()
markReady gmc uuid entry = do
  -- Insert as Ready AND enforce the FIFO cap in ONE STM transaction (atomic with
  -- the insert; never evicts the just-inserted entry — it carries the highest
  -- seqNo). Ready-only eviction: an in-flight GCEDownloading or retry-pending
  -- GCEFailed is never a victim.
  evicted <- atomically $ do
    seqNo <- readTVar (gmcInsertSeq gmc)
    let !seqNo' = seqNo + 1
    writeTVar (gmcInsertSeq gmc) seqNo'
    modifyTVar' (gmcVersion gmc) (+ 1)   -- COLLECT RIP rung 1: Ready-set mutation (insert + any evictions below, same tx)
    modifyTVar' (gmcEntries gmc) $ Map.insert uuid (GCEReady seqNo' entry)
    m <- readTVar (gmcEntries gmc)
    let readyKeyed = [ (u, s) | (u, GCEReady s _) <- Map.toList m ]
        nReady     = length readyKeyed
    victims <-
      if nReady <= gltfCacheCap
        then pure []
        else do
          let evictCnt = nReady - gltfCacheCap
              -- Insertion-order (FIFO): oldest-inserted (smallest seq) first.
              vs       = map fst (take evictCnt (sortOn snd readyKeyed))
          modifyTVar' (gmcEntries gmc) $ \mm -> foldr Map.delete mm vs
          -- Prune sibling retry budget (same material-UUID key as gmcEntries —
          -- a genuine match, not a no-op).
          modifyTVar' (gmcAttempts gmc) $ \am -> foldr Map.delete am vs
          pure vs
    -- Ship-of-Theseus item 4 (d): record this Ready-set mutation for the engine table
    -- (drained on the render thread, scene_set/remove_gltf_material). Enqueued in the
    -- SAME transaction as the gmcEntries mutation, so the engine table tracks the cache
    -- exactly — a Ready insert/overwrite ⇒ Upsert, each FIFO eviction ⇒ Remove. A victim
    -- is never the just-inserted uuid (it carries the highest seqNo), so the disjoint
    -- upsert-then-removes order is immaterial. Chronological append (N is tiny).
    modifyTVar' (gmcEventQueue gmc) (\q -> q ++ (GMEUpsert uuid entry : map GMERemove victims))
    pure victims
  let nEvicted = length evicted
  when (nEvicted > 0) $ do
    putStrLn $ "[GLTF] cache cap: evicted " ++ show nEvicted
             ++ " Ready materials (FIFO, cap " ++ show gltfCacheCap ++ ")"
    hFlush stdout
  n <- atomicModifyIORef' (gmcDecoded gmc) (\x -> (x + 1, x + 1))
  when (n <= 5) $ do
    putStrLn $ "[GLTF] Decoded material " ++ take 8 (uuidToString uuid)
             ++ " baseColor=" ++ take 8 (uuidToString (gmeBaseColorTex entry))
    hFlush stdout

markFailed :: GLTFMatCache -> LLUUID -> String -> IO ()
markFailed gmc uuid reason = do
  atomically $ do
    modifyTVar' (gmcVersion gmc) (+ 1)   -- COLLECT RIP rung 1: may replace a Ready entry
    modifyTVar' (gmcEntries gmc) $ Map.insert uuid (GCEFailed reason)
    modifyTVar' (gmcAttempts gmc) $ Map.insertWith (+) uuid 1
  n <- atomicModifyIORef' (gmcFailed gmc) (\x -> (x + 1, x + 1))
  when (n <= 3) $ do
    putStrLn $ "[GLTF FAIL] " ++ take 8 (uuidToString uuid) ++ ": " ++ reason
    hFlush stdout
