{-# LANGUAGE BangPatterns #-}
-- | Avatar attachment cache — persists avatar attachments (including HUDs)
-- across teleports and between sessions.  After TP the sim inconsistently
-- delivers attachment child prims; this cache fills the gaps.
module Viewer.AvatarCache
  ( AvatarCache(..)
  , CachedAttachment(..)
  , newAvatarCache
  , loadFromDisk
  , saveToDisk
  , snapshotAttachments
  , handleCacheTick
  , lookupFaceData
    -- * Binary codecs (exported for Viewer.HudCache — do NOT duplicate; format-drift risk)
  , putCA
  , getCA
  ) where

import Control.Exception (try, SomeException)
import Data.Binary.Get
import Data.Binary.Put
import Data.IORef
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Time.Clock (UTCTime, diffUTCTime)
import Data.Word (Word8, Word16, Word32)
import System.Directory (doesFileExist)
import System.IO (hFlush, stdout)
import qualified Viewer.SafeFile as SF
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS

import LLCommon.UUID (LLUUID(..), nullUUID, uuidToString)
import LLPrimitive.TextureEntry (LLTextureEntry(..))
import Viewer.SceneTypes
import Viewer.DiskCacheCap (cacheWriteAdmitPeek)

-- ============================================================
-- Types
-- ============================================================

-- | Serializable attachment record.  Parent stored by UUID, not LocalID.
data CachedAttachment = CachedAttachment
  { caFullID          :: !LLUUID
  , caParentFullID    :: !LLUUID
  , caPCode           :: !Word8
  , caMaterial        :: !Word8
  , caClickAction     :: !Word8
  , caState           :: !Word8
  , caUpdateFlags     :: !Word32
  , caScaleX          :: !Float
  , caScaleY          :: !Float
  , caScaleZ          :: !Float
  , caPosX            :: !Float
  , caPosY            :: !Float
  , caPosZ            :: !Float
  , caRotX            :: !Float
  , caRotY            :: !Float
  , caRotZ            :: !Float
  , caRotW            :: !Float
  , caVolume          :: !VolumeParams
  , caTextureIDs      :: ![LLUUID]
  , caFaceData        :: ![LLTextureEntry]
  , caMeshID          :: !(Maybe LLUUID)
  , caIsSculpt        :: !Bool
  , caSculptID        :: !(Maybe LLUUID)
  , caSculptType      :: !Word8
  , caRenderMaterials :: !(Map Word8 LLUUID)
  , caGLTFOverrides   :: !(Map Word8 LLUUID)
  } deriving (Show)

-- | In-memory cache state.
data AvatarCache = AvatarCache
  { acCacheRef     :: !(IORef (Maybe [CachedAttachment]))
  , acSettleRef    :: !(IORef (Maybe (UTCTime, Set LLUUID)))
  , acInjectedRef  :: !(IORef Bool)
  , acSyntheticRef :: !(IORef Word32)
  , acSynthSetRef  :: !(IORef (Map LLUUID Word32))
  , acFaceDataRef  :: !(IORef (Map LLUUID ([LLUUID], [LLTextureEntry])))
    -- ^ Fallback face data keyed by object UUID.  Populated at snapshot time
    --   (when scripts have set correct alphas).  The render loop consults this
    --   when an object has all-zero face alphas.
  }

{-# INLINE newAvatarCache #-}
newAvatarCache :: IO AvatarCache
newAvatarCache = AvatarCache
  <$> newIORef Nothing
  <*> newIORef Nothing
  <*> newIORef False
  <*> newIORef 0xFFF00000
  <*> newIORef Map.empty
  <*> newIORef Map.empty

-- | Look up cached face data by mesh UUID (stable across TPs).
-- Returns Just (textureIDs, faceData) if we have known-good face data.
{-# INLINE lookupFaceData #-}
lookupFaceData :: AvatarCache -> LLUUID -> IO (Maybe ([LLUUID], [LLTextureEntry]))
lookupFaceData ac meshUUID = do
  fdMap <- readIORef (acFaceDataRef ac)
  pure (Map.lookup meshUUID fdMap)

-- ============================================================
-- Snapshot: scene graph → [CachedAttachment]
-- ============================================================

-- | Extract all avatar attachments from the scene graph (pure).
-- Includes roots, children, grandchildren, and HUDs.
{-# INLINE snapshotAttachments #-}
snapshotAttachments :: Map Word32 SceneObject -> Word32 -> LLUUID -> [CachedAttachment]
snapshotAttachments objects avLocalID avUUID
  | avLocalID == 0 = []
  | otherwise =
    let elems = Map.elems objects
        -- Root attachments: direct children of avatar (any soState).
        -- Include soState=0 objects because the sim often delivers attachment
        -- child prims with state=0 (attachment point not yet set).  Without
        -- caching these, ~25 objects are lost per TP.
        roots = filter (\so -> soParentID so == avLocalID
                             && soLocalID so /= avLocalID
                             && soPCode so /= 47) elems
        rootIDs = Set.fromList (map soLocalID roots)
        -- Children of root attachments
        children = filter (\so -> Set.member (soParentID so) rootIDs) elems
        childIDs = Set.fromList (map soLocalID children)
        -- Grandchildren
        grandchildren = filter (\so -> Set.member (soParentID so) childIDs) elems
        gcIDs = Set.fromList (map soLocalID grandchildren)
        -- Great-grandchildren (rare but possible)
        greatGC = filter (\so -> Set.member (soParentID so) gcIDs) elems

        allObjsRaw = roots ++ children ++ grandchildren ++ greatGC

        -- Deduplicate by UUID: prefer the version with non-zero face alphas
        -- (after dedup-merge, both synthetic and real may exist briefly)
        dedupByUUID objs =
          let grouped = Map.fromListWith pickBetter
                [(soFullID so, so) | so <- objs]
              pickBetter a b
                | allZeroAlpha a && not (allZeroAlpha b) = b
                | otherwise = a
              allZeroAlpha so = not (null (soFaceData so))
                             && all (\te -> teColorA te < 0.01) (soFaceData so)
          in Map.elems grouped
        allObjs = dedupByUUID allObjsRaw

        -- Resolve parents BEFORE deduplication removes their alternate LocalID.
        -- During handoff a live parent and its shelter share a UUID; the chosen
        -- child may still reference either copy. Using only allObjs turned that
        -- valid edge into nullUUID, so assignChildren skipped it on the next TP.
        localToFull = Map.fromList $
          (avLocalID, avUUID) :
          [(soLocalID so, soFullID so) | so <- allObjsRaw]

        toCA so = CachedAttachment
          { caFullID          = soFullID so
          , caParentFullID    = Map.findWithDefault nullUUID (soParentID so) localToFull
          , caPCode           = soPCode so
          , caMaterial        = soMaterial so
          , caClickAction     = soClickAction so
          , caState           = soState so
          , caUpdateFlags     = soUpdateFlags so
          , caScaleX          = soScaleX so
          , caScaleY          = soScaleY so
          , caScaleZ          = soScaleZ so
          , caPosX            = soPosX so
          , caPosY            = soPosY so
          , caPosZ            = soPosZ so
          , caRotX            = soRotX so
          , caRotY            = soRotY so
          , caRotZ            = soRotZ so
          , caRotW            = soRotW so
          , caVolume          = soVolume so
          , caTextureIDs      = soTextureIDs so
          , caFaceData        = soFaceData so
          , caMeshID          = soMeshID so
          , caIsSculpt        = soIsSculpt so
          , caSculptID        = soSculptID so
          , caSculptType      = soSculptType so
          , caRenderMaterials = soRenderMaterials so
          , caGLTFOverrides   = soGLTFOverrides so
          }
    in map toCA allObjs

-- | Collect the UUID set of all attachments (for settle detection).
collectAttachUUIDs :: Map Word32 SceneObject -> Word32 -> Set LLUUID
collectAttachUUIDs objects avLocalID
  | avLocalID == 0 = Set.empty
  | otherwise =
    let elems = Map.elems objects
        roots = filter (\so -> soParentID so == avLocalID
                             && soLocalID so /= avLocalID
                             && soPCode so /= 47) elems
        rootIDs = Set.fromList (map soLocalID roots)
        children = filter (\so -> Set.member (soParentID so) rootIDs) elems
        childIDs = Set.fromList (map soLocalID children)
        grandchildren = filter (\so -> Set.member (soParentID so) childIDs) elems
        gcIDs = Set.fromList (map soLocalID grandchildren)
        greatGC = filter (\so -> Set.member (soParentID so) gcIDs) elems
    in Set.fromList [soFullID so | so <- roots ++ children ++ grandchildren ++ greatGC]

-- B4 (scene-graph → C++ migration, 2026-06-17): the entire
-- "[CachedAttachment] → scene graph" injection cluster was RETIRED along with the
-- shared Haskell ucSceneGraph TVar. 'injectAll'/'dedupSynthetics' (+ their private
-- helpers toSceneObject/assignIDs/assignChildren/allFaceAlphasZero) wrote synthetic
-- SceneObjects into that TVar; nothing called them since the C++ scene store became
-- authoritative. The live attachment-restore path lives in
-- 'Viewer.AvatarAttachmentCache' (which keeps its own copies of these helpers and
-- routes through the C++ store). See [[project_scenegraph_cpp_migration_scope_2026-06-16]].

-- ============================================================
-- Per-frame handler
-- ============================================================

-- | Called every frame when avatar is found.
-- Manages settle timer → snapshot → face data fallback map.
-- No injection: server sends all objects. We only provide face data fallback
-- for script-controlled parts that arrive with alpha=0 after TP.
{-# INLINE handleCacheTick #-}
handleCacheTick :: AvatarCache
               -> Map Word32 SceneObject -> Word32 -> LLUUID -> UTCTime -> IO ()
handleCacheTick ac objects avLocalID avUUID now = do
  -- Settle timer: track attachment mesh UUIDs, snapshot when stable for 5s
  let currentMeshes = collectAttachMeshUUIDs objects avLocalID
  mSettle <- readIORef (acSettleRef ac)
  case mSettle of
    Nothing -> do
      -- First frame with avatar — start tracking
      writeIORef (acSettleRef ac) (Just (now, currentMeshes))
    Just (startTime, lastMeshes)
      | currentMeshes /= lastMeshes -> do
          -- Set changed — restart timer
          writeIORef (acSettleRef ac) (Just (now, currentMeshes))
      | diffUTCTime now startTime >= 5.0 -> do
          -- Stable for 5 seconds — build face data map keyed by MESH UUID
          -- (mesh UUIDs are stable across TPs, unlike object UUIDs)
          let elems = Map.elems objects
              roots = filter (\so -> soParentID so == avLocalID
                                  && soLocalID so /= avLocalID
                                  && soPCode so /= 47) elems
              rootIDs = Set.fromList (map soLocalID roots)
              children = filter (\so -> Set.member (soParentID so) rootIDs) elems
              childIDs = Set.fromList (map soLocalID children)
              grandchildren = filter (\so -> Set.member (soParentID so) childIDs) elems
              allAttach = roots ++ children ++ grandchildren
              -- Build mesh UUID → face data map (only for objects with good alphas)
              fdMap = Map.fromList
                [ (mid, (soTextureIDs so, soFaceData so))
                | so <- allAttach
                , Just mid <- [soMeshID so]
                , not (null (soFaceData so))
                , any (\te -> teColorA te > 0.01) (soFaceData so)
                ]
          writeIORef (acFaceDataRef ac) fdMap
          writeIORef (acSettleRef ac) Nothing  -- stop watching until next change
          -- Also snapshot for disk persistence
          let !attachments = snapshotAttachments objects avLocalID avUUID
          writeIORef (acCacheRef ac) (Just attachments)
          saveToDisk avUUID attachments
          putStrLn $ "[AvatarCache] Snapshot: " ++ show (length attachments)
                   ++ " attachments, " ++ show (Map.size fdMap)
                   ++ " mesh face data entries"
          hFlush stdout
      | otherwise -> pure ()  -- still settling

-- | Collect mesh UUIDs of all attachments (for settle detection).
collectAttachMeshUUIDs :: Map Word32 SceneObject -> Word32 -> Set LLUUID
collectAttachMeshUUIDs objects avLocalID
  | avLocalID == 0 = Set.empty
  | otherwise =
    let elems = Map.elems objects
        roots = filter (\so -> soParentID so == avLocalID
                             && soLocalID so /= avLocalID
                             && soPCode so /= 47) elems
        rootIDs = Set.fromList (map soLocalID roots)
        children = filter (\so -> Set.member (soParentID so) rootIDs) elems
        childIDs = Set.fromList (map soLocalID children)
        grandchildren = filter (\so -> Set.member (soParentID so) childIDs) elems
    in Set.fromList [ mid | so <- roots ++ children ++ grandchildren
                          , Just mid <- [soMeshID so] ]

-- ============================================================
-- Disk serialization
-- ============================================================

cacheDir :: FilePath
cacheDir = "cache"

cachePath :: LLUUID -> FilePath
cachePath uuid = cacheDir ++ "/avatar_attachments_" ++ uuidToString uuid ++ ".bin"

magic :: Word32
magic = 0x42474143  -- "BGAC"

cacheVersion :: Word32
cacheVersion = 1

{-# INLINE saveToDisk #-}
saveToDisk :: LLUUID -> [CachedAttachment] -> IO ()
saveToDisk uuid cas = do
  -- [SAFEFILE] safe foreign calls: a held volume holds this thread only, never a GC sync (Viewer.SafeFile).
  -- [DISKCAP] free-disk guard, peek only (one IORef read; this caller's thread is not proven
  -- off-render): while the cache is paused the save is skipped and the avatar is fetched again.
  admit <- cacheWriteAdmitPeek
  if not admit then pure () else do
    SF.createDirectoryIfMissing cacheDir
    let bs = runPut (putCache cas)
    result <- try (SF.writeLazy "AvatarCache.saveToDisk" (cachePath uuid) bs) :: IO (Either SomeException ())
    case result of
      Left err -> do
        putStrLn $ "[AvatarCache] Disk write failed: " ++ show err
        hFlush stdout
      Right _ -> pure ()

{-# INLINE loadFromDisk #-}
loadFromDisk :: LLUUID -> IO (Maybe [CachedAttachment])
loadFromDisk uuid = do
  let path = cachePath uuid
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      result <- try (BS.readFile path) :: IO (Either SomeException BS.ByteString)
      case result of
        Left err -> do
          putStrLn $ "[AvatarCache] Disk read failed: " ++ show err
          hFlush stdout
          pure Nothing
        Right bs ->
          case runGetOrFail getCache (LBS.fromStrict bs) of
            Left (_, _, err) -> do
              putStrLn $ "[AvatarCache] Cache parse failed: " ++ err
              hFlush stdout
              pure Nothing
            Right (_, _, cas) -> do
              putStrLn $ "[AvatarCache] Loaded " ++ show (length cas)
                       ++ " cached attachments from disk"
              hFlush stdout
              pure (Just cas)

-- ============================================================
-- Binary format
-- ============================================================

putUUID :: LLUUID -> Put
putUUID (LLUUID bs) = putByteString bs

getUUID :: Get LLUUID
getUUID = LLUUID <$> getByteString 16

putTE :: LLTextureEntry -> Put
putTE te = do
  putUUID (teID te)
  putFloatle (teColorR te)
  putFloatle (teColorG te)
  putFloatle (teColorB te)
  putFloatle (teColorA te)
  putFloatle (teScaleS te)
  putFloatle (teScaleT te)
  putFloatle (teOffsetS te)
  putFloatle (teOffsetT te)
  putFloatle (teRotation te)
  putWord8 (teBump te)
  putWord8 (teMediaFlags te)
  putFloatle (teGlow te)
  putUUID (teMaterialID te)

getTE :: Get LLTextureEntry
getTE = LLTextureEntry
  <$> getUUID
  <*> getFloatle
  <*> getFloatle
  <*> getFloatle
  <*> getFloatle
  <*> getFloatle
  <*> getFloatle
  <*> getFloatle
  <*> getFloatle
  <*> getFloatle
  <*> getWord8
  <*> getWord8
  <*> getFloatle
  <*> getUUID

putVP :: VolumeParams -> Put
putVP vp = do
  putWord8 (vpPathCurve vp)
  putWord8 (vpProfileCurve vp)
  putWord16le (vpPathBegin vp)
  putWord16le (vpPathEnd vp)
  putWord8 (vpPathScaleX vp)
  putWord8 (vpPathScaleY vp)
  putInt32le (fromIntegral (vpPathShearX vp))
  putInt32le (fromIntegral (vpPathShearY vp))
  putInt32le (fromIntegral (vpPathTwist vp))
  putInt32le (fromIntegral (vpPathTwistBegin vp))
  putInt32le (fromIntegral (vpPathRadiusOffset vp))
  putInt32le (fromIntegral (vpPathTaperX vp))
  putInt32le (fromIntegral (vpPathTaperY vp))
  putWord8 (vpPathRevolutions vp)
  putInt32le (fromIntegral (vpPathSkew vp))
  putWord16le (vpProfileBegin vp)
  putWord16le (vpProfileEnd vp)
  putWord16le (vpProfileHollow vp)

getVP :: Get VolumeParams
getVP = VolumeParams
  <$> getWord8                             -- pathCurve
  <*> getWord8                             -- profileCurve
  <*> getWord16le                          -- pathBegin
  <*> getWord16le                          -- pathEnd
  <*> getWord8                             -- pathScaleX
  <*> getWord8                             -- pathScaleY
  <*> (fromIntegral <$> getInt32le)        -- pathShearX
  <*> (fromIntegral <$> getInt32le)        -- pathShearY
  <*> (fromIntegral <$> getInt32le)        -- pathTwist
  <*> (fromIntegral <$> getInt32le)        -- pathTwistBegin
  <*> (fromIntegral <$> getInt32le)        -- pathRadiusOffset
  <*> (fromIntegral <$> getInt32le)        -- pathTaperX
  <*> (fromIntegral <$> getInt32le)        -- pathTaperY
  <*> getWord8                             -- pathRevolutions
  <*> (fromIntegral <$> getInt32le)        -- pathSkew
  <*> getWord16le                          -- profileBegin
  <*> getWord16le                          -- profileEnd
  <*> getWord16le                          -- profileHollow

putMaybeUUID :: Maybe LLUUID -> Put
putMaybeUUID Nothing  = putWord8 0
putMaybeUUID (Just u) = putWord8 1 >> putUUID u

getMaybeUUID :: Get (Maybe LLUUID)
getMaybeUUID = do
  tag <- getWord8
  if tag == 0 then pure Nothing else Just <$> getUUID

putFaceMap :: Map Word8 LLUUID -> Put
putFaceMap m = do
  putWord16le (fromIntegral (Map.size m))
  mapM_ (\(k, v) -> putWord8 k >> putUUID v) (Map.toAscList m)

getFaceMap :: Get (Map Word8 LLUUID)
getFaceMap = do
  n <- fromIntegral <$> getWord16le
  Map.fromList <$> sequence (replicate n ((,) <$> getWord8 <*> getUUID))

putCA :: CachedAttachment -> Put
putCA ca = do
  putUUID (caFullID ca)
  putUUID (caParentFullID ca)
  putWord8 (caPCode ca)
  putWord8 (caMaterial ca)
  putWord8 (caClickAction ca)
  putWord8 (caState ca)
  putWord32le (caUpdateFlags ca)
  putFloatle (caScaleX ca)
  putFloatle (caScaleY ca)
  putFloatle (caScaleZ ca)
  putFloatle (caPosX ca)
  putFloatle (caPosY ca)
  putFloatle (caPosZ ca)
  putFloatle (caRotX ca)
  putFloatle (caRotY ca)
  putFloatle (caRotZ ca)
  putFloatle (caRotW ca)
  putVP (caVolume ca)
  -- textureIDs
  putWord16le (fromIntegral (length (caTextureIDs ca)))
  mapM_ putUUID (caTextureIDs ca)
  -- faceData
  putWord16le (fromIntegral (length (caFaceData ca)))
  mapM_ putTE (caFaceData ca)
  -- mesh
  putMaybeUUID (caMeshID ca)
  putWord8 (if caIsSculpt ca then 1 else 0)
  putMaybeUUID (caSculptID ca)
  putWord8 (caSculptType ca)
  -- material maps
  putFaceMap (caRenderMaterials ca)
  putFaceMap (caGLTFOverrides ca)

getCA :: Get CachedAttachment
getCA = do
  fullID     <- getUUID
  parentID   <- getUUID
  pcode      <- getWord8
  mat        <- getWord8
  click      <- getWord8
  state      <- getWord8
  updFlags   <- getWord32le
  sx <- getFloatle; sy <- getFloatle; sz <- getFloatle
  px <- getFloatle; py <- getFloatle; pz <- getFloatle
  rx <- getFloatle; ry <- getFloatle; rz <- getFloatle; rw <- getFloatle
  vp <- getVP
  -- textureIDs
  nTex <- fromIntegral <$> getWord16le
  texIDs <- sequence (replicate nTex getUUID)
  -- faceData
  nFace <- fromIntegral <$> getWord16le
  faces <- sequence (replicate nFace getTE)
  -- mesh
  meshID <- getMaybeUUID
  isSculpt <- (\b -> b /= 0) <$> getWord8
  sculptID <- getMaybeUUID
  sculptType <- getWord8
  -- material maps
  rmat <- getFaceMap
  gltf <- getFaceMap
  pure $! CachedAttachment
    { caFullID          = fullID
    , caParentFullID    = parentID
    , caPCode           = pcode
    , caMaterial        = mat
    , caClickAction     = click
    , caState           = state
    , caUpdateFlags     = updFlags
    , caScaleX = sx, caScaleY = sy, caScaleZ = sz
    , caPosX = px, caPosY = py, caPosZ = pz
    , caRotX = rx, caRotY = ry, caRotZ = rz, caRotW = rw
    , caVolume          = vp
    , caTextureIDs      = texIDs
    , caFaceData        = faces
    , caMeshID          = meshID
    , caIsSculpt        = isSculpt
    , caSculptID        = sculptID
    , caSculptType      = sculptType
    , caRenderMaterials = rmat
    , caGLTFOverrides   = gltf
    }

putCache :: [CachedAttachment] -> Put
putCache cas = do
  putWord32le magic
  putWord32le cacheVersion
  putWord32le (fromIntegral (length cas))
  mapM_ putCA cas

getCache :: Get [CachedAttachment]
getCache = do
  m <- getWord32le
  if m /= magic
    then fail "bad magic"
    else do
      v <- getWord32le
      if v /= cacheVersion
        then fail $ "unsupported version: " ++ show v
        else do
          n <- fromIntegral <$> getWord32le
          sequence (replicate n getCA)
