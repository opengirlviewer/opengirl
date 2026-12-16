{-# LANGUAGE OverloadedStrings #-}
-- | Oracle dump: per-avatar mesh/face data to JSON (frame 300 diagnostic).
-- Extracted from OpenGirl.hs draw loop (Phase 0F).
module Viewer.Oracle
  ( writeOracleDump
  , dumpSceneOracle
  , writeOracleDumpV2
  ) where

-- [DEVTOOLS] The whole scene dump (Ctrl+Shift+O, LLOF v2 JSONL) exists only in the dev
-- flavor (cabal -f +dev-tools -> BG_DEV_TOOLS). The user flavor keeps the three exports
-- as no-ops; the chord itself is compiled out in Viewer.WndProc, so nothing calls them.
#ifndef BG_DEV_TOOLS
import Data.Word (Word32)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import Linear (M44)
import LLCommon.UUID (LLUUID)
import Viewer.SceneTypes (SceneObject)
import Viewer.MeshCache (MeshCache, MeshBuffersH)
import Viewer.VisualParams (AvatarDistortions)

{-# INLINE writeOracleDump #-}
writeOracleDump :: MeshCache -> Map.Map Word32 SceneObject -> LLUUID -> IO ()
writeOracleDump _ _ _ = pure ()

{-# INLINE dumpSceneOracle #-}
dumpSceneOracle :: FilePath -> Map.Map Word32 SceneObject -> Set.Set Word32 -> Set.Set Word32
                -> Map.Map LLUUID MeshBuffersH -> IO ()
dumpSceneOracle _ _ _ _ _ = pure ()

{-# INLINE writeOracleDumpV2 #-}
writeOracleDumpV2
  :: MeshCache -> Map.Map Word32 SceneObject -> LLUUID
  -> (Float, Float, Float) -> (Float, Float, Float, Float) -> Float -> String
  -> Map.Map LLUUID AvatarDistortions -> Map.Map LLUUID (V.Vector (M44 Float))
  -> IO ()
writeOracleDumpV2 _ _ _ _ _ _ _ _ _ = pure ()
#else
import Data.Word (Word8, Word32)
import Data.Bits ((.&.), shiftR)
import Data.List (intercalate)
import Control.Monad (forM, forM_)
import System.IO (hFlush, stdout)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.ByteString.Lazy as LBS
import qualified Viewer.DevRoot as DevRoot
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=))

import Linear (M44, V4(..), V3(..))

import LLCommon.UUID (LLUUID, uuidToString, isNull, isBakedSentinel, imgTransparent, nullUUID, sentinelToBakedTEIndex)
import LLPrimitive.TextureEntry (LLTextureEntry(..), teGetBumpMap, teGetShiny, teGetFullbright)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.MeshCache (MeshCache, MeshBuffersH, snapshotMeshCache, reconstructSkinInfo, mbGetIndexCount, mbGetIsRigged, mbGetSubmeshRanges, mbGetSkinInfo)
import Viewer.MeshDecode (SkinInfo(..))
import Viewer.PrimGeom (llPcodeAvatar)
import Viewer.Skeleton (defaultSkeleton, JointDef(..), skeletonBoneCount, defaultRestWorldMatrices)
import Viewer.VisualParams (AvatarDistortions(..))
import qualified Viewer.SmallFileWriter as SFW

-- | Local snapshot of the fields Oracle reads from a mesh, materialized
-- once per dump from an off-heap 'MeshBuffersH'. Keeps the oracle's pure
-- rendering helpers pure. Debug-only path, called on operator command.
data OracleMeshInfo = OracleMeshInfo
  { omIndexCount     :: !Word32
  , omIsRigged       :: !Bool
  , omSubmeshRanges  :: ![(Int, Int)]
  , omSkinInfo       :: !(Maybe SkinInfo)
  }

-- | Materialize 'OracleMeshInfo' from a 'MeshBuffersH' via targeted FFI.
readOracleMeshInfo :: MeshBuffersH -> IO OracleMeshInfo
readOracleMeshInfo h = do
  ic  <- mbGetIndexCount h
  ir  <- mbGetIsRigged h
  srs <- mbGetSubmeshRanges h
  skinP <- mbGetSkinInfo h
  mSkin <- reconstructSkinInfo skinP
  pure (OracleMeshInfo ic ir srs mSkin)

-- | Build @Map LLUUID OracleMeshInfo@ from a handle snapshot.
buildOracleMeshMap :: Map.Map LLUUID MeshBuffersH -> IO (Map.Map LLUUID OracleMeshInfo)
buildOracleMeshMap = Map.traverseWithKey (\_ h -> readOracleMeshInfo h)

-- | Write viewer_oracle.json with per-avatar mesh/face diagnostic data.
-- Called once at frame 300 for oracle validation.
{-# INLINE writeOracleDump #-}
writeOracleDump
  :: MeshCache                          -- ^ mesh cache (for snapshotting)
  -> Map.Map Word32 SceneObject         -- ^ objectsRaw (full scene)
  -> LLUUID                             -- ^ myAgentID (self UUID)
  -> IO ()
writeOracleDump meshCache objectsRaw myAgentID = do
  -- Session-32 Slot 1: Oracle path doesn't need distance-ordered promote.
  meshHandles <- snapshotMeshCache meshCache Map.empty
  meshSnap    <- buildOracleMeshMap meshHandles
  let avatars = [so | so <- Map.elems objectsRaw, soPCode so == llPcodeAvatar]
  oracleEntries <- forM avatars $ \av -> do
    let avUUID = soFullID av
        avLID = soLocalID av
        isSelf = avUUID == myAgentID
        avTexV = V.fromList (soTextureIDs av)
        bakedTex idx = uuidToString (if idx < V.length avTexV then avTexV V.! idx else nullUUID)
        bakedTextures = Aeson.object
          [ "head" .= bakedTex 8, "upper" .= bakedTex 9
          , "lower" .= bakedTex 10, "eyes" .= bakedTex 11
          , "skirt" .= bakedTex 19, "hair" .= bakedTex 20
          , "left_arm" .= bakedTex 40, "left_leg" .= bakedTex 41
          , "aux1" .= bakedTex 42, "aux2" .= bakedTex 43, "aux3" .= bakedTex 44
          ]
        -- Find all mesh attachments (direct + one level deep)
        directLIDs = Set.fromList [soLocalID o | o <- Map.elems objectsRaw, soParentID o == avLID, avLID /= 0]
        allAttachments = [o | o <- Map.elems objectsRaw
                           , avLID /= 0
                           , soParentID o == avLID || Set.member (soParentID o) directLIDs
                           , soMeshID o /= Nothing]
        resolveBaked' uuid = case sentinelToBakedTEIndex uuid of
          Just idx | idx < V.length avTexV ->
            let resolved = avTexV V.! idx
            in if isNull resolved then uuid else resolved
          _ -> uuid
    let meshEntries = flip map allAttachments $ \att ->
          let meshUUID = case soMeshID att of { Just u -> u; Nothing -> nullUUID }
              texIDs = soTextureIDs att
              texFaces = soFaceData att
              isSent = any isBakedSentinel texIDs
              mBufs = Map.lookup meshUUID meshSnap
              totalIC = maybe 0 omIndexCount mBufs
              isRig = maybe False omIsRigged mBufs
              nJoints = maybe 0 (\mb -> maybe 0 (length . siJointNames) (omSkinInfo mb)) mBufs
              fRanges = maybe [] omSubmeshRanges mBufs
              nF = max (length texIDs) (length texFaces)
              cls :: String
              cls | not isSent && nJoints >= 74 = "BODY"
                  | not isSent && nJoints == 70 = "HEAD"
                  | not isSent                  = "CLOTH"
                  | nJoints >= 26               = "RIGGED"
                  | otherwise                   = "OTHER"
              faceEntries = flip map [0 .. max 0 (nF - 1)] $ \fi ->
                let rawT = if fi < length texIDs then texIDs !! fi else nullUUID
                    resT = resolveBaked' rawT
                    te = if fi < length texFaces then Just (texFaces !! fi) else Nothing
                    a = maybe 1.0 teColorA te
                    cr = maybe 1.0 teColorR te
                    cg = maybe 1.0 teColorG te
                    cb = maybe 1.0 teColorB te
                    (sI, iC) = if fi < length fRanges then fRanges !! fi else (0, 0)
                in Aeson.object
                     [ "face" .= fi, "alpha" .= a
                     , "color_r" .= cr, "color_g" .= cg, "color_b" .= cb
                     , "tex_raw" .= uuidToString rawT
                     , "tex_resolved" .= uuidToString resT
                     , "is_null" .= isNull rawT
                     , "is_transparent" .= (rawT == imgTransparent)
                     , "start_index" .= sI, "index_count" .= iC
                     ]
          in Aeson.object
               [ "mesh_uuid" .= uuidToString meshUUID
               , "local_id" .= soLocalID att
               , "joint_count" .= nJoints
               , "classification" .= cls
               , "is_sentinel" .= isSent
               , "is_rigged" .= isRig
               , "face_count" .= nF
               , "index_count" .= totalIC
               , "faces" .= faceEntries
               ]
    pure $ Aeson.object
      [ "avatar_uuid" .= uuidToString avUUID
      , "is_self" .= isSelf
      , "baked_textures" .= bakedTextures
      , "mesh_count" .= length meshEntries
      , "meshes" .= meshEntries
      ]
  oracleRoot <- DevRoot.getDevRoot
  LBS.writeFile (oracleRoot ++ "/viewer_oracle.json") (Aeson.encode (Aeson.toJSON oracleEntries))
  putStrLn $ "[Oracle] Wrote viewer_oracle.json: " ++ show (length oracleEntries) ++ " avatars"
  hFlush stdout

-- | Dump scene Oracle JSON: all nearby objects with draw status.
{-# INLINE dumpSceneOracle #-}
dumpSceneOracle :: FilePath -> Map.Map Word32 SceneObject -> Set.Set Word32 -> Set.Set Word32
                -> Map.Map LLUUID MeshBuffersH -> IO ()
dumpSceneOracle path objects resolvedSet drawnSet meshHandles = do
  meshSnap <- buildOracleMeshMap meshHandles
  let objs = Map.elems objects
      lines' = map (\so ->
        let lid = soLocalID so
            uuid = uuidToString (soFullID so)
            mUuid = maybe "null" uuidToString (soMeshID so)
            (px, py, pz) = (soPosX so, soPosY so, soPosZ so)
            pc = soPCode so
            pid = soParentID so
            fc = length (soFaceData so)
            hasMesh = case soMeshID so of Just _ -> True; Nothing -> False
            isRig = case soMeshID so >>= \u -> Map.lookup u meshSnap of
                      Just mb -> omIsRigged mb; Nothing -> False
            idxCnt = case soMeshID so >>= \u -> Map.lookup u meshSnap of
                       Just mb -> omIndexCount mb; Nothing -> 0
            inRes = Set.member lid resolvedSet
            inDraw = Set.member lid drawnSet
        in "{\"lid\":" ++ show lid
           ++ ",\"uuid\":\"" ++ uuid ++ "\""
           ++ ",\"mesh_uuid\":\"" ++ mUuid ++ "\""
           ++ ",\"pos\":[" ++ show px ++ "," ++ show py ++ "," ++ show pz ++ "]"
           ++ ",\"pcode\":" ++ show pc
           ++ ",\"parent\":" ++ show pid
           ++ ",\"face_count\":" ++ show fc
           ++ ",\"has_mesh\":" ++ (if hasMesh then "true" else "false")
           ++ ",\"is_rigged\":" ++ (if isRig then "true" else "false")
           ++ ",\"index_count\":" ++ show idxCnt
           ++ ",\"in_resolved\":" ++ (if inRes then "true" else "false")
           ++ ",\"drew\":" ++ (if inDraw then "true" else "false")
           ++ "}"
        ) objs
  writeFile path ("[\n" ++ intercalate ",\n" lines' ++ "\n]\n")
  putStrLn $ "[ORACLE] Dumped " ++ show (length objs) ++ " objects to " ++ path
  hFlush stdout

-- ================================================================
-- Oracle V2: LLOF v2 JSONL format for cross-viewer comparison
-- ================================================================

-- | Write oracle dump in LLOF v2 JSONL format for Firestorm comparison.
-- One JSON object per line: header, then objects, then avatars.
{-# INLINE writeOracleDumpV2 #-}
writeOracleDumpV2
  :: MeshCache                          -- ^ mesh cache
  -> Map.Map Word32 SceneObject         -- ^ objectsRaw
  -> LLUUID                             -- ^ myAgentID
  -> (Float, Float, Float)              -- ^ camera position (SL coords)
  -> (Float, Float, Float, Float)       -- ^ camera rotation (x,y,z,w)
  -> Float                              -- ^ draw distance
  -> String                             -- ^ region name
  -> Map.Map LLUUID AvatarDistortions   -- ^ per-avatar visual param distortions
  -> Map.Map LLUUID (V.Vector (M44 Float)) -- ^ per-avatar world matrices (anim cache)
  -> IO ()
writeOracleDumpV2 meshCache objectsRaw myAgentID
                  (camX, camY, camZ) (camRX, camRY, camRZ, camRW)
                  drawDist regionName distMap worldMatsMap = do
  -- Beside the exe (cwd = exe dir, OpenGirl.hs:3401). The old LocalDir/oracle
  -- CREATED LocalDir on a friend's PC (FRESHPC row 3).
  -- [SMALLFILE-WRITER] 2026-11-05: the oracle/ mkdir + the (MB-class) file are written by the writer thread; this
  -- Ctrl+Shift+O dump runs on hs-render. The lines are still BUILT here (same text, locale encoding).
  now <- getCurrentTime
  let tsFile = formatTime defaultTimeLocale "%Y-%m-%dT%H-%M-%SZ" now
      tsISO  = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now
      path   = "oracle/opengirl_" ++ tsFile ++ ".jsonl"

  -- Session-32 Slot 1: Oracle path doesn't need distance-ordered promote.
  meshHandles <- snapshotMeshCache meshCache Map.empty
  meshSnap    <- buildOracleMeshMap meshHandles
  let allObjs = Map.elems objectsRaw
      avatars = [so | so <- allObjs, soPCode so == llPcodeAvatar]
      objects = [so | so <- allObjs, soPCode so /= llPcodeAvatar]

  SFW.swSaveLines path SFW.EncLocale SFW.MkDir $ \putL -> do
    -- Header record
    putL $ "{\"type\":\"header\""
      ++ ",\"format_version\":2"
      ++ ",\"viewer\":\"opengirl\""
      ++ ",\"viewer_version\":\"0.1.0\""
      ++ ",\"timestamp\":" ++ jsonStr tsISO
      ++ ",\"region\":" ++ jsonStr regionName
      ++ ",\"camera_pos\":" ++ jsonVec3 camX camY camZ
      ++ ",\"camera_rot\":" ++ jsonQuat camRX camRY camRZ camRW
      ++ ",\"draw_distance\":" ++ showF1 drawDist
      ++ ",\"object_count\":" ++ show (length objects)
      ++ ",\"avatar_count\":" ++ show (length avatars)
      ++ "}"

    -- Object records
    forM_ objects $ \so ->
      putL (oracleV2Object so meshSnap)

    -- Avatar records
    forM_ avatars $ \av ->
      putL (oracleV2Avatar av objectsRaw meshSnap myAgentID distMap worldMatsMap)

  putStrLn $ "[ORACLE-V2] Queued " ++ path ++ ": "
    ++ show (length objects) ++ " objects, "
    ++ show (length avatars) ++ " avatars"
  hFlush stdout

-- | Classify object type from pcode and mesh/sculpt data.
classifyObjType :: SceneObject -> String
classifyObjType so
  | soPCode so == llPcodeAvatar = "avatar"
  | soPCode so == 0x5F          = "grass"   -- LL_PCODE_LEGACY_GRASS
  | soPCode so == 0xFF          = "tree"    -- LL_PCODE_LEGACY_TREE
  | soPCode so == 0x6F          = "tree"    -- LL_PCODE_TREE_NEW
  | soMeshID so /= Nothing      = "mesh"
  | soIsSculpt so               = "sculpt"
  | soPCode so == 9             = "prim"    -- LL_PCODE_VOLUME
  | otherwise                   = "unknown"

-- | Render a single object as a JSONL line.
oracleV2Object :: SceneObject -> Map.Map LLUUID OracleMeshInfo -> String
oracleV2Object so meshSnap =
  let lid = soLocalID so
      uuid = soFullID so
      pid = soParentID so
      pc  = soPCode so
      oType = classifyObjType so
      mID = soMeshID so
      sID = soSculptID so
      sType = soSculptType so
      faces = soFaceData so
      texIDs = soTextureIDs so
      nF = max (length faces) (length texIDs)
      -- Render state approximation: has mesh buffers loaded
      isRendered = case mID of
        Just mid -> Map.member mid meshSnap
        Nothing  -> True  -- prims are always "rendered" if in scene
  in "{\"type\":\"object\""
     ++ ",\"local_id\":" ++ show lid
     ++ ",\"uuid\":" ++ jsonStr (uuidToString uuid)
     ++ ",\"parent_id\":" ++ show pid
     ++ ",\"pcode\":" ++ show pc
     ++ ",\"object_type\":" ++ jsonStr oType
     ++ ",\"world_pos\":" ++ jsonVec3 (soPosX so) (soPosY so) (soPosZ so)
     ++ ",\"world_rot\":" ++ jsonQuat (soRotX so) (soRotY so) (soRotZ so) (soRotW so)
     ++ ",\"scale\":" ++ jsonVec3 (soScaleX so) (soScaleY so) (soScaleZ so)
     ++ ",\"mesh_uuid\":" ++ maybe "null" (jsonStr . uuidToString) mID
     ++ ",\"sculpt_uuid\":" ++ maybe "null" (jsonStr . uuidToString) sID
     ++ ",\"sculpt_type\":" ++ (if soIsSculpt so then show sType else "null")
     ++ ",\"lod_level\":null"  -- LOD not easily queryable from Haskell side
     ++ ",\"face_count\":" ++ show nF
     ++ ",\"faces\":[" ++ intercalate "," (map (oracleV2Face texIDs faces) [0 .. max 0 (nF - 1)]) ++ "]"
     ++ ",\"is_attachment\":" ++ jsonBool (soState so /= 0)
     ++ ",\"owner_uuid\":null"
     ++ ",\"render_flags\":{\"rendered\":" ++ jsonBool isRendered
       ++ ",\"in_frustum\":true,\"alpha_sorted\":false}"
     ++ "}"

-- | Render a single face entry.
oracleV2Face :: [LLUUID] -> [LLTextureEntry] -> Int -> String
oracleV2Face texIDs faces fi =
  let texUUID = if fi < length texIDs then texIDs !! fi else nullUUID
      mte = if fi < length faces then Just (faces !! fi) else Nothing
      cr = maybe 1.0 teColorR mte
      cg = maybe 1.0 teColorG mte
      cb = maybe 1.0 teColorB mte
      ca = maybe 1.0 teColorA mte
      ss = maybe 1.0 teScaleS mte
      st = maybe 1.0 teScaleT mte
      os = maybe 0.0 teOffsetS mte
      ot = maybe 0.0 teOffsetT mte
      rot = maybe 0.0 teRotation mte
      glow = maybe 0.0 teGlow mte
      bump = maybe 0 teGetBumpMap mte
      shiny = maybe 0 teGetShiny mte
      fb = maybe False teGetFullbright mte
      matID = maybe nullUUID teMaterialID mte
  in "{\"index\":" ++ show fi
     ++ ",\"texture_uuid\":" ++ jsonStr (uuidToString texUUID)
     ++ ",\"color\":[" ++ showF4 cr ++ "," ++ showF4 cg ++ "," ++ showF4 cb ++ "," ++ showF4 ca ++ "]"
     ++ ",\"uv_scale\":[" ++ showF4 ss ++ "," ++ showF4 st ++ "]"
     ++ ",\"uv_offset\":[" ++ showF4 os ++ "," ++ showF4 ot ++ "]"
     ++ ",\"uv_rotation\":" ++ showF4 rot
     ++ ",\"fullbright\":" ++ jsonBool fb
     ++ ",\"glow\":" ++ showF4 glow
     ++ ",\"bump\":" ++ show bump
     ++ ",\"shiny\":" ++ show shiny
     ++ ",\"material_uuid\":" ++ jsonStr (uuidToString matID)
     ++ "}"

-- | Render an avatar as a JSONL line.
oracleV2Avatar :: SceneObject -> Map.Map Word32 SceneObject
               -> Map.Map LLUUID OracleMeshInfo -> LLUUID
               -> Map.Map LLUUID AvatarDistortions
               -> Map.Map LLUUID (V.Vector (M44 Float))
               -> String
oracleV2Avatar av objectsRaw meshSnap myAgentID distMap worldMatsMap =
  let avUUID = soFullID av
      avLID  = soLocalID av
      isSelf = avUUID == myAgentID
      avTexV = V.fromList (soTextureIDs av)
      bakedTex idx = uuidToString (if idx < V.length avTexV then avTexV V.! idx else nullUUID)
      -- Find mesh attachments
      directLIDs = Set.fromList [soLocalID o | o <- Map.elems objectsRaw, soParentID o == avLID, avLID /= 0]
      allAttachments = [o | o <- Map.elems objectsRaw
                         , avLID /= 0
                         , soParentID o == avLID || Set.member (soParentID o) directLIDs
                         , soMeshID o /= Nothing]
      -- Joint world matrices: animation cache → distorted rest → default rest
      worldMats = case Map.lookup avUUID worldMatsMap of
        Just mats | V.length mats >= skeletonBoneCount -> mats
        _ -> case Map.lookup avUUID distMap of
          Just d -> computeDistortedRest d
          _ -> defaultRestWorldMatrices
  in "{\"type\":\"avatar\""
     ++ ",\"uuid\":" ++ jsonStr (uuidToString avUUID)
     ++ ",\"local_id\":" ++ show avLID
     ++ ",\"display_name\":\"\""  -- name not stored in SceneObject
     ++ ",\"world_pos\":" ++ jsonVec3 (soPosX av) (soPosY av) (soPosZ av)
     ++ ",\"world_rot\":" ++ jsonQuat (soRotX av) (soRotY av) (soRotZ av) (soRotW av)
     ++ ",\"is_self\":" ++ jsonBool isSelf
     -- Baked textures
     ++ ",\"baked_textures\":{"
       ++ "\"head\":" ++ jsonStr (bakedTex 8)
       ++ ",\"upper\":" ++ jsonStr (bakedTex 9)
       ++ ",\"lower\":" ++ jsonStr (bakedTex 10)
       ++ ",\"eyes\":" ++ jsonStr (bakedTex 11)
       ++ ",\"skirt\":" ++ jsonStr (bakedTex 19)
       ++ ",\"hair\":" ++ jsonStr (bakedTex 20)
       ++ ",\"left_arm\":" ++ jsonStr (bakedTex 40)
       ++ ",\"left_leg\":" ++ jsonStr (bakedTex 41)
       ++ ",\"aux1\":" ++ jsonStr (bakedTex 42)
       ++ ",\"aux2\":" ++ jsonStr (bakedTex 43)
       ++ ",\"aux3\":" ++ jsonStr (bakedTex 44)
       ++ "}"
     -- Joint transforms (159 joints: 133 bones + 26 collision volumes)
     ++ ",\"joint_count\":" ++ show skeletonBoneCount
     ++ ",\"joints\":{" ++ intercalate ","
          [oracleV2Joint i (defaultSkeleton V.! i) (worldMats V.! i)
           | i <- [0 .. skeletonBoneCount - 1]]
        ++ "}"
     -- Attachments
     ++ ",\"attachments\":[" ++ intercalate "," (map (oracleV2Attachment meshSnap) allAttachments) ++ "]"
     ++ "}"

-- | Render attachment info for an avatar.
oracleV2Attachment :: Map.Map LLUUID OracleMeshInfo -> SceneObject -> String
oracleV2Attachment meshSnap att =
  let meshUUID = case soMeshID att of { Just u -> u; Nothing -> nullUUID }
      isMeshAtt = soMeshID att /= Nothing
      mBufs = Map.lookup meshUUID meshSnap
      nJoints = maybe 0 (\mb -> maybe 0 (length . siJointNames) (omSkinInfo mb)) mBufs
      cls | nJoints >= 74 = "BODY"
          | nJoints == 70 = "HEAD"
          | nJoints >= 26 = "RIGGED"
          | otherwise     = "OTHER"
  in "{\"point\":" ++ show (soState att)
     ++ ",\"point_name\":\"\""  -- attachment point name not in SceneObject
     ++ ",\"object_uuid\":" ++ jsonStr (uuidToString (soFullID att))
     ++ ",\"local_id\":" ++ show (soLocalID att)
     ++ ",\"is_mesh\":" ++ jsonBool isMeshAtt
     ++ ",\"mesh_uuid\":" ++ (if isMeshAtt then jsonStr (uuidToString meshUUID) else "null")
     ++ ",\"joint_count\":" ++ show nJoints
     ++ ",\"classification\":" ++ jsonStr cls
     ++ "}"

-- | Compute distorted rest-pose world matrices from visual param distortions.
-- Local copy (PaletteBuilder not in library on master).
computeDistortedRest :: AvatarDistortions -> V.Vector (M44 Float)
computeDistortedRest distortions = matrices
  where
    skel = defaultSkeleton
    distScales = adScales distortions
    distOffsets = adOffsets distortions
    jointScale i =
      let V3 x y z = distScales V.! i
      in V3 (1+x) (1+y) (1+z)
    worldPos = V.generate (V.length skel) $ \i ->
      let j = skel V.! i
          offset = distOffsets V.! i
          localPos = jdRestPos j + offset
      in if jdParent j < 0 then localPos
         else let parentSc = jointScale (jdParent j)
              in (worldPos V.! jdParent j) + (localPos * parentSc)
    matrices = V.generate (V.length skel) $ \i ->
      let V3 sx sy sz = jointScale i
          V3 px py pz = worldPos V.! i
      in V4 (V4 sx 0 0 px) (V4 0 sy 0 py) (V4 0 0 sz pz) (V4 0 0 0 1)

-- | Format a single joint's oracle data from its world matrix.
-- Extracts position (translation column), scale (diagonal), and outputs
-- the full 4x4 world matrix in column-major order for deep comparison.
oracleV2Joint :: Int -> JointDef -> M44 Float -> String
oracleV2Joint idx joint mat =
  let V4 (V4 m00 m01 m02 m03)
         (V4 m10 m11 m12 m13)
         (V4 m20 m21 m22 m23)
         (V4 m30 m31 m32 m33) = mat
  in jsonStr (jdName joint) ++ ":{\"index\":" ++ show idx
     ++ ",\"world_pos\":" ++ jsonVec3 m03 m13 m23
     ++ ",\"world_rot\":[0.000000,0.000000,0.000000,1.000000]"
     ++ ",\"scale\":" ++ jsonVec3 m00 m11 m22
     ++ ",\"world_matrix\":["
     ++ showF6 m00 ++ "," ++ showF6 m10 ++ "," ++ showF6 m20 ++ "," ++ showF6 m30 ++ ","
     ++ showF6 m01 ++ "," ++ showF6 m11 ++ "," ++ showF6 m21 ++ "," ++ showF6 m31 ++ ","
     ++ showF6 m02 ++ "," ++ showF6 m12 ++ "," ++ showF6 m22 ++ "," ++ showF6 m32 ++ ","
     ++ showF6 m03 ++ "," ++ showF6 m13 ++ "," ++ showF6 m23 ++ "," ++ showF6 m33
     ++ "]}"

-- ================================================================
-- JSON string helpers
-- ================================================================

jsonStr :: String -> String
jsonStr s = "\"" ++ concatMap escChar s ++ "\""
  where
    escChar '"'  = "\\\""
    escChar '\\' = "\\\\"
    escChar '\n' = "\\n"
    escChar '\r' = "\\r"
    escChar '\t' = "\\t"
    escChar c    = [c]

jsonVec3 :: Float -> Float -> Float -> String
jsonVec3 x y z = "[" ++ showF6 x ++ "," ++ showF6 y ++ "," ++ showF6 z ++ "]"

jsonQuat :: Float -> Float -> Float -> Float -> String
jsonQuat x y z w = "[" ++ showF6 x ++ "," ++ showF6 y ++ "," ++ showF6 z ++ "," ++ showF6 w ++ "]"

jsonBool :: Bool -> String
jsonBool True  = "true"
jsonBool False = "false"

showF1 :: Float -> String
showF1 f = let s = show (round (f * 10) :: Int)
               (i, d) = splitAt (length s - 1) s
               i' = if null i || i == "-" then i ++ "0" else i
           in i' ++ "." ++ d

showF4 :: Float -> String
showF4 f = let s = show (round (f * 10000) :: Int)
               n = length s
               neg = head s == '-'
               digits = if neg then tail s else s
               padded = replicate (max 0 (5 - length digits)) '0' ++ digits
               (i, d) = splitAt (length padded - 4) padded
           in (if neg then "-" else "") ++ i ++ "." ++ d

showF6 :: Float -> String
showF6 f = let s = show (round (f * 1000000) :: Int)
               n = length s
               neg = head s == '-'
               digits = if neg then tail s else s
               padded = replicate (max 0 (7 - length digits)) '0' ++ digits
               (i, d) = splitAt (length padded - 6) padded
           in (if neg then "-" else "") ++ i ++ "." ++ d
#endif
