{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
-- | FBX mesh import module.
--
--   This is a stub module providing proper types and API for FBX import
--   via ufbx FFI. The actual C FFI bindings require the ufbx library to
--   be available at link time. When the library is not present, the loader
--   returns a descriptive error.
--
--   FBX (Filmbox) format support:
--     - Binary FBX 7.x (modern Autodesk format)
--     - Mesh geometry extraction (positions, normals, UVs, indices)
--     - Material property extraction (diffuse color, texture paths)
--     - Skeleton/joint hierarchy (for future animation support)
--
--   To enable actual FBX loading, link against ufbx (https://github.com/bonsairobo/ufbx)
--   and uncomment the FFI import section below.
module Viewer.Mesh.FBXLoader
  ( -- * Loading
    loadFBX
  , parseFBX
    -- * FBX Scene types (for future expansion)
  , FBXScene(..)
  , FBXNode(..)
  , FBXMesh(..)
  , FBXMaterial(..)
  , FBXSkeleton(..)
  , FBXJoint(..)
    -- * Capability check
  , fbxAvailable
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import qualified Data.ByteString as BS
import qualified Data.Vector.Unboxed as VU
import Linear (V2(..), V3(..), V4(..))

import Viewer.Mesh.Types

-- ---------------------------------------------------------------------------
-- FBX Scene types
-- ---------------------------------------------------------------------------

-- | Parsed FBX scene graph.
data FBXScene = FBXScene
  { fbxMeshes    :: ![FBXMesh]
  , fbxMaterials :: ![FBXMaterial]
  , fbxSkeleton  :: !(Maybe FBXSkeleton)
  , fbxUpAxis    :: !FBXAxis
  } deriving (Show)

-- | FBX node in the scene hierarchy.
data FBXNode = FBXNode
  { fbnName     :: !Text
  , fbnTranslation :: !(V3 Float)
  , fbnRotation    :: !(V3 Float)   -- ^ Euler angles (degrees)
  , fbnScale       :: !(V3 Float)
  , fbnChildren    :: ![FBXNode]
  } deriving (Show)

-- | FBX mesh data.
data FBXMesh = FBXMesh
  { fbmName      :: !Text
  , fbmPositions :: !(VU.Vector Float)   -- ^ Flat xyz
  , fbmNormals   :: !(VU.Vector Float)   -- ^ Flat xyz
  , fbmTexCoords :: !(VU.Vector Float)   -- ^ Flat uv
  , fbmIndices   :: !(VU.Vector Word32)
  , fbmMaterialIndex :: !Int             -- ^ Index into scene materials
  } deriving (Show)

-- | FBX material properties.
data FBXMaterial = FBXMaterial
  { fbmtName          :: !Text
  , fbmtDiffuseColor  :: !(V4 Float)
  , fbmtDiffuseTexture :: !(Maybe Text)   -- ^ Texture file path
  , fbmtNormalTexture  :: !(Maybe Text)
  , fbmtMetallic      :: !Float
  , fbmtRoughness     :: !Float
  } deriving (Show)

-- | FBX skeleton hierarchy.
data FBXSkeleton = FBXSkeleton
  { fbsJoints :: ![FBXJoint]
  , fbsRoot   :: !Int                    -- ^ Index of root joint
  } deriving (Show)

-- | FBX joint/bone.
data FBXJoint = FBXJoint
  { fbjName       :: !Text
  , fbjParent     :: !Int               -- ^ Parent index (-1 for root)
  , fbjBindPose   :: !(V3 Float)        -- ^ Bind position
  , fbjBindRotation :: !(V3 Float)      -- ^ Bind rotation (Euler degrees)
  } deriving (Show)

-- | FBX coordinate system up axis.
data FBXAxis = FBXAxisY | FBXAxisZ
  deriving (Show, Eq)

-- ---------------------------------------------------------------------------
-- Capability check
-- ---------------------------------------------------------------------------

-- | Check whether FBX loading is available (requires ufbx C library).
--   Currently always returns False since ufbx is not linked.
{-# INLINE fbxAvailable #-}
fbxAvailable :: Bool
fbxAvailable = False

-- ---------------------------------------------------------------------------
-- Public API
-- ---------------------------------------------------------------------------

-- | Load an FBX file from disk and convert to MeshModel.
--
--   Returns an error if ufbx is not linked, or if the file cannot be parsed.
{-# INLINE loadFBX #-}
loadFBX :: FilePath -> IO (Either String MeshModel)
loadFBX path
  | not fbxAvailable =
      return $ Left $ "FBX loading not available (ufbx library not linked). "
                   ++ "File: " ++ path
  | otherwise = do
      bs <- BS.readFile path
      return $ parseFBX (T.pack path) bs

-- | Parse raw FBX binary data into a MeshModel.
--
--   Currently a stub: returns an error indicating ufbx is needed.
--   When ufbx is linked, this will call through FFI to parse the binary
--   format and extract geometry.
{-# INLINE parseFBX #-}
parseFBX :: Text -> BS.ByteString -> Either String MeshModel
parseFBX name _bs
  | not fbxAvailable =
      Left $ "FBX parsing requires ufbx C library. "
          ++ "To enable, build with ufbx and define HAVE_UFBX. "
          ++ "File: " ++ T.unpack name
  | otherwise =
      -- When ufbx is available, this would:
      --   1. Call ufbx_load_memory() via FFI
      --   2. Iterate ufbx_scene->meshes
      --   3. Extract positions, normals, UVs, indices per mesh
      --   4. Extract materials from ufbx_scene->materials
      --   5. Convert Y-up/Z-up based on scene settings
      --   6. Build MeshModel with one MeshSubmesh per material slot
      Left "FBX parser: unreachable (fbxAvailable is False)"

-- ---------------------------------------------------------------------------
-- FFI stubs (uncomment when ufbx is available)
-- ---------------------------------------------------------------------------

-- When ufbx C library is available, uncomment and link against it:
--
-- #ifdef HAVE_UFBX
-- foreign import ccall unsafe "ufbx_load_memory"
--   c_ufbx_load_memory :: Ptr Word8 -> CSize -> Ptr UfbxLoadOpts
--                       -> Ptr UfbxError -> IO (Ptr UfbxScene)
--
-- foreign import ccall unsafe "ufbx_free_scene"
--   c_ufbx_free_scene :: Ptr UfbxScene -> IO ()
--
-- -- | Load FBX via ufbx FFI.
-- loadFBXViaFFI :: BS.ByteString -> IO (Either String FBXScene)
-- loadFBXViaFFI bs = do
--   BS.useAsCStringLen bs $ \(ptr, len) -> do
--     alloca $ \errPtr -> do
--       scenePtr <- c_ufbx_load_memory (castPtr ptr) (fromIntegral len)
--                                      nullPtr errPtr
--       if scenePtr == nullPtr
--         then do
--           err <- peek errPtr
--           return $ Left (ufbxErrorToString err)
--         else do
--           scene <- extractScene scenePtr
--           c_ufbx_free_scene scenePtr
--           return $ Right scene
-- #endif

-- ---------------------------------------------------------------------------
-- Conversion helpers (for when FFI is active)
-- ---------------------------------------------------------------------------

-- | Convert an FBXScene to a MeshModel.
--   This will be used when ufbx parsing is actually available.
{-# INLINE fbxSceneToModel #-}
fbxSceneToModel :: Text -> FBXScene -> MeshModel
fbxSceneToModel name scene =
  let meshes = fbxMeshes scene
      mats   = fbxMaterials scene
      submeshes = map (fbxMeshToSubmesh mats) meshes
  in MeshModel name submeshes

-- | Convert a single FBX mesh to a MeshSubmesh.
{-# INLINE fbxMeshToSubmesh #-}
fbxMeshToSubmesh :: [FBXMaterial] -> FBXMesh -> MeshSubmesh
fbxMeshToSubmesh mats mesh =
  let tm = TriMesh
        { tmPositions = fbmPositions mesh
        , tmNormals   = fbmNormals mesh
        , tmTexCoords = fbmTexCoords mesh
        , tmIndices   = fbmIndices mesh
        }
      matIdx = fbmMaterialIndex mesh
      mat = if matIdx >= 0 && matIdx < length mats
            then fbxMaterialToMeshMat (mats !! matIdx)
            else defaultMaterial
  in MeshSubmesh tm mat

-- | Convert FBX material to MeshMaterial.
{-# INLINE fbxMaterialToMeshMat #-}
fbxMaterialToMeshMat :: FBXMaterial -> MeshMaterial
fbxMaterialToMeshMat fbm = MeshMaterial
  { mmDiffuseColor   = fbmtDiffuseColor fbm
  , mmDiffuseTexture = fbmtDiffuseTexture fbm
  , mmNormalTexture  = fbmtNormalTexture fbm
  , mmMetallicRoughnessTexture = Nothing
  , mmOcclusionTexture = Nothing
  , mmEmissiveTexture = Nothing
  , mmClearcoatTex = Nothing
  , mmClearcoatRoughnessTex = Nothing
  , mmClearcoatNormalTex = Nothing
  , mmTransmissionTex = Nothing
  , mmThicknessTex = Nothing
  , mmBaseColorTransform = Nothing
  , mmNormalTransform = Nothing
  , mmMetallicRoughnessTransform = Nothing
  , mmOcclusionTransform = Nothing
  , mmEmissiveTransform = Nothing
  , mmClearcoatXform = Nothing
  , mmClearcoatRoughnessXform = Nothing
  , mmClearcoatNormalXform = Nothing
  , mmTransmissionXform = Nothing
  , mmThicknessXform = Nothing
  , mmBaseColorSamplerCode = 0
  , mmNormalSamplerCode = 0
  , mmMetallicRoughnessSamplerCode = 0
  , mmOcclusionSamplerCode = 0
  , mmEmissiveSamplerCode = 0
  , mmClearcoatSamplerCode = 0
  , mmClearcoatRoughnessSamplerCode = 0
  , mmClearcoatNormalSamplerCode = 0
  , mmTransmissionSamplerCode = 0
  , mmThicknessSamplerCode = 0
  , mmMetallicFactor = fbmtMetallic fbm
  , mmRoughnessFactor = fbmtRoughness fbm
  , mmAlphaMode = 0
  , mmAlphaCutoff = 0.5
  , mmDoubleSided = False
  , mmUnlit = False
  , mmClearcoat = False
  , mmClearcoatFactor = 0
  , mmClearcoatRoughnessFactor = 0
  , mmClearcoatNormalScale = 1
  , mmTransmission = False
  , mmTransmissionFactor = 0
  , mmVolume = False
  , mmThicknessFactor = 0
  , mmAttenuationDistance = 1/0
  , mmAttenuationR = 1
  , mmAttenuationG = 1
  , mmAttenuationB = 1
  , mmIor = 1.5
  }
