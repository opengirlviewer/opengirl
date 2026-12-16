{-# LANGUAGE StrictData #-}
module Viewer.Mesh.Types
  ( -- * Triangle Mesh
    TriMesh(..)
  , meshTriangleCount
  , meshVertexCount
  , emptyTriMesh
    -- * Convex Hull
  , ConvexHull(..)
  , hullVertexCount
    -- * Physics Shape
  , PhysicsShape(..)
    -- * Mesh Model (format-agnostic)
  , MeshModel(..)
  , MeshSubmesh(..)
  , MeshMaterial(..)
  , MeshTextureTransform
  , defaultMaterial
    -- * LOD Set
  , LODLevel(..)
  , MeshLODSet(..)
    -- * Upload limits
  , maxHullCount
  , maxHullVertices
  , maxQuantSteps
    -- * Bounding box
  , BBox(..)
  , bboxFromPoints
  , bboxSize
  , bboxCenter
  ) where

import Data.Text (Text)
import Data.Word (Word32)
import Linear (V2(..), V3(..), V4(..))
import qualified Data.Vector.Unboxed as VU

-- | Triangle mesh: vertex positions + optional normals/UVs + triangle indices.
--   Indices index into the vertex arrays in triples (i0,i1,i2 = one triangle).
data TriMesh = TriMesh
  { tmPositions :: !(VU.Vector Float)   -- ^ Flat xyz, length = 3 * vertexCount
  , tmNormals   :: !(VU.Vector Float)   -- ^ Flat xyz, length = 3 * vertexCount (or empty)
  , tmTexCoords :: !(VU.Vector Float)   -- ^ Flat uv,  length = 2 * vertexCount (or empty)
  , tmIndices   :: !(VU.Vector Word32)  -- ^ Triangle indices, length = 3 * triangleCount
  } deriving (Show)

meshVertexCount :: TriMesh -> Int
meshVertexCount tm = VU.length (tmPositions tm) `div` 3

meshTriangleCount :: TriMesh -> Int
meshTriangleCount tm = VU.length (tmIndices tm) `div` 3

emptyTriMesh :: TriMesh
emptyTriMesh = TriMesh VU.empty VU.empty VU.empty VU.empty

-- | Axis-aligned bounding box.
data BBox = BBox
  { bbMin :: !(V3 Float)
  , bbMax :: !(V3 Float)
  } deriving (Show, Eq)

bboxFromPoints :: [V3 Float] -> Maybe BBox
bboxFromPoints [] = Nothing
bboxFromPoints (p:ps) = Just $ foldl expand (BBox p p) ps
  where
    expand (BBox (V3 mnx mny mnz) (V3 mxx mxy mxz)) (V3 x y z) =
      BBox (V3 (min mnx x) (min mny y) (min mnz z))
           (V3 (max mxx x) (max mxy y) (max mxz z))

bboxSize :: BBox -> V3 Float
bboxSize (BBox mn mx) = mx - mn

bboxCenter :: BBox -> V3 Float
bboxCenter (BBox mn mx) = (mn + mx) * 0.5

-- | Convex hull: ordered list of vertices on the hull boundary.
data ConvexHull = ConvexHull
  { chVertices :: ![V3 Float]
  } deriving (Show, Eq)

hullVertexCount :: ConvexHull -> Int
hullVertexCount = length . chVertices

-- | Physics shape for SL upload: a set of convex hulls with bounding box.
data PhysicsShape = PhysicsShape
  { psHulls :: ![ConvexHull]
  , psBBox  :: !BBox
  } deriving (Show)

-- | Raw glTF texture transform order: offsetS, offsetT, rotation, scaleS,
-- scaleT. The local mesh route retains source convention and defers renderer
-- conversion rather than silently baking or reordering it.
type MeshTextureTransform = (Float, Float, Float, Float, Float)

-- | Material for a submesh.
data MeshMaterial = MeshMaterial
  { mmDiffuseColor       :: !(V4 Float)       -- ^ RGBA
  , mmDiffuseTexture     :: !(Maybe Text)      -- ^ File path or URI
  , mmNormalTexture      :: !(Maybe Text)
  , mmMetallicRoughnessTexture :: !(Maybe Text)
  , mmOcclusionTexture   :: !(Maybe Text)
  , mmEmissiveTexture    :: !(Maybe Text)
  , mmClearcoatTex       :: !(Maybe Text)
  , mmClearcoatRoughnessTex :: !(Maybe Text)
  , mmClearcoatNormalTex :: !(Maybe Text)
  , mmTransmissionTex    :: !(Maybe Text)
  , mmThicknessTex       :: !(Maybe Text)
  , mmBaseColorTransform :: !(Maybe MeshTextureTransform)
  , mmNormalTransform    :: !(Maybe MeshTextureTransform)
  , mmMetallicRoughnessTransform :: !(Maybe MeshTextureTransform)
  , mmOcclusionTransform :: !(Maybe MeshTextureTransform)
  , mmEmissiveTransform  :: !(Maybe MeshTextureTransform)
  , mmClearcoatXform     :: !(Maybe MeshTextureTransform)
  , mmClearcoatRoughnessXform :: !(Maybe MeshTextureTransform)
  , mmClearcoatNormalXform :: !(Maybe MeshTextureTransform)
  , mmTransmissionXform  :: !(Maybe MeshTextureTransform)
  , mmThicknessXform     :: !(Maybe MeshTextureTransform)
  , mmBaseColorSamplerCode :: !Int
  , mmNormalSamplerCode    :: !Int
  , mmMetallicRoughnessSamplerCode :: !Int
  , mmOcclusionSamplerCode :: !Int
  , mmEmissiveSamplerCode  :: !Int
  , mmClearcoatSamplerCode :: !Int
  , mmClearcoatRoughnessSamplerCode :: !Int
  , mmClearcoatNormalSamplerCode :: !Int
  , mmTransmissionSamplerCode :: !Int
  , mmThicknessSamplerCode :: !Int
  , mmMetallicFactor     :: !Float
  , mmRoughnessFactor    :: !Float
  , mmAlphaMode          :: !Int            -- ^ 0=OPAQUE, 1=BLEND, 2=MASK
  , mmAlphaCutoff        :: !Float
  , mmDoubleSided        :: !Bool
  , mmUnlit             :: !Bool
  , mmClearcoat         :: !Bool
  , mmClearcoatFactor   :: !Float
  , mmClearcoatRoughnessFactor :: !Float
  , mmClearcoatNormalScale :: !Float
  , mmTransmission       :: !Bool
  , mmTransmissionFactor :: !Float
  , mmVolume             :: !Bool
  , mmThicknessFactor    :: !Float
  , mmAttenuationDistance :: !Float
  , mmAttenuationR       :: !Float
  , mmAttenuationG       :: !Float
  , mmAttenuationB       :: !Float
  , mmIor                :: !Float
  } deriving (Show)

defaultMaterial :: MeshMaterial
defaultMaterial = MeshMaterial
  { mmDiffuseColor   = V4 1 1 1 1
  , mmDiffuseTexture = Nothing
  , mmNormalTexture  = Nothing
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
  , mmMetallicFactor = 0
  , mmRoughnessFactor = 1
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

-- | One submesh within a model (one material slot).
data MeshSubmesh = MeshSubmesh
  { mssMesh     :: !TriMesh
  , mssMaterial :: !MeshMaterial
  } deriving (Show)

-- | Format-agnostic mesh model. Output of any loader.
data MeshModel = MeshModel
  { mmName      :: !Text
  , mmSubmeshes :: ![MeshSubmesh]
  } deriving (Show)

-- | LOD levels matching SL upload.
data LODLevel = LODHigh | LODMedium | LODLow | LODLowest | LODPhysics
  deriving (Show, Eq, Ord, Enum)

-- | Complete LOD set for upload. High is mandatory, rest optional.
data MeshLODSet = MeshLODSet
  { mlsHigh    :: !MeshModel
  , mlsMedium  :: !(Maybe MeshModel)
  , mlsLow     :: !(Maybe MeshModel)
  , mlsLowest  :: !(Maybe MeshModel)
  , mlsPhysics :: !(Maybe MeshModel)
  } deriving (Show)

-- | SL asset format limits.
maxHullCount :: Int
maxHullCount = 256

maxHullVertices :: Int
maxHullVertices = 256

-- | U16 quantization: 65535 steps across bounding box.
maxQuantSteps :: Int
maxQuantSteps = 65535
