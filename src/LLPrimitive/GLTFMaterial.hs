-- | PBR/GLTF material parameters.
-- Replaces llgltfmaterial.h.
module LLPrimitive.GLTFMaterial
  ( LLGLTFMaterial(..)
  , defaultGLTFMaterial
  , TextureTransform(..)
  , defaultTextureTransform
  , AlphaMode(..)
  , TextureInfo(..)
  , pattern MAX_ASSET_LENGTH
  , pattern GLTF_TEXTURE_INFO_COUNT
  ) where

import Data.Word (Word32)
import LLCommon.UUID (LLUUID, nullUUID)

-- | Alpha mode for GLTF materials.
data AlphaMode
  = ALPHA_MODE_OPAQUE
  | ALPHA_MODE_BLEND
  | ALPHA_MODE_MASK
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Texture info slots.
data TextureInfo
  = GLTF_TEXTURE_INFO_BASE_COLOR
  | GLTF_TEXTURE_INFO_NORMAL
  | GLTF_TEXTURE_INFO_METALLIC_ROUGHNESS  -- also occlusion
  | GLTF_TEXTURE_INFO_EMISSIVE
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern MAX_ASSET_LENGTH :: Word32
pattern MAX_ASSET_LENGTH = 2048

pattern GLTF_TEXTURE_INFO_COUNT :: Word32
pattern GLTF_TEXTURE_INFO_COUNT = 4

-- | Texture transform parameters.
data TextureTransform = TextureTransform
  { ttOffsetX  :: !Float
  , ttOffsetY  :: !Float
  , ttScaleX   :: !Float
  , ttScaleY   :: !Float
  , ttRotation :: !Float
  } deriving (Show, Eq)

-- | Default texture transform (identity).
defaultTextureTransform :: TextureTransform
defaultTextureTransform = TextureTransform
  { ttOffsetX  = 0.0
  , ttOffsetY  = 0.0
  , ttScaleX   = 1.0
  , ttScaleY   = 1.0
  , ttRotation = 0.0
  }

-- | GLTF PBR material.
data LLGLTFMaterial = LLGLTFMaterial
  { gltfBaseColorId      :: !LLUUID
  , gltfNormalId         :: !LLUUID
  , gltfMetallicRoughnessId :: !LLUUID
  , gltfEmissiveId       :: !LLUUID
  , gltfBaseColorTransform :: !TextureTransform
  , gltfNormalTransform  :: !TextureTransform
  , gltfMetallicRoughnessTransform :: !TextureTransform
  , gltfEmissiveTransform :: !TextureTransform
  , gltfBaseColorR       :: !Float
  , gltfBaseColorG       :: !Float
  , gltfBaseColorB       :: !Float
  , gltfBaseColorA       :: !Float
  , gltfEmissiveR        :: !Float
  , gltfEmissiveG        :: !Float
  , gltfEmissiveB        :: !Float
  , gltfMetallicFactor   :: !Float
  , gltfRoughnessFactor  :: !Float
  , gltfAlphaCutoff      :: !Float
  , gltfAlphaMode        :: !AlphaMode
  , gltfDoubleSided      :: !Bool
  } deriving (Show, Eq)

-- | Default GLTF material (opaque white, full metallic, medium roughness).
defaultGLTFMaterial :: LLGLTFMaterial
defaultGLTFMaterial = LLGLTFMaterial
  { gltfBaseColorId      = nullUUID
  , gltfNormalId         = nullUUID
  , gltfMetallicRoughnessId = nullUUID
  , gltfEmissiveId       = nullUUID
  , gltfBaseColorTransform = defaultTextureTransform
  , gltfNormalTransform  = defaultTextureTransform
  , gltfMetallicRoughnessTransform = defaultTextureTransform
  , gltfEmissiveTransform = defaultTextureTransform
  , gltfBaseColorR       = 1.0
  , gltfBaseColorG       = 1.0
  , gltfBaseColorB       = 1.0
  , gltfBaseColorA       = 1.0
  , gltfEmissiveR        = 0.0
  , gltfEmissiveG        = 0.0
  , gltfEmissiveB        = 0.0
  , gltfMetallicFactor   = 1.0
  , gltfRoughnessFactor  = 1.0
  , gltfAlphaCutoff      = 0.5
  , gltfAlphaMode        = ALPHA_MODE_OPAQUE
  , gltfDoubleSided      = False
  }
