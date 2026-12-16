-- | Material properties (normal/specular maps, alpha mode).
-- Replaces llmaterial.h.
module LLPrimitive.Material
  ( LLMaterial(..)
  , defaultMaterial
  , EDiffuseAlphaMode(..)
  , matIsEmpty
  , pattern DEFAULT_SPECULAR_LIGHT_EXPONENT
  , pattern DEFAULT_ENV_INTENSITY
  ) where

import Data.Word (Word8)
import LLCommon.UUID (LLUUID, nullUUID, isNull)

-- | Diffuse alpha mode.
data EDiffuseAlphaMode
  = DIFFUSE_ALPHA_MODE_NONE
  | DIFFUSE_ALPHA_MODE_BLEND
  | DIFFUSE_ALPHA_MODE_MASK
  | DIFFUSE_ALPHA_MODE_EMISSIVE
  | DIFFUSE_ALPHA_MODE_DEFAULT
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Default specular light exponent: floor(0.2 * 255) = 51
pattern DEFAULT_SPECULAR_LIGHT_EXPONENT :: Word8
pattern DEFAULT_SPECULAR_LIGHT_EXPONENT = 51

-- | Default environment intensity.
pattern DEFAULT_ENV_INTENSITY :: Word8
pattern DEFAULT_ENV_INTENSITY = 0

-- | Material definition with normal and specular map parameters.
data LLMaterial = LLMaterial
  { matNormalID          :: !LLUUID
  , matNormalOffsetX     :: !Float
  , matNormalOffsetY     :: !Float
  , matNormalRepeatX     :: !Float
  , matNormalRepeatY     :: !Float
  , matNormalRotation    :: !Float
  , matSpecularID        :: !LLUUID
  , matSpecularOffsetX   :: !Float
  , matSpecularOffsetY   :: !Float
  , matSpecularRepeatX   :: !Float
  , matSpecularRepeatY   :: !Float
  , matSpecularRotation  :: !Float
  , matSpecularColorR    :: !Word8
  , matSpecularColorG    :: !Word8
  , matSpecularColorB    :: !Word8
  , matSpecularColorA    :: !Word8
  , matSpecularExponent  :: !Word8
  , matEnvIntensity      :: !Word8
  , matDiffuseAlphaMode  :: !Word8
  , matAlphaMaskCutoff   :: !Word8
  } deriving (Show, Eq)

-- | Default material.
defaultMaterial :: LLMaterial
defaultMaterial = LLMaterial
  { matNormalID          = nullUUID
  , matNormalOffsetX     = 0.0
  , matNormalOffsetY     = 0.0
  , matNormalRepeatX     = 1.0
  , matNormalRepeatY     = 1.0
  , matNormalRotation    = 0.0
  , matSpecularID        = nullUUID
  , matSpecularOffsetX   = 0.0
  , matSpecularOffsetY   = 0.0
  , matSpecularRepeatX   = 1.0
  , matSpecularRepeatY   = 1.0
  , matSpecularRotation  = 0.0
  , matSpecularColorR    = 255
  , matSpecularColorG    = 255
  , matSpecularColorB    = 255
  , matSpecularColorA    = 255
  , matSpecularExponent  = DEFAULT_SPECULAR_LIGHT_EXPONENT
  , matEnvIntensity      = DEFAULT_ENV_INTENSITY
  , matDiffuseAlphaMode  = 0  -- NONE
  , matAlphaMaskCutoff   = 0
  }

-- | Check if material is empty (both texture IDs are null).
matIsEmpty :: LLMaterial -> Bool
matIsEmpty m = isNull (matNormalID m) && isNull (matSpecularID m)
