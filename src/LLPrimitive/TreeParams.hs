-- | Procedural tree parameters.
-- Replaces lltreeparams.h.
module LLPrimitive.TreeParams
  ( EShapeRatio(..)
  , LLTreeParams(..)
  , defaultTreeParams
  , pattern TREE_BLOCK_SIZE
  , pattern MAX_NUM_LEVELS
  ) where

import Data.Word (Word8, Word32)

-- | Tree shape ratio types.
data EShapeRatio
  = SR_CONICAL
  | SR_SPHERICAL
  | SR_HEMISPHERICAL
  | SR_CYLINDRICAL
  | SR_TAPERED_CYLINDRICAL
  | SR_FLAME
  | SR_INVERSE_CONICAL
  | SR_TEND_FLAME
  | SR_ENVELOPE
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern TREE_BLOCK_SIZE :: Word32
pattern TREE_BLOCK_SIZE = 16

pattern MAX_NUM_LEVELS :: Word32
pattern MAX_NUM_LEVELS = 4

-- | Full tree parameters.
data LLTreeParams = LLTreeParams
  { tpShape      :: !EShapeRatio
  , tpLevels     :: !Word8
  , tpBaseSize   :: !Float
  , tpScale      :: !Float
  , tpScaleV     :: !Float
  , tpScale0     :: !Float
  , tpScaleV0    :: !Float
  , tpLobes      :: !Word8
  , tpLobeDepth  :: !Float
  , tpFlare      :: !Float
  , tpFlarePercentage :: !Float
  , tpFlareRes   :: !Word8
  , tpLeaves     :: !Word8
  , tpLeafScaleX :: !Float
  , tpLeafScaleY :: !Float
  , tpLeafQuality :: !Float
  , tpRatio      :: !Float
  , tpRatioPower :: !Float
  } deriving (Show, Eq)

-- | Default tree parameters.
defaultTreeParams :: LLTreeParams
defaultTreeParams = LLTreeParams
  { tpShape      = SR_CONICAL
  , tpLevels     = 3
  , tpBaseSize   = 0.2
  , tpScale      = 10.0
  , tpScaleV     = 0.0
  , tpScale0     = 1.0
  , tpScaleV0    = 0.0
  , tpLobes      = 0
  , tpLobeDepth  = 0.0
  , tpFlare      = 0.0
  , tpFlarePercentage = 0.0
  , tpFlareRes   = 4
  , tpLeaves     = 10
  , tpLeafScaleX = 1.0
  , tpLeafScaleY = 1.0
  , tpLeafQuality = 1.0
  , tpRatio      = 0.5
  , tpRatioPower = 1.0
  }
