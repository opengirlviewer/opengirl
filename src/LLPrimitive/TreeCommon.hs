-- | Common tree gene structure.
-- Replaces lltree_common.h.
module LLPrimitive.TreeCommon
  ( LLTreeGene(..)
  , defaultTreeGene
  , geneScaleMeters
  , geneTwistDegrees
  , geneDroopDegrees
  , geneBranchThicknessMeters
  ) where

import Data.Word (Word8)

-- | Tree gene structure (compact byte representation).
data LLTreeGene = LLTreeGene
  { tgScale           :: !Word8  -- size / 50 = meters
  , tgBranches        :: !Word8
  , tgTwist           :: !Word8  -- / 255 * 180 = degrees
  , tgDroop           :: !Word8  -- / 255 * 180 = degrees
  , tgSpecies         :: !Word8
  , tgTrunkDepth      :: !Word8
  , tgBranchThickness :: !Word8  -- / 50 = meters
  , tgMaxDepth        :: !Word8
  , tgScaleStep       :: !Word8
  } deriving (Show, Eq)

-- | Default tree gene.
defaultTreeGene :: LLTreeGene
defaultTreeGene = LLTreeGene
  { tgScale           = 50   -- 1 meter
  , tgBranches        = 3
  , tgTwist           = 0
  , tgDroop           = 0
  , tgSpecies         = 0
  , tgTrunkDepth      = 1
  , tgBranchThickness = 25   -- 0.5 meters
  , tgMaxDepth        = 3
  , tgScaleStep       = 128
  }

-- | Convert scale byte to meters.
geneScaleMeters :: LLTreeGene -> Float
geneScaleMeters g = fromIntegral (tgScale g) / 50.0

-- | Convert twist byte to degrees.
geneTwistDegrees :: LLTreeGene -> Float
geneTwistDegrees g = fromIntegral (tgTwist g) / 255.0 * 180.0

-- | Convert droop byte to degrees.
geneDroopDegrees :: LLTreeGene -> Float
geneDroopDegrees g = fromIntegral (tgDroop g) / 255.0 * 180.0

-- | Convert branch thickness byte to meters.
geneBranchThicknessMeters :: LLTreeGene -> Float
geneBranchThicknessMeters g = fromIntegral (tgBranchThickness g) / 50.0
