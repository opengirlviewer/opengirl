-- | Material identifier (16-byte hash).
-- Replaces llmaterialid.h.
module LLPrimitive.MaterialId
  ( LLMaterialID(..)
  , nullMaterialID
  , materialIDIsNull
  , pattern MATERIAL_ID_SIZE
  ) where

import Data.Word (Word8, Word32)
import qualified Data.ByteString as BS

-- | Material ID is a 16-byte identifier.
pattern MATERIAL_ID_SIZE :: Word32
pattern MATERIAL_ID_SIZE = 16

-- | Material identifier.
newtype LLMaterialID = LLMaterialID { materialIDBytes :: BS.ByteString }
  deriving (Eq, Ord)

instance Show LLMaterialID where
  show (LLMaterialID bs) = "MaterialID<" ++ show (BS.length bs) ++ ">"

-- | Null material ID (all zeros).
nullMaterialID :: LLMaterialID
nullMaterialID = LLMaterialID (BS.replicate 16 0)

-- | Check if material ID is null.
materialIDIsNull :: LLMaterialID -> Bool
materialIDIsNull (LLMaterialID bs) = BS.all (== 0) bs
