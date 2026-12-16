{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}
-- | SL-format hull serialization to LLSD.
--
--   Matches the format produced by llmodel.cpp Decomposition::asLLSD().
--   Physics mesh upload payload:
--     - "HullList": binary, one byte per hull = vertex count
--     - "Positions": binary, U16[3] quantized positions for all hull vertices
--     - "BoundingVerts": binary, U16[3] quantized bbox min/max
--
--   Quantization: each component mapped to [0, 65535] within the bounding box.
module Viewer.Mesh.HullSerialize
  ( hullsToLLSD
  , quantizePosition
  , dequantizePosition
  ) where

import Data.Word (Word8, Word16)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import Linear (V3(..))

import LLCommon.LLSD
import Viewer.Mesh.Types

-- | Serialize a PhysicsShape into LLSD format for mesh upload.
--   Returns an LLSD map with HullList, Positions, and BoundingVerts keys.
hullsToLLSD :: PhysicsShape -> LLSD
hullsToLLSD shape =
  let hulls = psHulls shape
      bbox  = psBBox shape
      bMin  = bbMin bbox
      bMax  = bbMax bbox

      -- HullList: one byte per hull = number of vertices in that hull
      hullList = BS.pack $ map (fromIntegral . min 255 . hullVertexCount) hulls

      -- Positions: all hull vertices, U16[3] quantized
      allVerts = concatMap chVertices hulls
      posBytes = BL.toStrict $ BB.toLazyByteString $
        mconcat [ encodeQuantizedV3 bMin bMax v | v <- allVerts ]

      -- BoundingVerts: min and max of bounding box, quantized to [0, 65535]
      -- (trivially 0,0,0 and 65535,65535,65535 but the format requires them)

  in LLSDMap $ Map.fromList
       [ ("HullList",  LLSDBinary hullList)
       , ("Positions", LLSDBinary posBytes)
       , ("Min",       llsdV3 bMin)
       , ("Max",       llsdV3 bMax)
       ]

-- | Quantize a V3 Float position to U16[3] within the given bounding box.
--   Returns 6 bytes (little-endian U16 × 3).
quantizePosition :: V3 Float -> V3 Float -> V3 Float -> (Word16, Word16, Word16)
quantizePosition (V3 mnx mny mnz) (V3 mxx mxy mxz) (V3 px py pz) =
  let qx = quantize1 mnx mxx px
      qy = quantize1 mny mxy py
      qz = quantize1 mnz mxz pz
  in (qx, qy, qz)

-- | Quantize one component to U16.
quantize1 :: Float -> Float -> Float -> Word16
quantize1 mn mx val
  | range < 1e-10 = 0
  | otherwise = round $ max 0 $ min 65535 $ ((val - mn) / range) * 65535
  where range = mx - mn

-- | Dequantize U16 back to float.
dequantizePosition :: V3 Float -> V3 Float -> (Word16, Word16, Word16) -> V3 Float
dequantizePosition (V3 mnx mny mnz) (V3 mxx mxy mxz) (qx, qy, qz) =
  V3 (dequant1 mnx mxx qx) (dequant1 mny mxy qy) (dequant1 mnz mxz qz)

dequant1 :: Float -> Float -> Word16 -> Float
dequant1 mn mx q = mn + (fromIntegral q / 65535.0) * (mx - mn)

-- | Encode a quantized V3 as 6 bytes (little-endian U16 × 3).
encodeQuantizedV3 :: V3 Float -> V3 Float -> V3 Float -> BB.Builder
encodeQuantizedV3 bMin bMax v =
  let (qx, qy, qz) = quantizePosition bMin bMax v
  in BB.word16LE qx <> BB.word16LE qy <> BB.word16LE qz

-- | Convert V3 Float to LLSD array of 3 reals.
llsdV3 :: V3 Float -> LLSD
llsdV3 (V3 x y z) = LLSDArray $ V.fromList
  [ LLSDReal (realToFrac x)
  , LLSDReal (realToFrac y)
  , LLSDReal (realToFrac z)
  ]
