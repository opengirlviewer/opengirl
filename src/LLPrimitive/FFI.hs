{-# LANGUAGE ForeignFunctionInterface #-}
-- | C FFI exports for llprimitive — texture entry, material, and prim operations.
module LLPrimitive.FFI where

import Foreign.C.Types
import Data.Word (Word8, Word32)

import Data.Bits ((.&.), shiftR)
import LLPrimitive.MaterialTable
import LLPrimitive.Primitive
import LLPrimitive.PrimLinkInfo
import LLPrimitive.VolumeMessage

-- ============================================================
-- Texture Entry bit extraction (raw packed byte, matching C++)
-- ============================================================

-- | Extract bump map from packed byte (bits 0-4).
foreign export ccall llte_get_bump :: Word8 -> IO Word8
llte_get_bump :: Word8 -> IO Word8
llte_get_bump packed = pure (packed .&. 0x1F)

-- | Extract shiny from packed byte (bits 6-7).
foreign export ccall llte_get_shiny :: Word8 -> IO Word8
llte_get_shiny :: Word8 -> IO Word8
llte_get_shiny packed = pure ((packed `shiftR` 6) .&. 0x03)

-- | Extract fullbright from packed byte (bit 5).
foreign export ccall llte_get_fullbright :: Word8 -> IO CInt
llte_get_fullbright :: Word8 -> IO CInt
llte_get_fullbright packed = pure (if (packed `shiftR` 5) .&. 0x01 /= 0 then 1 else 0)

-- | Extract texgen from packed byte (bits 1-2 of media byte).
foreign export ccall llte_get_texgen :: Word8 -> IO Word8
llte_get_texgen :: Word8 -> IO Word8
llte_get_texgen packed = pure ((packed `shiftR` 1) .&. 0x03)

-- | Extract media flags from packed byte (bit 0 of media byte).
foreign export ccall llte_get_media_flags :: Word8 -> IO CInt
llte_get_media_flags :: Word8 -> IO CInt
llte_get_media_flags packed = pure (if packed .&. 0x01 /= 0 then 1 else 0)

-- ============================================================
-- Material operations
-- ============================================================

-- | Get friction for a material code.
foreign export ccall llmat_get_friction :: Word8 -> IO CFloat
llmat_get_friction :: Word8 -> IO CFloat
llmat_get_friction code = pure (realToFrac (getMaterialFriction code))

-- | Get restitution for a material code.
foreign export ccall llmat_get_restitution :: Word8 -> IO CFloat
llmat_get_restitution :: Word8 -> IO CFloat
llmat_get_restitution code = pure (realToFrac (getMaterialRestitution code))

-- | Get density for a material code.
foreign export ccall llmat_get_density :: Word8 -> IO CFloat
llmat_get_density :: Word8 -> IO CFloat
llmat_get_density code = pure (realToFrac (getMaterialDensity code))

-- ============================================================
-- Prim link check
-- ============================================================

-- | Check if two objects can be linked based on distance and sizes.
-- Returns 1/0.
foreign export ccall llprim_can_link :: CFloat -> CFloat -> CFloat -> IO CInt
llprim_can_link :: CFloat -> CFloat -> CFloat -> IO CInt
llprim_can_link dist size1 size2 = do
  let r = canLink (realToFrac dist) (realToFrac size1) (realToFrac size2)
  pure (if r then 1 else 0)

-- ============================================================
-- Volume message constraints
-- ============================================================

-- | Constrain profile parameter to [0,1].
foreign export ccall llvol_constrain_profile :: CFloat -> IO CFloat
llvol_constrain_profile :: CFloat -> IO CFloat
llvol_constrain_profile p = pure (realToFrac (constrainProfileParam (realToFrac p)))

-- | Constrain path parameter to [-1,1].
foreign export ccall llvol_constrain_path :: CFloat -> IO CFloat
llvol_constrain_path :: CFloat -> IO CFloat
llvol_constrain_path p = pure (realToFrac (constrainPathParam (realToFrac p)))

-- ============================================================
-- Object flag queries
-- ============================================================

-- | Check if a flag is set in object flags.
foreign export ccall llobj_has_flag :: Word32 -> Word32 -> IO CInt
llobj_has_flag :: Word32 -> Word32 -> IO CInt
llobj_has_flag flags flag = pure (if (flags .&. flag) /= 0 then 1 else 0)

-- ============================================================
-- Constants export
-- ============================================================

-- | Get MAX_TES value (45).
foreign export ccall llprim_max_tes :: IO CInt
llprim_max_tes :: IO CInt
llprim_max_tes = pure (fromIntegral MAX_TES)

-- | Get MAX_PRIMS_PER_OBJECT (256).
foreign export ccall llprim_max_prims :: IO CInt
llprim_max_prims :: IO CInt
llprim_max_prims = pure (fromIntegral MAX_PRIMS_PER_OBJECT)
