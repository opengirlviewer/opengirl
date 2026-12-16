{-# LANGUAGE ForeignFunctionInterface #-}
-- | C FFI exports for llappearance — wearable types, texture indices, mesh indices.
module LLAppearance.FFI where

import Foreign.C.Types
import Foreign.C.String
import Data.Int (Int32)

import LLAppearance.AppearanceDefines
import LLAppearance.WearableType
import LLAppearance.TexLayer

-- ============================================================
-- Texture Index
-- ============================================================

-- | Get number of texture indices (45).
foreign export ccall llapp_tex_num_indices :: IO Int32
llapp_tex_num_indices :: IO Int32
llapp_tex_num_indices = pure TEX_NUM_INDICES

-- | Get texture index enum value from int.
-- Returns the name string. Caller must free.
foreign export ccall llapp_tex_index_name :: CInt -> IO CString
llapp_tex_index_name :: CInt -> IO CString
llapp_tex_index_name idx
  | idx >= 0 && idx < fromIntegral TEX_NUM_INDICES =
      newCString (show (toEnum (fromIntegral idx) :: ETextureIndex))
  | otherwise = newCString "INVALID"

-- ============================================================
-- Baked Texture Index
-- ============================================================

-- | Get number of baked texture indices (11).
foreign export ccall llapp_baked_num_indices :: IO Int32
llapp_baked_num_indices :: IO Int32
llapp_baked_num_indices = pure BAKED_NUM_INDICES

-- ============================================================
-- Mesh Index
-- ============================================================

-- | Get number of mesh indices (8).
foreign export ccall llapp_mesh_num_indices :: IO Int32
llapp_mesh_num_indices :: IO Int32
llapp_mesh_num_indices = pure MESH_ID_NUM_INDICES

-- ============================================================
-- Wearable Type
-- ============================================================

-- | Get wearable type count (17).
foreign export ccall llapp_wearable_count :: IO Int32
llapp_wearable_count :: IO Int32
llapp_wearable_count = pure WT_COUNT

-- | Get wearable type name from enum value. Caller must free.
foreign export ccall llapp_wearable_name :: CInt -> IO CString
llapp_wearable_name :: CInt -> IO CString
llapp_wearable_name idx
  | idx >= 0 && idx < fromIntegral WT_COUNT =
      newCString (show (toEnum (fromIntegral idx) :: EWearableType))
  | otherwise = newCString "INVALID"

-- | Get max clothing layers (60).
foreign export ccall llapp_max_clothing_layers :: IO Int32
llapp_max_clothing_layers :: IO Int32
llapp_max_clothing_layers = pure (fromIntegral MAX_CLOTHING_LAYERS)

-- ============================================================
-- Tex Layer constants
-- ============================================================

-- | Get max color values (20).
foreign export ccall llapp_max_color_values :: IO CInt
llapp_max_color_values :: IO CInt
llapp_max_color_values = pure (fromIntegral MAX_COLOR_VALUES)

-- | Get avatar hover parameter ID (11001).
foreign export ccall llapp_avatar_hover :: IO Int32
llapp_avatar_hover :: IO Int32
llapp_avatar_hover = pure AVATAR_HOVER
