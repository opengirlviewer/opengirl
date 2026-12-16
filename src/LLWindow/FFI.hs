{-# LANGUAGE ForeignFunctionInterface #-}
-- | C FFI exports for llwindow — cursor types, keyboard masks, window constants.
module LLWindow.FFI where

import Foreign.C.Types
import Foreign.C.String
import Data.Word (Word32)
import Data.Int (Int32)

import LLWindow.Window
import LLWindow.Cursor
import LLWindow.KeyboardTypes

-- ============================================================
-- Cursor Type
-- ============================================================

-- | Get cursor type count (44).
foreign export ccall llwin_cursor_count :: IO CInt
llwin_cursor_count :: IO CInt
llwin_cursor_count = pure (fromIntegral UI_CURSOR_COUNT)

-- | Get cursor type name from enum value. Caller must free.
foreign export ccall llwin_cursor_name :: CInt -> IO CString
llwin_cursor_name :: CInt -> IO CString
llwin_cursor_name idx
  | idx >= 0 && idx < fromIntegral UI_CURSOR_COUNT =
      newCString (show (toEnum (fromIntegral idx) :: ECursorType))
  | otherwise = newCString "INVALID"

-- ============================================================
-- Keyboard Masks
-- ============================================================

-- | Get MASK_NONE value.
foreign export ccall llwin_mask_none :: IO Word32
llwin_mask_none :: IO Word32
llwin_mask_none = pure MASK_NONE

-- | Get MASK_CONTROL value.
foreign export ccall llwin_mask_control :: IO Word32
llwin_mask_control :: IO Word32
llwin_mask_control = pure MASK_CONTROL

-- | Get MASK_ALT value.
foreign export ccall llwin_mask_alt :: IO Word32
llwin_mask_alt :: IO Word32
llwin_mask_alt = pure MASK_ALT

-- | Get MASK_SHIFT value.
foreign export ccall llwin_mask_shift :: IO Word32
llwin_mask_shift :: IO Word32
llwin_mask_shift = pure MASK_SHIFT

-- | Get MASK_MODIFIERS value (CONTROL|ALT|SHIFT).
foreign export ccall llwin_mask_modifiers :: IO Word32
llwin_mask_modifiers :: IO Word32
llwin_mask_modifiers = pure MASK_MODIFIERS

-- ============================================================
-- OS Message Box
-- ============================================================

-- | Get OSMB_OK value.
foreign export ccall llwin_osmb_ok :: IO Word32
llwin_osmb_ok :: IO Word32
llwin_osmb_ok = pure OSMB_OK

-- | Get OSMB_OKCANCEL value.
foreign export ccall llwin_osmb_okcancel :: IO Word32
llwin_osmb_okcancel :: IO Word32
llwin_osmb_okcancel = pure OSMB_OKCANCEL

-- | Get OSMB_YESNO value.
foreign export ccall llwin_osmb_yesno :: IO Word32
llwin_osmb_yesno :: IO Word32
llwin_osmb_yesno = pure OSMB_YESNO

-- | Get OSBTN_YES value.
foreign export ccall llwin_osbtn_yes :: IO Int32
llwin_osbtn_yes :: IO Int32
llwin_osbtn_yes = pure OSBTN_YES

-- | Get OSBTN_NO value.
foreign export ccall llwin_osbtn_no :: IO Int32
llwin_osbtn_no :: IO Int32
llwin_osbtn_no = pure OSBTN_NO

-- | Get OSBTN_OK value.
foreign export ccall llwin_osbtn_ok :: IO Int32
llwin_osbtn_ok :: IO Int32
llwin_osbtn_ok = pure OSBTN_OK

-- | Get OSBTN_CANCEL value.
foreign export ccall llwin_osbtn_cancel :: IO Int32
llwin_osbtn_cancel :: IO Int32
llwin_osbtn_cancel = pure OSBTN_CANCEL

-- ============================================================
-- Swap Method
-- ============================================================

-- | Get swap method count (3).
foreign export ccall llwin_swap_method_count :: IO CInt
llwin_swap_method_count :: IO CInt
llwin_swap_method_count = pure 3
