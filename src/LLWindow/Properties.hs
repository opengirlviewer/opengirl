-- | QuickCheck properties for LLWindow modules.
module LLWindow.Properties (llwindowProperties) where

import Test.QuickCheck
import QCReplay (qcReplay)
import LLWindow.Window
import LLWindow.Cursor
import LLWindow.KeyboardTypes

llwindowProperties :: IO Bool
llwindowProperties = do
  let qc name prop = do
        putStrLn $ "  " ++ name ++ "..."
        qcReplay name prop
  results <- sequence
    [ qc "swap_method_enum"    (property prop_swap_method_enum)
    , qc "os_message_box"      (property prop_os_message_box)
    , qc "os_buttons"          (property prop_os_buttons)
    , qc "cursor_type_enum"    (property prop_cursor_type_enum)
    , qc "cursor_count"        (property prop_cursor_count)
    , qc "mask_flags"          (property prop_mask_flags)
    , qc "mask_modifiers"      (property prop_mask_modifiers)
    ]
  let n = length results; p = length (filter id results)
  putStrLn $ "  LLWindow: " ++ show p ++ "/" ++ show n ++ " passed"
  return (and results)

prop_swap_method_enum :: Bool
prop_swap_method_enum =
  [minBound..maxBound] == [SWAP_METHOD_UNDEFINED, SWAP_METHOD_EXCHANGE, SWAP_METHOD_COPY]

prop_os_message_box :: Bool
prop_os_message_box =
  OSMB_OK == 0 && OSMB_OKCANCEL == 1 && OSMB_YESNO == 2

prop_os_buttons :: Bool
prop_os_buttons =
  OSBTN_YES == 0 && OSBTN_NO == 1 && OSBTN_OK == 2 && OSBTN_CANCEL == 3

prop_cursor_type_enum :: Bool
prop_cursor_type_enum = length ([minBound..maxBound] :: [ECursorType]) == 43

-- H20 cross-check: UI_CURSOR_COUNT must equal the enum cardinality, so the C
-- side (llwin_cursor_count / llwin_cursor_name) can never iterate past the
-- Haskell enum. Catches future enum/COUNT drift.
prop_cursor_count :: Bool
prop_cursor_count = fromIntegral UI_CURSOR_COUNT == length ([minBound..maxBound] :: [ECursorType])

prop_mask_flags :: Bool
prop_mask_flags =
  MASK_NONE == 0 && MASK_CONTROL == 1 && MASK_ALT == 2 && MASK_SHIFT == 4

prop_mask_modifiers :: Bool
prop_mask_modifiers = MASK_MODIFIERS == 7
