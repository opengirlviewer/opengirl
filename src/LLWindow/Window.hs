-- | Window management types.
-- Replaces llwindow.h. Swap method, OS message box constants.
module LLWindow.Window
  ( ESwapMethod(..)
  , pattern OSMB_OK
  , pattern OSMB_OKCANCEL
  , pattern OSMB_YESNO
  , pattern OSBTN_YES
  , pattern OSBTN_NO
  , pattern OSBTN_OK
  , pattern OSBTN_CANCEL
  ) where

import Data.Word (Word32)
import Data.Int (Int32)

-- | Swap method for window buffers.
data ESwapMethod
  = SWAP_METHOD_UNDEFINED
  | SWAP_METHOD_EXCHANGE
  | SWAP_METHOD_COPY
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern OSMB_OK :: Word32
pattern OSMB_OK = 0

pattern OSMB_OKCANCEL :: Word32
pattern OSMB_OKCANCEL = 1

pattern OSMB_YESNO :: Word32
pattern OSMB_YESNO = 2

pattern OSBTN_YES :: Int32
pattern OSBTN_YES = 0

pattern OSBTN_NO :: Int32
pattern OSBTN_NO = 1

pattern OSBTN_OK :: Int32
pattern OSBTN_OK = 2

pattern OSBTN_CANCEL :: Int32
pattern OSBTN_CANCEL = 3
