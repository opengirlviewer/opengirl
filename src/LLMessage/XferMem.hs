-- | Memory-based xfer transfer.
-- Replaces llxfer_mem.h.
module LLMessage.XferMem
  ( XferMem(..)
  , newXferMem
  , pattern XFER_MEM_TYPE_TAG
  ) where

import Data.Word (Word32, Word64)
import qualified Data.ByteString as BS
import LLMessage.Host (LLHost, nullHost)

-- | Memory-based xfer transfer state.
data XferMem = XferMem
  { xmRemoteFilename :: !String
  , xmXferID         :: !Word64
  , xmRemoteHost     :: !LLHost
  , xmDeleteRemote   :: !Bool
  , xmData           :: !BS.ByteString
  } deriving (Show, Eq)

pattern XFER_MEM_TYPE_TAG :: Word32
pattern XFER_MEM_TYPE_TAG = 2

-- | Create a new memory xfer.
newXferMem :: XferMem
newXferMem = XferMem
  { xmRemoteFilename = ""
  , xmXferID = 0
  , xmRemoteHost = nullHost
  , xmDeleteRemote = False
  , xmData = BS.empty
  }
