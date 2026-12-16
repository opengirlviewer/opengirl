-- | File-based xfer transfer.
-- Replaces llxfer_file.h.
module LLMessage.XferFile
  ( XferFile(..)
  , newXferFile
  , pattern XFER_FILE_TYPE_TAG
  ) where

import Data.Word (Word32, Word64)
import LLMessage.Host (LLHost, nullHost)

-- | File-based xfer transfer state.
data XferFile = XferFile
  { xfLocalFilename  :: !String
  , xfRemoteFilename :: !String
  , xfTempFilename   :: !String
  , xfXferID         :: !Word64
  , xfRemoteHost     :: !LLHost
  , xfDeleteLocal    :: !Bool
  , xfDeleteRemote   :: !Bool
  } deriving (Show, Eq)

pattern XFER_FILE_TYPE_TAG :: Word32
pattern XFER_FILE_TYPE_TAG = 1

-- | Create a new file xfer.
newXferFile :: String -> Bool -> XferFile
newXferFile localFile deleteLocal = XferFile
  { xfLocalFilename = localFile
  , xfRemoteFilename = ""
  , xfTempFilename = ""
  , xfXferID = 0
  , xfRemoteHost = nullHost
  , xfDeleteLocal = deleteLocal
  , xfDeleteRemote = False
  }
