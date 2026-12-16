-- | Virtual file xfer transfer.
-- Replaces llxfer_vfile.h.
module LLMessage.XferVFile
  ( XferVFile(..)
  , newXferVFile
  , pattern XFER_VFILE_TYPE_TAG
  ) where

import Data.Word (Word32, Word64)
import LLCommon.UUID (LLUUID, nullUUID)
import LLCommon.AssetType (LLAssetType)

-- | Virtual file xfer transfer state.
data XferVFile = XferVFile
  { xvLocalID    :: !LLUUID
  , xvRemoteID   :: !LLUUID
  , xvTempID     :: !LLUUID
  , xvAssetType  :: !LLAssetType
  , xvName       :: !String
  , xvXferID     :: !Word64
  , xvDeleteTemp :: !Bool
  } deriving (Show, Eq)

pattern XFER_VFILE_TYPE_TAG :: Word32
pattern XFER_VFILE_TYPE_TAG = 3

-- | Create a new virtual file xfer.
newXferVFile :: LLUUID -> LLAssetType -> XferVFile
newXferVFile localID assetType = XferVFile
  { xvLocalID = localID
  , xvRemoteID = nullUUID
  , xvTempID = nullUUID
  , xvAssetType = assetType
  , xvName = ""
  , xvXferID = 0
  , xvDeleteTemp = False
  }
