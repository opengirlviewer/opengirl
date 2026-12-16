-- | Transfer target types.
-- Replaces lltransfertargetfile.h + lltransfertargetvfile.h.
-- Target params for file and virtual file transfers.
module LLMessage.TransferTarget
  ( -- * File target
    TransferTargetParamsFile(..)
  , defaultTransferTargetParamsFile
    -- * VFile target
  , TransferTargetParamsVFile(..)
  , defaultTransferTargetParamsVFile
  ) where

import LLCommon.UUID (LLUUID, nullUUID)
import LLCommon.AssetType (LLAssetType, pattern AT_NONE)

-- | Parameters for a file transfer target.
data TransferTargetParamsFile = TransferTargetParamsFile
  { ttfFilename :: !String
  } deriving (Show, Eq)

-- | Default file transfer target params.
defaultTransferTargetParamsFile :: TransferTargetParamsFile
defaultTransferTargetParamsFile = TransferTargetParamsFile
  { ttfFilename = ""
  }

-- | Parameters for a virtual file transfer target.
data TransferTargetParamsVFile = TransferTargetParamsVFile
  { ttvfAssetID   :: !LLUUID
  , ttvfAssetType :: !LLAssetType
  } deriving (Show, Eq)

-- | Default virtual file transfer target params.
defaultTransferTargetParamsVFile :: TransferTargetParamsVFile
defaultTransferTargetParamsVFile = TransferTargetParamsVFile
  { ttvfAssetID = nullUUID
  , ttvfAssetType = AT_NONE
  }
