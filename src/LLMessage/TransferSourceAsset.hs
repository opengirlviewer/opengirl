-- | Asset transfer source.
-- Replaces lltransfersourceasset.h. Source params for asset-based transfers.
module LLMessage.TransferSourceAsset
  ( TransferSourceParamsAsset(..)
  , defaultTransferSourceParamsAsset
  ) where

import LLCommon.UUID (LLUUID, nullUUID)
import LLCommon.AssetType (LLAssetType, pattern AT_NONE)

-- | Parameters for an asset transfer source.
data TransferSourceParamsAsset = TransferSourceParamsAsset
  { tspaAssetID   :: !LLUUID
  , tspaAssetType :: !LLAssetType
  } deriving (Show, Eq)

-- | Default asset transfer source params.
defaultTransferSourceParamsAsset :: TransferSourceParamsAsset
defaultTransferSourceParamsAsset = TransferSourceParamsAsset
  { tspaAssetID = nullUUID
  , tspaAssetType = AT_NONE
  }
