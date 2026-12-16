-- | File transfer source.
-- Replaces lltransfersourcefile.h. Source params for file-based transfers.
module LLMessage.TransferSourceFile
  ( TransferSourceParamsFile(..)
  , defaultTransferSourceParamsFile
  ) where

-- | Parameters for a file transfer source.
data TransferSourceParamsFile = TransferSourceParamsFile
  { tspfFilename           :: !String
  , tspfDeleteOnCompletion :: !Bool
  } deriving (Show, Eq)

-- | Default file transfer source params.
defaultTransferSourceParamsFile :: TransferSourceParamsFile
defaultTransferSourceParamsFile = TransferSourceParamsFile
  { tspfFilename = ""
  , tspfDeleteOnCompletion = False
  }
