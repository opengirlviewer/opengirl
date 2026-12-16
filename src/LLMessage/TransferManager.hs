{-# LANGUAGE PatternSynonyms #-}
-- | LLTransferManager replacement — asset/file transfer management.
-- Replaces lltransfermanager.h. Manages chunked transfers between viewer and sim.
module LLMessage.TransferManager
  ( -- * Channel types
    TransferChannelType(..)
    -- * Source types
  , TransferSourceType(..)
    -- * Target types
  , TransferTargetType(..)
    -- * Status codes
  , TransferStatusCode(..)
  , isTransferSuccess
  , transferStatusToInt
    -- * Estate asset type
  , EstateAssetType(..)
    -- * Transfer state
  , TransferState(..)
  , TransferInfo(..)
  , TransferManager(..)
    -- * Construction
  , newTransferManager
    -- * Operations
  , tmAddTransfer
  , tmRemoveTransfer
  , tmLookupTransfer
  , tmGetTransfersByHost
    -- * Bandwidth tracking
  , tmAddBitsIn
  , tmAddBitsOut
  , tmGetBitsIn
  , tmGetBitsOut
  , tmResetBits
  ) where

import Data.IORef
import Data.Int (Int32)
import qualified Data.Map.Strict as Map

import LLCommon.UUID (LLUUID)
import LLMessage.Host (LLHost)

-- ============================================================
-- Enums
-- ============================================================

-- | Transfer channel type.
data TransferChannelType
  = LLTCT_UNKNOWN
  | LLTCT_MISC
  | LLTCT_ASSET
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Transfer source type — what kind of data is being transferred.
data TransferSourceType
  = LLTST_UNKNOWN
  | LLTST_FILE
  | LLTST_ASSET
  | LLTST_SIM_INV_ITEM
  | LLTST_SIM_ESTATE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Transfer target type — where data is being stored.
data TransferTargetType
  = LLTTT_UNKNOWN
  | LLTTT_FILE
  | LLTTT_VFILE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Transfer status codes.
data TransferStatusCode
  = LLTS_OK
  | LLTS_DONE
  | LLTS_SKIP
  | LLTS_ABORT
  | LLTS_ERROR
  | LLTS_UNKNOWN_SOURCE
  | LLTS_INSUFFICIENT_PERMISSIONS
  deriving (Show, Eq, Ord, Bounded)

-- | Map status codes to their C++ integer values.
transferStatusToInt :: TransferStatusCode -> Int32
transferStatusToInt LLTS_OK                       =  0
transferStatusToInt LLTS_DONE                     =  1
transferStatusToInt LLTS_SKIP                     =  2
transferStatusToInt LLTS_ABORT                    =  3
transferStatusToInt LLTS_ERROR                    = -1
transferStatusToInt LLTS_UNKNOWN_SOURCE           = -2
transferStatusToInt LLTS_INSUFFICIENT_PERMISSIONS = -3

-- | Check if a transfer status indicates success.
isTransferSuccess :: TransferStatusCode -> Bool
isTransferSuccess LLTS_OK   = True
isTransferSuccess LLTS_DONE = True
isTransferSuccess LLTS_SKIP = True
isTransferSuccess _         = False

-- | Estate asset type.
data EstateAssetType
  = ET_Covenant
  | ET_NONE
  deriving (Show, Eq, Ord, Bounded)

instance Enum EstateAssetType where
  fromEnum ET_Covenant = 0
  fromEnum ET_NONE     = -1
  toEnum 0    = ET_Covenant
  toEnum (-1) = ET_NONE
  toEnum _    = ET_NONE

-- ============================================================
-- Transfer state tracking
-- ============================================================

-- | State of an individual transfer.
data TransferState
  = TS_Pending
  | TS_InProgress
  | TS_Complete
  | TS_Aborted
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Information about an active transfer.
data TransferInfo = TransferInfo
  { tiTransferID    :: !LLUUID
  , tiSourceType    :: !TransferSourceType
  , tiTargetType    :: !TransferTargetType
  , tiChannelType   :: !TransferChannelType
  , tiHost          :: !LLHost
  , tiState         :: !TransferState
  , tiSize          :: !Int32
  , tiLastPacketID  :: !Int32
  , tiPriority      :: !Float
  } deriving (Show, Eq)

-- | Transfer manager — tracks all active transfers.
data TransferManager = TransferManager
  { tmTransfers :: !(IORef (Map.Map LLUUID TransferInfo))
  , tmBitsIn    :: !(IORef (Map.Map TransferChannelType Int32))
  , tmBitsOut   :: !(IORef (Map.Map TransferChannelType Int32))
  , tmValid     :: !(IORef Bool)
  }

-- | Create a new transfer manager.
newTransferManager :: IO TransferManager
newTransferManager = TransferManager
  <$> newIORef Map.empty
  <*> newIORef (Map.fromList [(LLTCT_UNKNOWN, 0), (LLTCT_MISC, 0), (LLTCT_ASSET, 0)])
  <*> newIORef (Map.fromList [(LLTCT_UNKNOWN, 0), (LLTCT_MISC, 0), (LLTCT_ASSET, 0)])
  <*> newIORef True

-- | Add a transfer.
tmAddTransfer :: TransferManager -> TransferInfo -> IO ()
tmAddTransfer tm ti =
  modifyIORef' (tmTransfers tm) (Map.insert (tiTransferID ti) ti)

-- | Remove a transfer by ID.
tmRemoveTransfer :: TransferManager -> LLUUID -> IO ()
tmRemoveTransfer tm uid =
  modifyIORef' (tmTransfers tm) (Map.delete uid)

-- | Look up a transfer by ID.
tmLookupTransfer :: TransferManager -> LLUUID -> IO (Maybe TransferInfo)
tmLookupTransfer tm uid =
  Map.lookup uid <$> readIORef (tmTransfers tm)

-- | Get all transfers for a specific host.
tmGetTransfersByHost :: TransferManager -> LLHost -> IO [TransferInfo]
tmGetTransfersByHost tm host = do
  m <- readIORef (tmTransfers tm)
  pure [ti | ti <- Map.elems m, tiHost ti == host]

-- ============================================================
-- Bandwidth tracking
-- ============================================================

-- | Add bits to inbound counter for a channel type.
tmAddBitsIn :: TransferManager -> TransferChannelType -> Int32 -> IO ()
tmAddBitsIn tm ct bits =
  modifyIORef' (tmBitsIn tm) (Map.adjust (+ bits) ct)

-- | Add bits to outbound counter for a channel type.
tmAddBitsOut :: TransferManager -> TransferChannelType -> Int32 -> IO ()
tmAddBitsOut tm ct bits =
  modifyIORef' (tmBitsOut tm) (Map.adjust (+ bits) ct)

-- | Get inbound bits for a channel type.
tmGetBitsIn :: TransferManager -> TransferChannelType -> IO Int32
tmGetBitsIn tm ct = do
  m <- readIORef (tmBitsIn tm)
  pure $ Map.findWithDefault 0 ct m

-- | Get outbound bits for a channel type.
tmGetBitsOut :: TransferManager -> TransferChannelType -> IO Int32
tmGetBitsOut tm ct = do
  m <- readIORef (tmBitsOut tm)
  pure $ Map.findWithDefault 0 ct m

-- | Reset all bandwidth counters.
tmResetBits :: TransferManager -> IO ()
tmResetBits tm = do
  let zeros = Map.fromList [(LLTCT_UNKNOWN, 0), (LLTCT_MISC, 0), (LLTCT_ASSET, 0)]
  writeIORef (tmBitsIn tm) zeros
  writeIORef (tmBitsOut tm) zeros
