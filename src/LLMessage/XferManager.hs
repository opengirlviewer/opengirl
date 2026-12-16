{-# LANGUAGE PatternSynonyms #-}
-- | LLXferManager replacement — file transfer (xfer) management.
-- Replaces llxfermanager.h + llxfer.h. Manages file-level transfers
-- over the SL message system (separate from asset transfers).
module LLMessage.XferManager
  ( -- * Xfer status
    XferStatus(..)
    -- * Xfer type tags
  , pattern XFER_FILE
  , pattern XFER_VFILE
  , pattern XFER_MEM
    -- * Xfer constants
  , pattern LL_XFER_LARGE_PAYLOAD
  , pattern LL_ERR_FILE_EMPTY
  , pattern LL_ERR_FILE_NOT_FOUND
  , pattern LL_ERR_CANNOT_OPEN_FILE
  , pattern LL_ERR_EOF
    -- * Xfer data
  , XferInfo(..)
  , XferManager(..)
    -- * Construction
  , newXferManager
    -- * Operations
  , xmAddXfer
  , xmRemoveXfer
  , xmFindXfer
  , xmGetNextID
    -- * Host tracking
  , HostStatus(..)
  , xmNumActiveXfers
  , xmNumPendingXfers
    -- * Throttle settings
  , xmSetMaxOutgoing
  , xmSetMaxIncoming
  , xmGetMaxOutgoing
  , xmGetMaxIncoming
  ) where

import Data.IORef
import Data.Word (Word32, Word64)
import Data.Int (Int32)
import qualified Data.Map.Strict as Map

import LLMessage.Host (LLHost)

-- ============================================================
-- Xfer status enum
-- ============================================================

-- | Status of a file transfer.
data XferStatus
  = XS_Uninitialized
  | XS_Registered
  | XS_Pending
  | XS_InProgress
  | XS_Complete
  | XS_Aborted
  | XS_None
  deriving (Show, Eq, Ord, Enum, Bounded)

-- ============================================================
-- Xfer type tags
-- ============================================================

pattern XFER_FILE :: Word32
pattern XFER_FILE = 1

pattern XFER_VFILE :: Word32
pattern XFER_VFILE = 2

pattern XFER_MEM :: Word32
pattern XFER_MEM = 3

-- ============================================================
-- Xfer constants
-- ============================================================

pattern LL_XFER_LARGE_PAYLOAD :: Int32
pattern LL_XFER_LARGE_PAYLOAD = 7680

pattern LL_ERR_FILE_EMPTY :: Int32
pattern LL_ERR_FILE_EMPTY = -44

pattern LL_ERR_FILE_NOT_FOUND :: Int32
pattern LL_ERR_FILE_NOT_FOUND = -43

pattern LL_ERR_CANNOT_OPEN_FILE :: Int32
pattern LL_ERR_CANNOT_OPEN_FILE = -42

pattern LL_ERR_EOF :: Int32
pattern LL_ERR_EOF = -39

-- ============================================================
-- Xfer info
-- ============================================================

-- | Information about an active xfer.
data XferInfo = XferInfo
  { xiID         :: !Word64
  , xiHost       :: !LLHost
  , xiPacketNum  :: !Int32
  , xiXferSize   :: !Int32
  , xiStatus     :: !XferStatus
  , xiRetries    :: !Int32
  , xiXferType   :: !Word32
  , xiFileName   :: !String
  } deriving (Show, Eq)

-- | Per-host transfer status tracking.
data HostStatus = HostStatus
  { hsHost       :: !LLHost
  , hsNumActive  :: !Int32
  , hsNumPending :: !Int32
  } deriving (Show, Eq)

-- ============================================================
-- Xfer manager
-- ============================================================

-- | Xfer manager — manages file-level transfers.
data XferManager = XferManager
  { xmSendList    :: !(IORef [XferInfo])
  , xmReceiveList :: !(IORef [XferInfo])
  , xmHostStatus  :: !(IORef (Map.Map LLHost HostStatus))
  , xmNextID      :: !(IORef Word64)
  , xmMaxOutgoing :: !(IORef Int32)
  , xmHardLimit   :: !(IORef Int32)
  , xmMaxIncoming :: !(IORef Int32)
  , xmUseAckThrottle :: !(IORef Bool)
  , xmAckThrottleBPS :: !(IORef Float)
  }

-- | Create a new xfer manager.
newXferManager :: IO XferManager
newXferManager = XferManager
  <$> newIORef []
  <*> newIORef []
  <*> newIORef Map.empty
  <*> newIORef 1
  <*> newIORef 10
  <*> newIORef 20
  <*> newIORef 64
  <*> newIORef False
  <*> newIORef 0.0

-- | Add an xfer to the send list.
xmAddXfer :: XferManager -> XferInfo -> IO ()
xmAddXfer xm xi = modifyIORef' (xmSendList xm) (xi :)

-- | Remove an xfer by ID from the send list.
xmRemoveXfer :: XferManager -> Word64 -> IO ()
xmRemoveXfer xm xid =
  modifyIORef' (xmSendList xm) (filter (\x -> xiID x /= xid))

-- | Find an xfer by ID in either list.
xmFindXfer :: XferManager -> Word64 -> IO (Maybe XferInfo)
xmFindXfer xm xid = do
  sends <- readIORef (xmSendList xm)
  recvs <- readIORef (xmReceiveList xm)
  let allXfers = sends ++ recvs
  pure $ case filter (\x -> xiID x == xid) allXfers of
    (x:_) -> Just x
    []    -> Nothing

-- | Get the next unique xfer ID.
xmGetNextID :: XferManager -> IO Word64
xmGetNextID xm = do
  xid <- readIORef (xmNextID xm)
  writeIORef (xmNextID xm) (xid + 1)
  pure xid

-- | Get number of active xfers for a host.
xmNumActiveXfers :: XferManager -> LLHost -> IO Int32
xmNumActiveXfers xm host = do
  m <- readIORef (xmHostStatus xm)
  pure $ maybe 0 hsNumActive (Map.lookup host m)

-- | Get number of pending xfers for a host.
xmNumPendingXfers :: XferManager -> LLHost -> IO Int32
xmNumPendingXfers xm host = do
  m <- readIORef (xmHostStatus xm)
  pure $ maybe 0 hsNumPending (Map.lookup host m)

-- | Set max outgoing xfers per circuit.
xmSetMaxOutgoing :: XferManager -> Int32 -> IO ()
xmSetMaxOutgoing xm n = writeIORef (xmMaxOutgoing xm) n

-- | Set max incoming xfers.
xmSetMaxIncoming :: XferManager -> Int32 -> IO ()
xmSetMaxIncoming xm n = writeIORef (xmMaxIncoming xm) n

-- | Get max outgoing xfers per circuit.
xmGetMaxOutgoing :: XferManager -> IO Int32
xmGetMaxOutgoing xm = readIORef (xmMaxOutgoing xm)

-- | Get max incoming xfers.
xmGetMaxIncoming :: XferManager -> IO Int32
xmGetMaxIncoming xm = readIORef (xmMaxIncoming xm)
