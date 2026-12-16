{-# LANGUAGE PatternSynonyms #-}
-- | LLAssetStorage replacement — asset download/upload management.
-- Replaces llassetstorage.h. Manages asset requests, downloads, and uploads
-- with callback-based completion notification.
module LLMessage.AssetStorage
  ( -- * Error codes
    pattern LL_ERR_ASSET_REQUEST_FAILED
  , pattern LL_ERR_ASSET_REQUEST_NONEXISTENT_FILE
  , pattern LL_ERR_ASSET_REQUEST_NOT_IN_DATABASE
  , pattern LL_ERR_INSUFFICIENT_PERMISSIONS
  , pattern LL_ERR_PRICE_MISMATCH
    -- * Request types
  , AssetRequestType(..)
    -- * Asset info
  , AssetInfo(..)
  , emptyAssetInfo
    -- * Asset request
  , AssetRequest(..)
    -- * Asset storage
  , AssetStorage(..)
  , newAssetStorage
    -- * Operations
  , asAddRequest
  , asRemoveRequest
  , asFindRequest
  , asGetPendingDownloads
  , asGetPendingUploads
    -- * Toxic asset tracking
  , asMarkToxic
  , asIsToxic
  , asFlushToxic
  ) where

import Data.IORef
import Data.Int (Int32)
import Data.Word (Word64)
import qualified Data.Map.Strict as Map

import LLCommon.UUID (LLUUID, nullUUID)
import LLCommon.AssetType (LLAssetType, pattern AT_NONE)
import LLMessage.Host (LLHost, nullHost)

-- ============================================================
-- Error codes
-- ============================================================

pattern LL_ERR_ASSET_REQUEST_FAILED :: Int32
pattern LL_ERR_ASSET_REQUEST_FAILED = -1

pattern LL_ERR_ASSET_REQUEST_NONEXISTENT_FILE :: Int32
pattern LL_ERR_ASSET_REQUEST_NONEXISTENT_FILE = -3

pattern LL_ERR_ASSET_REQUEST_NOT_IN_DATABASE :: Int32
pattern LL_ERR_ASSET_REQUEST_NOT_IN_DATABASE = -4

pattern LL_ERR_INSUFFICIENT_PERMISSIONS :: Int32
pattern LL_ERR_INSUFFICIENT_PERMISSIONS = -5

pattern LL_ERR_PRICE_MISMATCH :: Int32
pattern LL_ERR_PRICE_MISMATCH = -23018

-- ============================================================
-- Request type enum
-- ============================================================

data AssetRequestType
  = RT_INVALID
  | RT_DOWNLOAD
  | RT_UPLOAD
  | RT_LOCALUPLOAD
  deriving (Show, Eq, Ord, Enum, Bounded)

-- ============================================================
-- Asset info
-- ============================================================

-- | Information about an asset.
data AssetInfo = AssetInfo
  { aiUUID          :: !LLUUID
  , aiTransactionID :: !LLUUID
  , aiCreatorID     :: !LLUUID
  , aiType          :: !LLAssetType
  , aiName          :: !String
  , aiDescription   :: !String
  } deriving (Show, Eq)

emptyAssetInfo :: AssetInfo
emptyAssetInfo = AssetInfo
  { aiUUID = nullUUID
  , aiTransactionID = nullUUID
  , aiCreatorID = nullUUID
  , aiType = AT_NONE
  , aiName = ""
  , aiDescription = ""
  }

-- ============================================================
-- Asset request
-- ============================================================

-- | An individual asset request.
data AssetRequest = AssetRequest
  { arUUID       :: !LLUUID
  , arType       :: !LLAssetType
  , arReqType    :: !AssetRequestType
  , arHost       :: !LLHost
  , arIsPriority :: !Bool
  , arIsTemp     :: !Bool
  , arTime       :: !Double
  } deriving (Show, Eq)

-- ============================================================
-- Asset storage
-- ============================================================

-- | Asset storage manager — tracks pending requests and toxic assets.
data AssetStorage = AssetStorage
  { asDownloads     :: !(IORef [AssetRequest])
  , asUploads       :: !(IORef [AssetRequest])
  , asLocalUploads  :: !(IORef [AssetRequest])
  , asToxicAssets   :: !(IORef (Map.Map LLUUID Word64))  -- ^ UUID -> timestamp
  , asUpstreamHost  :: !(IORef LLHost)
  }

-- | Create a new asset storage manager.
newAssetStorage :: IO AssetStorage
newAssetStorage = AssetStorage
  <$> newIORef []
  <*> newIORef []
  <*> newIORef []
  <*> newIORef Map.empty
  <*> newIORef nullHost

-- | Add a request.
asAddRequest :: AssetStorage -> AssetRequest -> IO ()
asAddRequest as req = case arReqType req of
  RT_DOWNLOAD    -> modifyIORef' (asDownloads as) (req :)
  RT_UPLOAD      -> modifyIORef' (asUploads as) (req :)
  RT_LOCALUPLOAD -> modifyIORef' (asLocalUploads as) (req :)
  RT_INVALID     -> pure ()

-- | Remove a request by UUID and type.
asRemoveRequest :: AssetStorage -> LLUUID -> LLAssetType -> AssetRequestType -> IO ()
asRemoveRequest as uuid atype rtype = do
  let ref = case rtype of
              RT_DOWNLOAD    -> asDownloads as
              RT_UPLOAD      -> asUploads as
              RT_LOCALUPLOAD -> asLocalUploads as
              RT_INVALID     -> asDownloads as  -- no-op effectively
  modifyIORef' ref (filter (\r -> arUUID r /= uuid || arType r /= atype))

-- | Find a request by UUID and asset type.
asFindRequest :: AssetStorage -> LLUUID -> LLAssetType -> AssetRequestType -> IO (Maybe AssetRequest)
asFindRequest as uuid atype rtype = do
  let ref = case rtype of
              RT_DOWNLOAD    -> asDownloads as
              RT_UPLOAD      -> asUploads as
              RT_LOCALUPLOAD -> asLocalUploads as
              RT_INVALID     -> asDownloads as
  reqs <- readIORef ref
  pure $ case filter (\r -> arUUID r == uuid && arType r == atype) reqs of
    (x:_) -> Just x
    []    -> Nothing

-- | Get count of pending downloads.
asGetPendingDownloads :: AssetStorage -> IO Int
asGetPendingDownloads as = length <$> readIORef (asDownloads as)

-- | Get count of pending uploads.
asGetPendingUploads :: AssetStorage -> IO Int
asGetPendingUploads as = length <$> readIORef (asUploads as)

-- ============================================================
-- Toxic asset tracking
-- ============================================================

-- | Mark an asset as toxic (previously caused problems).
asMarkToxic :: AssetStorage -> LLUUID -> Word64 -> IO ()
asMarkToxic as uuid timestamp =
  modifyIORef' (asToxicAssets as) (Map.insert uuid timestamp)

-- | Check if an asset is toxic.
asIsToxic :: AssetStorage -> LLUUID -> IO Bool
asIsToxic as uuid =
  Map.member uuid <$> readIORef (asToxicAssets as)

-- | Flush all toxic asset entries.
asFlushToxic :: AssetStorage -> IO ()
asFlushToxic as = writeIORef (asToxicAssets as) Map.empty
