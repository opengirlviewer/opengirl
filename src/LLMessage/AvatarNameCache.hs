-- | LLAvatarNameCache replacement — cached avatar name lookups.
-- Replaces llavatarnamecache.h. Provides sync/async avatar name resolution
-- with an in-memory cache and batch fetch support.
module LLMessage.AvatarNameCache
  ( -- * Types
    AvatarNameCache(..)
  , AvatarNameCallback
    -- * Construction
  , newAvatarNameCache
    -- * Lookup
  , ancGet
  , ancGetAsync
    -- * Cache manipulation
  , ancInsert
  , ancErase
  , ancClearCache
    -- * Configuration
  , ancSetNameLookupURL
  , ancHasNameLookupURL
  , ancSetUseDisplayNames
  , ancSetUseUsernames
    -- * Batch processing
  , ancGetPendingCount
  , ancGetCachedCount
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import LLCommon.UUID (LLUUID)
import LLMessage.AvatarName (AvatarName)

-- | Callback for async avatar name lookups.
type AvatarNameCallback = LLUUID -> AvatarName -> IO ()

-- | Avatar name cache — UUID-keyed in-memory cache.
data AvatarNameCache = AvatarNameCache
  { ancCache          :: !(IORef (Map.Map LLUUID AvatarName))
  , ancPendingQueue   :: !(IORef (Set.Set LLUUID))
  , ancCallbacks      :: !(IORef (Map.Map LLUUID [AvatarNameCallback]))
  , ancNameLookupURL  :: !(IORef String)
  , ancUseDisplayNames :: !(IORef Bool)
  , ancUseUsernames   :: !(IORef Bool)
  }

-- | Create a new empty avatar name cache.
newAvatarNameCache :: IO AvatarNameCache
newAvatarNameCache = AvatarNameCache
  <$> newIORef Map.empty
  <*> newIORef Set.empty
  <*> newIORef Map.empty
  <*> newIORef ""
  <*> newIORef True
  <*> newIORef True

-- | Synchronous lookup. Returns the cached name if available.
ancGet :: AvatarNameCache -> LLUUID -> IO (Maybe AvatarName)
ancGet anc uuid =
  Map.lookup uuid <$> readIORef (ancCache anc)

-- | Asynchronous lookup. If cached, calls callback immediately.
-- If not cached, queues for fetch and registers callback.
ancGetAsync :: AvatarNameCache -> LLUUID -> AvatarNameCallback -> IO ()
ancGetAsync anc uuid callback = do
  cached <- ancGet anc uuid
  case cached of
    Just name -> callback uuid name
    Nothing -> do
      modifyIORef' (ancPendingQueue anc) (Set.insert uuid)
      modifyIORef' (ancCallbacks anc) (Map.insertWith (++) uuid [callback])

-- | Insert or update a name in the cache.
ancInsert :: AvatarNameCache -> LLUUID -> AvatarName -> IO ()
ancInsert anc uuid name = do
  modifyIORef' (ancCache anc) (Map.insert uuid name)
  -- Fire any pending callbacks
  cbs <- readIORef (ancCallbacks anc)
  case Map.lookup uuid cbs of
    Nothing -> pure ()
    Just callbacks -> do
      mapM_ (\cb -> cb uuid name) callbacks
      modifyIORef' (ancCallbacks anc) (Map.delete uuid)
      modifyIORef' (ancPendingQueue anc) (Set.delete uuid)

-- | Remove a name from the cache.
ancErase :: AvatarNameCache -> LLUUID -> IO ()
ancErase anc uuid =
  modifyIORef' (ancCache anc) (Map.delete uuid)

-- | Clear the entire cache.
ancClearCache :: AvatarNameCache -> IO ()
ancClearCache anc = do
  writeIORef (ancCache anc) Map.empty
  writeIORef (ancPendingQueue anc) Set.empty
  writeIORef (ancCallbacks anc) Map.empty

-- | Set the People API URL for name lookups.
ancSetNameLookupURL :: AvatarNameCache -> String -> IO ()
ancSetNameLookupURL anc url = writeIORef (ancNameLookupURL anc) url

-- | Check if a lookup URL is configured.
ancHasNameLookupURL :: AvatarNameCache -> IO Bool
ancHasNameLookupURL anc = do
  url <- readIORef (ancNameLookupURL anc)
  pure (not (null url))

-- | Enable/disable display names.
ancSetUseDisplayNames :: AvatarNameCache -> Bool -> IO ()
ancSetUseDisplayNames anc = writeIORef (ancUseDisplayNames anc)

-- | Enable/disable usernames.
ancSetUseUsernames :: AvatarNameCache -> Bool -> IO ()
ancSetUseUsernames anc = writeIORef (ancUseUsernames anc)

-- | Get number of pending (unfetched) name requests.
ancGetPendingCount :: AvatarNameCache -> IO Int
ancGetPendingCount anc = Set.size <$> readIORef (ancPendingQueue anc)

-- | Get number of cached names.
ancGetCachedCount :: AvatarNameCache -> IO Int
ancGetCachedCount anc = Map.size <$> readIORef (ancCache anc)
