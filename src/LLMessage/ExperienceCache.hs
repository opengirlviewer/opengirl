{-# LANGUAGE PatternSynonyms #-}
-- | LLExperienceCache replacement — SL experience data cache.
-- Replaces llexperiencecache.h. Caches experience metadata by UUID
-- with sync/async lookups and property flags.
module LLMessage.ExperienceCache
  ( -- * Property flags
    pattern EXPERIENCE_INVALID
  , pattern EXPERIENCE_PRIVILEGED
  , pattern EXPERIENCE_GRID
  , pattern EXPERIENCE_PRIVATE
  , pattern EXPERIENCE_DISABLED
  , pattern EXPERIENCE_SUSPENDED
    -- * Experience data
  , ExperienceData(..)
  , emptyExperienceData
    -- * Cache
  , ExperienceCache(..)
  , ExperienceCallback
  , newExperienceCache
    -- * Operations
  , excGet
  , excGetAsync
  , excInsert
  , excErase
  , excFetch
  , excIsRequestPending
    -- * Queries
  , excGetCachedCount
  , excGetPendingCount
  ) where

import Data.IORef
import Data.Int (Int32)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import LLCommon.UUID (LLUUID, nullUUID)

-- ============================================================
-- Property flags
-- ============================================================

pattern EXPERIENCE_INVALID :: Int32
pattern EXPERIENCE_INVALID = 1      -- 1 << 0

pattern EXPERIENCE_PRIVILEGED :: Int32
pattern EXPERIENCE_PRIVILEGED = 8   -- 1 << 3

pattern EXPERIENCE_GRID :: Int32
pattern EXPERIENCE_GRID = 16        -- 1 << 4

pattern EXPERIENCE_PRIVATE :: Int32
pattern EXPERIENCE_PRIVATE = 32     -- 1 << 5

pattern EXPERIENCE_DISABLED :: Int32
pattern EXPERIENCE_DISABLED = 64    -- 1 << 6

pattern EXPERIENCE_SUSPENDED :: Int32
pattern EXPERIENCE_SUSPENDED = 128  -- 1 << 7

-- ============================================================
-- Experience data
-- ============================================================

-- | Cached experience metadata.
data ExperienceData = ExperienceData
  { edExperienceID :: !LLUUID
  , edAgentID      :: !LLUUID
  , edGroupID      :: !LLUUID
  , edName         :: !String
  , edDescription  :: !String
  , edProperties   :: !Int32
  , edMaturity     :: !Int32
  , edQuota        :: !Int32
  , edExpiration   :: !Double
  , edSLURL        :: !String
  } deriving (Show, Eq)

emptyExperienceData :: ExperienceData
emptyExperienceData = ExperienceData
  { edExperienceID = nullUUID
  , edAgentID = nullUUID
  , edGroupID = nullUUID
  , edName = ""
  , edDescription = ""
  , edProperties = 0
  , edMaturity = 0
  , edQuota = 128
  , edExpiration = 600.0
  , edSLURL = ""
  }

-- | Callback for async experience lookups.
type ExperienceCallback = ExperienceData -> IO ()

-- ============================================================
-- Experience cache
-- ============================================================

-- | Experience cache — UUID-keyed in-memory cache.
data ExperienceCache = ExperienceCache
  { excCache        :: !(IORef (Map.Map LLUUID ExperienceData))
  , excPendingQueue :: !(IORef (Set.Set LLUUID))
  , excCallbacks    :: !(IORef (Map.Map LLUUID [ExperienceCallback]))
  }

-- | Create a new empty experience cache.
newExperienceCache :: IO ExperienceCache
newExperienceCache = ExperienceCache
  <$> newIORef Map.empty
  <*> newIORef Set.empty
  <*> newIORef Map.empty

-- | Synchronous lookup. Returns cached data if available.
excGet :: ExperienceCache -> LLUUID -> IO (Maybe ExperienceData)
excGet exc uuid = Map.lookup uuid <$> readIORef (excCache exc)

-- | Async lookup with callback.
excGetAsync :: ExperienceCache -> LLUUID -> ExperienceCallback -> IO ()
excGetAsync exc uuid callback = do
  cached <- excGet exc uuid
  case cached of
    Just ed -> callback ed
    Nothing -> do
      modifyIORef' (excPendingQueue exc) (Set.insert uuid)
      modifyIORef' (excCallbacks exc) (Map.insertWith (++) uuid [callback])

-- | Insert experience data into the cache (fires pending callbacks).
excInsert :: ExperienceCache -> ExperienceData -> IO ()
excInsert exc ed = do
  let uuid = edExperienceID ed
  modifyIORef' (excCache exc) (Map.insert uuid ed)
  cbs <- readIORef (excCallbacks exc)
  case Map.lookup uuid cbs of
    Nothing -> pure ()
    Just callbacks -> do
      mapM_ (\cb -> cb ed) callbacks
      modifyIORef' (excCallbacks exc) (Map.delete uuid)
      modifyIORef' (excPendingQueue exc) (Set.delete uuid)

-- | Remove an experience from the cache.
excErase :: ExperienceCache -> LLUUID -> IO ()
excErase exc uuid = modifyIORef' (excCache exc) (Map.delete uuid)

-- | Queue an experience for fetch (adds to pending).
excFetch :: ExperienceCache -> LLUUID -> IO ()
excFetch exc uuid = modifyIORef' (excPendingQueue exc) (Set.insert uuid)

-- | Check if a fetch request is pending.
excIsRequestPending :: ExperienceCache -> LLUUID -> IO Bool
excIsRequestPending exc uuid = Set.member uuid <$> readIORef (excPendingQueue exc)

-- | Get count of cached experiences.
excGetCachedCount :: ExperienceCache -> IO Int
excGetCachedCount exc = Map.size <$> readIORef (excCache exc)

-- | Get count of pending requests.
excGetPendingCount :: ExperienceCache -> IO Int
excGetPendingCount exc = Set.size <$> readIORef (excPendingQueue exc)
