-- | LLCacheName replacement — legacy name cache (agent + group names by UUID).
-- Replaces llcachename.h. Caches first/last names and group names,
-- with callback notification for async lookups.
module LLMessage.CacheName
  ( -- * Types
    CacheName(..)
  , CacheNameCallback
    -- * Construction
  , newCacheName
    -- * Lookups
  , cnGetFullName
  , cnGetGroupName
  , cnGetUUID
    -- * Cache manipulation
  , cnInsertName
  , cnInsertGroupName
  , cnClear
  , cnGetSize
    -- * Name formatting
  , buildFullName
  , buildUsername
  , buildLegacyName
  , cleanFullName
  ) where

import Data.IORef
import Data.Char (toLower)
import qualified Data.Map.Strict as Map

import LLCommon.UUID (LLUUID)

-- | Callback for async name lookups: (uuid, name, is_group).
type CacheNameCallback = LLUUID -> String -> Bool -> IO ()

-- | Cache entry — agent or group name.
data CacheEntry = CacheEntry
  { ceFirstName :: !String
  , ceLastName  :: !String
  , ceIsGroup   :: !Bool
  } deriving (Show, Eq)

-- | Legacy name cache.
data CacheName = CacheName
  { cnCache     :: !(IORef (Map.Map LLUUID CacheEntry))
  , cnObservers :: !(IORef [CacheNameCallback])
  }

-- | Create a new empty name cache.
newCacheName :: IO CacheName
newCacheName = CacheName
  <$> newIORef Map.empty
  <*> newIORef []

-- | Look up a full name by UUID. Returns Nothing if not cached.
cnGetFullName :: CacheName -> LLUUID -> IO (Maybe String)
cnGetFullName cn uuid = do
  cache <- readIORef (cnCache cn)
  pure $ case Map.lookup uuid cache of
    Nothing -> Nothing
    Just ce
      | ceIsGroup ce -> Nothing  -- Not an agent
      | otherwise    -> Just (buildFullName (ceFirstName ce) (ceLastName ce))

-- | Look up a group name by UUID.
cnGetGroupName :: CacheName -> LLUUID -> IO (Maybe String)
cnGetGroupName cn uuid = do
  cache <- readIORef (cnCache cn)
  pure $ case Map.lookup uuid cache of
    Nothing -> Nothing
    Just ce
      | ceIsGroup ce -> Just (ceFirstName ce)
      | otherwise    -> Nothing

-- | Reverse lookup: find UUID by first+last name.
cnGetUUID :: CacheName -> String -> String -> IO (Maybe LLUUID)
cnGetUUID cn first lastN = do
  cache <- readIORef (cnCache cn)
  let matches = [ uuid | (uuid, ce) <- Map.toList cache
                , ceFirstName ce == first && ceLastName ce == lastN && not (ceIsGroup ce) ]
  pure $ case matches of
    (x:_) -> Just x
    []    -> Nothing

-- | Insert an agent name into the cache.
cnInsertName :: CacheName -> LLUUID -> String -> String -> IO ()
cnInsertName cn uuid first lastN = do
  let entry = CacheEntry first lastN False
  modifyIORef' (cnCache cn) (Map.insert uuid entry)
  -- Notify observers
  obs <- readIORef (cnObservers cn)
  let fullName = buildFullName first lastN
  mapM_ (\cb -> cb uuid fullName False) obs

-- | Insert a group name into the cache.
cnInsertGroupName :: CacheName -> LLUUID -> String -> IO ()
cnInsertGroupName cn uuid name = do
  let entry = CacheEntry name "" True
  modifyIORef' (cnCache cn) (Map.insert uuid entry)
  obs <- readIORef (cnObservers cn)
  mapM_ (\cb -> cb uuid name True) obs

-- | Clear the entire cache.
cnClear :: CacheName -> IO ()
cnClear cn = writeIORef (cnCache cn) Map.empty

-- | Get the number of cached entries.
cnGetSize :: CacheName -> IO Int
cnGetSize cn = Map.size <$> readIORef (cnCache cn)

-- ============================================================
-- Name formatting utilities (pure)
-- ============================================================

-- | Build a full name from first and last.
-- Omits "Resident" as last name (SL convention).
buildFullName :: String -> String -> String
buildFullName first lastN
  | lastN == "Resident" || null lastN = first
  | otherwise = first ++ " " ++ lastN

-- | Build a username from a display name (lowercase, dot-separated).
buildUsername :: String -> String
buildUsername name =
  let parts = words name
  in case parts of
    [f]    -> map toLower f
    [f, l] | l == "Resident" -> map toLower f
           | otherwise       -> map toLower f ++ "." ++ map toLower l
    _      -> map toLower (filter (/= ' ') name)

-- | Build a legacy name from a username (capitalize, space-separated).
buildLegacyName :: String -> String
buildLegacyName name =
  let parts = splitOn '.' name
  in case parts of
    [f]    -> capitalize f ++ " Resident"
    [f, l] -> capitalize f ++ " " ++ capitalize l
    _      -> name
  where
    capitalize []     = []
    capitalize (c:cs) = toUpper c : cs
    toUpper c
      | c >= 'a' && c <= 'z' = toEnum (fromEnum c - 32)
      | otherwise = c
    splitOn _ [] = [""]
    splitOn d (c:cs)
      | c == d    = "" : splitOn d cs
      | otherwise = case splitOn d cs of
          (h:t) -> (c:h) : t
          []    -> [c:[]]  -- Can't happen, splitOn always returns non-empty

-- | Clean a full name (trim whitespace, normalize).
cleanFullName :: String -> String
cleanFullName = unwords . words
