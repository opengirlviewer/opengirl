-- | LLCoprocedureManager replacement — managed async coprocedure pools.
-- Replaces llcoproceduremanager.h. Provides named pools for queuing
-- and executing coroutine-like procedures (coprocedures).
module LLMessage.CoprocedureManager
  ( -- * Types
    CoprocedureManager(..)
  , CoProcedure
    -- * Construction
  , newCoprocedureManager
    -- * Operations
  , cpmEnqueue
  , cpmCountPending
  , cpmCountActive
  , cpmCount
    -- * Pool management
  , cpmInitializePool
  , cpmClosePool
  , cpmCloseAll
    -- * Pool info
  , CoprocedurePool(..)
    -- * Constants
  , defaultQueueSize
  ) where

import Data.IORef
import Data.Word (Word32)
import qualified Data.Map.Strict as Map

import LLCommon.UUID (LLUUID, nullUUID)

-- | A coprocedure — an async action identified by name.
type CoProcedure = LLUUID -> IO ()

-- | Per-pool state.
data CoprocedurePool = CoprocedurePool
  { cpName      :: !String
  , cpQueueSize :: !Word32
  , cpPending   :: !(IORef [(String, LLUUID, CoProcedure)])
  , cpActive    :: !(IORef Word32)
  }

-- | Default maximum queue size per pool.
defaultQueueSize :: Word32
defaultQueueSize = 5

-- | Create a new pool.
newPool :: String -> Word32 -> IO CoprocedurePool
newPool name qs = CoprocedurePool name qs
  <$> newIORef []
  <*> newIORef 0

-- | Coprocedure manager — manages named pools of coprocedures.
data CoprocedureManager = CoprocedureManager
  { cpmPools :: !(IORef (Map.Map String CoprocedurePool))
  }

-- | Create a new coprocedure manager.
newCoprocedureManager :: IO CoprocedureManager
newCoprocedureManager = CoprocedureManager <$> newIORef Map.empty

-- | Initialize a named pool.
cpmInitializePool :: CoprocedureManager -> String -> Word32 -> IO ()
cpmInitializePool cpm name qs = do
  pool <- newPool name qs
  modifyIORef' (cpmPools cpm) (Map.insert name pool)

-- | Enqueue a coprocedure in a named pool. Returns a UUID handle.
cpmEnqueue :: CoprocedureManager -> String -> String -> CoProcedure -> IO LLUUID
cpmEnqueue cpm poolName procName proc = do
  pools <- readIORef (cpmPools cpm)
  case Map.lookup poolName pools of
    Nothing -> do
      -- Auto-create pool
      cpmInitializePool cpm poolName defaultQueueSize
      cpmEnqueue cpm poolName procName proc
    Just pool -> do
      let handle = nullUUID  -- In real impl, would generate unique UUID
      modifyIORef' (cpPending pool) ((procName, handle, proc) :)
      pure handle

-- | Count pending coprocedures across all pools.
cpmCountPending :: CoprocedureManager -> IO Int
cpmCountPending cpm = do
  pools <- readIORef (cpmPools cpm)
  counts <- mapM (\p -> length <$> readIORef (cpPending p)) (Map.elems pools)
  pure (sum counts)

-- | Count active coprocedures across all pools.
cpmCountActive :: CoprocedureManager -> IO Word32
cpmCountActive cpm = do
  pools <- readIORef (cpmPools cpm)
  counts <- mapM (\p -> readIORef (cpActive p)) (Map.elems pools)
  pure (sum counts)

-- | Count total (pending + active) across all pools.
cpmCount :: CoprocedureManager -> IO Int
cpmCount cpm = do
  pending <- cpmCountPending cpm
  active <- cpmCountActive cpm
  pure (pending + fromIntegral active)

-- | Close a specific pool (clear its queue).
cpmClosePool :: CoprocedureManager -> String -> IO ()
cpmClosePool cpm name = do
  pools <- readIORef (cpmPools cpm)
  case Map.lookup name pools of
    Nothing -> pure ()
    Just pool -> do
      writeIORef (cpPending pool) []
      writeIORef (cpActive pool) 0

-- | Close all pools.
cpmCloseAll :: CoprocedureManager -> IO ()
cpmCloseAll cpm = do
  pools <- readIORef (cpmPools cpm)
  mapM_ (\p -> writeIORef (cpPending p) [] >> writeIORef (cpActive p) 0) (Map.elems pools)
