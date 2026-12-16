-- | User operation tracking for message-based transactions.
-- Replaces lluseroperation.h. Used for L$ transactions etc.
module LLMessage.UserOperation
  ( -- * Types
    UserOperation(..)
  , newUserOperation
    -- * Manager
  , UserOperationMgr(..)
  , newUserOperationMgr
  , uomAddOperation
  , uomFindOperation
  , uomDeleteOperation
  , uomDeleteExpired
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map

import LLCommon.UUID (LLUUID)

-- | A user operation (transaction).
data UserOperation = UserOperation
  { uoAgentID       :: !LLUUID
  , uoTransactionID :: !LLUUID
  , uoNoExpire      :: !Bool
  , uoCreateTime    :: !Double  -- seconds
  , uoTimeout       :: !Double  -- seconds until expiry
  } deriving (Show, Eq)

-- | Create a new user operation.
newUserOperation :: LLUUID -> LLUUID -> Double -> UserOperation
newUserOperation agentID txnID now = UserOperation
  { uoAgentID = agentID
  , uoTransactionID = txnID
  , uoNoExpire = False
  , uoCreateTime = now
  , uoTimeout = 300.0  -- 5 minute default
  }

-- | User operation manager.
data UserOperationMgr = UserOperationMgr
  { uomOperations :: !(IORef (Map.Map LLUUID UserOperation))
  }

-- | Create a new user operation manager.
newUserOperationMgr :: IO UserOperationMgr
newUserOperationMgr = UserOperationMgr <$> newIORef Map.empty

-- | Add an operation.
uomAddOperation :: UserOperationMgr -> UserOperation -> IO ()
uomAddOperation mgr op =
  modifyIORef' (uomOperations mgr) (Map.insert (uoTransactionID op) op)

-- | Find an operation by transaction ID.
uomFindOperation :: UserOperationMgr -> LLUUID -> IO (Maybe UserOperation)
uomFindOperation mgr txnID = Map.lookup txnID <$> readIORef (uomOperations mgr)

-- | Delete an operation by transaction ID.
uomDeleteOperation :: UserOperationMgr -> LLUUID -> IO Bool
uomDeleteOperation mgr txnID = do
  ops <- readIORef (uomOperations mgr)
  if Map.member txnID ops
    then do
      writeIORef (uomOperations mgr) (Map.delete txnID ops)
      pure True
    else pure False

-- | Delete all expired operations.
uomDeleteExpired :: UserOperationMgr -> Double -> IO Int
uomDeleteExpired mgr currentTime = do
  ops <- readIORef (uomOperations mgr)
  let (expired, active) = Map.partition isExpired ops
      isExpired op = not (uoNoExpire op) &&
                     (currentTime - uoCreateTime op) > uoTimeout op
  writeIORef (uomOperations mgr) active
  pure (Map.size expired)
