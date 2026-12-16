-- | LLDispatcher replacement — generic keyed message dispatch.
-- Used for region-to-viewer generic messages (EstateOwnerMessage, etc.).
module LLMessage.Dispatcher
  ( Dispatcher
  , DispatchHandler
  , newDispatcher
  , addHandler
  , removeHandler
  , dispatch
  , isHandlerPresent
  , getAllHandlerNames
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map

import LLCommon.UUID (LLUUID)

-- | A dispatch handler takes: dispatcher ref, method key, invoice UUID,
-- and a list of string parameters. Returns True if handled.
type DispatchHandler = String -> LLUUID -> [String] -> IO Bool

-- | Keyed message dispatcher.
newtype Dispatcher = Dispatcher (IORef (Map.Map String DispatchHandler))

-- | Create an empty dispatcher.
newDispatcher :: IO Dispatcher
newDispatcher = Dispatcher <$> newIORef Map.empty

-- | Register a handler for a key. Returns the previous handler if any.
addHandler :: Dispatcher -> String -> DispatchHandler -> IO (Maybe DispatchHandler)
addHandler (Dispatcher ref) key handler = do
  m <- readIORef ref
  let old = Map.lookup key m
  writeIORef ref (Map.insert key handler m)
  pure old

-- | Remove a handler.
removeHandler :: Dispatcher -> String -> IO ()
removeHandler (Dispatcher ref) key =
  modifyIORef' ref (Map.delete key)

-- | Dispatch a message. Returns True if a handler was found and it returned True.
dispatch :: Dispatcher -> String -> LLUUID -> [String] -> IO Bool
dispatch (Dispatcher ref) key invoice params = do
  m <- readIORef ref
  case Map.lookup key m of
    Nothing -> pure False
    Just handler -> handler key invoice params

-- | Check if a handler is registered for a key.
isHandlerPresent :: Dispatcher -> String -> IO Bool
isHandlerPresent (Dispatcher ref) key =
  Map.member key <$> readIORef ref

-- | Get all registered handler names.
getAllHandlerNames :: Dispatcher -> IO [String]
getAllHandlerNames (Dispatcher ref) =
  Map.keys <$> readIORef ref
