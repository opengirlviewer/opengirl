-- | Service base class for protocol chain factories.
-- Replaces llservice.h.
module LLMessage.Service
  ( ServiceRegistry
  , newServiceRegistry
  , registerService
  , activateService
  , discardService
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map

-- | Registry mapping service names to activation flags.
type ServiceRegistry = IORef (Map.Map String Bool)

-- | Create a new empty service registry.
newServiceRegistry :: IO ServiceRegistry
newServiceRegistry = newIORef Map.empty

-- | Register a service by name.
registerService :: ServiceRegistry -> String -> IO Bool
registerService reg name = do
  m <- readIORef reg
  if Map.member name m
    then pure False
    else do
      writeIORef reg (Map.insert name True m)
      pure True

-- | Activate a service by name. Returns True if found.
activateService :: ServiceRegistry -> String -> IO Bool
activateService reg name = Map.member name <$> readIORef reg

-- | Discard a service by name. Returns True if it existed.
discardService :: ServiceRegistry -> String -> IO Bool
discardService reg name = do
  m <- readIORef reg
  if Map.member name m
    then do
      writeIORef reg (Map.delete name m)
      pure True
    else pure False
