-- | Machine type enumeration and LLMachine record.
-- Replaces machine.h.
module LLMessage.Machine
  ( EMachineType(..)
  , pattern ADDRESS_STRING_SIZE
  , LLMachine(..)
  , defaultMachine
  ) where

import Data.Word (Word32)
import LLMessage.Host (LLHost, nullHost)

-- | Machine type enumeration.
data EMachineType
  = MT_NULL
  | MT_SIMULATOR
  | MT_VIEWER
  | MT_SPACE_SERVER
  | MT_OBJECT_REPOSITORY
  | MT_PROXY_MT  -- renamed to avoid collision with Proxy module
  | MT_EOF
  deriving (Show, Eq, Ord, Enum, Bounded)

pattern ADDRESS_STRING_SIZE :: Word32
pattern ADDRESS_STRING_SIZE = 12

-- | A machine descriptor.
data LLMachine = LLMachine
  { machineType    :: !EMachineType
  , machineHost    :: !LLHost
  , controlPort    :: !Int
  } deriving (Show, Eq)

-- | Default machine.
defaultMachine :: LLMachine
defaultMachine = LLMachine
  { machineType = MT_NULL
  , machineHost = nullHost
  , controlPort = 0
  }
