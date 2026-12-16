-- | Pump IO types.
-- Replaces llpumpio.h. The pump drives IO chains.
module LLMessage.PumpIO
  ( PumpIOState(..)
  , pattern PUMP_IO_DEFAULT_POLL_TIME
  , pattern PUMP_IO_DEFAULT_EXPIRE_TIME
  ) where

-- | Pump IO state enum.
data PumpIOState
  = PUMP_IO_RUNNING
  | PUMP_IO_DONE
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Default poll time in seconds.
pattern PUMP_IO_DEFAULT_POLL_TIME :: Float
pattern PUMP_IO_DEFAULT_POLL_TIME = 0.01

-- | Default chain expire time in seconds.
pattern PUMP_IO_DEFAULT_EXPIRE_TIME :: Float
pattern PUMP_IO_DEFAULT_EXPIRE_TIME = 30.0
