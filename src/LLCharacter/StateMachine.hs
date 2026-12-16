-- | Finite state machine types.
-- Replaces llstatemachine.h.
module LLCharacter.StateMachine
  ( FSMState(..)
  , FSMTransition(..)
  ) where

import Data.Word (Word32)

-- | State machine state with unique ID.
data FSMState = FSMState
  { fsmStateId   :: !Word32
  , fsmStateName :: !String
  } deriving (Show, Eq)

-- | State machine transition with unique ID.
data FSMTransition = FSMTransition
  { fsmTransId   :: !Word32
  , fsmTransName :: !String
  } deriving (Show, Eq)
