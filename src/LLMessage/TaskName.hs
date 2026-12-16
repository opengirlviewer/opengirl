{-# LANGUAGE PatternSynonyms #-}
-- | Task name enumeration.
-- Replaces lltaskname.h. Current valid task types in SL.
module LLMessage.TaskName
  ( ELLTaskName(..)
  ) where

import Data.Int (Int32)

-- | Task name — identifies entity types in the simulation.
data ELLTaskName
  = LLTASK_NULL         -- ^ 0: Not a valid task
  | LLTASK_AGENT        -- ^ 1: Player's agent
  | LLTASK_CHILD_AGENT  -- ^ 2: Child agent in adjacent region
  | LLTASK_TREE         -- ^ 5: A tree
  | LLTASK_GRASS        -- ^ 11: Grass
  | LLTASK_PSYS         -- ^ 12: Particle system test
  | LLTASK_PRIMITIVE    -- ^ 16: A primitive
  | LLTASK_TREE_NEW     -- ^ 18: New-style tree
  deriving (Show, Eq, Ord, Bounded)

-- Manual Enum instance to match C++ values (sparse enum with gaps)
instance Enum ELLTaskName where
  fromEnum LLTASK_NULL        = 0
  fromEnum LLTASK_AGENT       = 1
  fromEnum LLTASK_CHILD_AGENT = 2
  fromEnum LLTASK_TREE        = 5
  fromEnum LLTASK_GRASS       = 11
  fromEnum LLTASK_PSYS        = 12
  fromEnum LLTASK_PRIMITIVE   = 16
  fromEnum LLTASK_TREE_NEW    = 18

  toEnum 0  = LLTASK_NULL
  toEnum 1  = LLTASK_AGENT
  toEnum 2  = LLTASK_CHILD_AGENT
  toEnum 5  = LLTASK_TREE
  toEnum 11 = LLTASK_GRASS
  toEnum 12 = LLTASK_PSYS
  toEnum 16 = LLTASK_PRIMITIVE
  toEnum 18 = LLTASK_TREE_NEW
  toEnum n  = error $ "Invalid ELLTaskName: " ++ show n
