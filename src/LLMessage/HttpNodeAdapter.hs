-- | HTTP node adapter.
-- Replaces llhttpnodeadapter.h. Adapter between HTTP nodes and IO chains.
module LLMessage.HttpNodeAdapter
  ( HttpNodeAdapter(..)
  ) where

-- | Adapter that connects HTTP nodes to IO pipe chains.
data HttpNodeAdapter = HttpNodeAdapter
  deriving (Show, Eq)
