-- | HTTP LLSD request handler.
-- Replaces llhttpsdhandler.h.
module LLMessage.HttpSDHandler
  ( HttpSDHandler(..)
  ) where

-- | Base handler for HTTP LLSD requests.
data HttpSDHandler = HttpSDHandler
  deriving (Show, Eq)
