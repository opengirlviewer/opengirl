-- | Chain I/O factory interface.
-- Replaces llchainio.h. Abstract chain factory for constructing IO chains.
module LLMessage.ChainIO
  ( ChainIOFactory(..)
  ) where

-- | Abstract chain IO factory. Builds IO processing chains.
class ChainIOFactory a where
  -- | Build a chain. Returns True on success.
  buildChain :: a -> IO Bool
