-- | LLSD-based HTTP server.
-- Replaces llsdhttpserver.h.
module LLMessage.SDHttpServer
  ( SDHttpServer(..)
  ) where

-- | LLSD HTTP server that dispatches to HTTP nodes.
data SDHttpServer = SDHttpServer
  deriving (Show, Eq)
