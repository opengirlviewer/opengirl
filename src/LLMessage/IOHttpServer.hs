-- | IO HTTP server types.
-- Replaces lliohttpserver.h.
module LLMessage.IOHttpServer
  ( IOHttpServer(..)
  , pattern DEFAULT_HTTP_TIMEOUT
  ) where

-- | An IO-pipe-based HTTP server.
data IOHttpServer = IOHttpServer
  deriving (Show, Eq)

-- | Default HTTP connection timeout in seconds.
pattern DEFAULT_HTTP_TIMEOUT :: Float
pattern DEFAULT_HTTP_TIMEOUT = 30.0
