-- | HTTP node tree for REST services.
-- Replaces llhttpnode.h.
module LLMessage.HttpNode
  ( -- * Context constants
    contextHeaders
  , contextPath
  , contextQueryString
  , contextRequest
  , contextResponse
  , contextVerb
  , contextWildcard
  ) where

-- | Context key for headers.
contextHeaders :: String
contextHeaders = "headers"

-- | Context key for path.
contextPath :: String
contextPath = "path"

-- | Context key for query string.
contextQueryString :: String
contextQueryString = "query-string"

-- | Context key for request.
contextRequest :: String
contextRequest = "request"

-- | Context key for response.
contextResponse :: String
contextResponse = "response"

-- | Context key for verb.
contextVerb :: String
contextVerb = "verb"

-- | Context key for wildcard.
contextWildcard :: String
contextWildcard = "wildcard"
