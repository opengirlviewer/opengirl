-- | HTTP header management, replacing LLCore::HttpHeaders.
-- Ordered list of name/value pairs with case-insensitive lookup.
module LLCoreHttp.Headers
  ( HttpHeaders
  , emptyHeaders
  , appendHeader
  , findHeader
  , removeHeader
  , headersToList
  , headersFromList
  , headersSize
  ) where

import Data.Char (toLower)

-- | Ordered list of HTTP headers (name/value pairs).
-- Names are case-insensitive for lookup but preserve original case.
newtype HttpHeaders = HttpHeaders { unHeaders :: [(String, String)] }
  deriving (Show, Eq)

emptyHeaders :: HttpHeaders
emptyHeaders = HttpHeaders []

-- | Append a header. Duplicate names are allowed (matching HTTP semantics).
appendHeader :: HttpHeaders -> String -> String -> HttpHeaders
appendHeader (HttpHeaders hs) name value = HttpHeaders (hs ++ [(name, value)])

-- | Find the first header value matching the name (case-insensitive).
findHeader :: HttpHeaders -> String -> Maybe String
findHeader (HttpHeaders hs) name =
  let nameL = map toLower name
  in case filter (\(n, _) -> map toLower n == nameL) hs of
    ((_, v):_) -> Just v
    []         -> Nothing

-- | Remove all headers matching the name (case-insensitive).
removeHeader :: HttpHeaders -> String -> HttpHeaders
removeHeader (HttpHeaders hs) name =
  let nameL = map toLower name
  in HttpHeaders (filter (\(n, _) -> map toLower n /= nameL) hs)

headersToList :: HttpHeaders -> [(String, String)]
headersToList = unHeaders

headersFromList :: [(String, String)] -> HttpHeaders
headersFromList = HttpHeaders

headersSize :: HttpHeaders -> Int
headersSize (HttpHeaders hs) = length hs
