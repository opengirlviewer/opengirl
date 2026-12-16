-- | Service URL builder with RUSS format string substitution.
-- Replaces llservicebuilder.h.
module LLMessage.ServiceBuilder
  ( ServiceBuilder(..)
  , newServiceBuilder
  , sbBuildServiceURI
  , russFormat
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map

-- | Service builder that maps service names to URL templates.
data ServiceBuilder = ServiceBuilder
  { sbServiceMap :: !(IORef (Map.Map String String))
  }

-- | Create a new service builder.
newServiceBuilder :: IO ServiceBuilder
newServiceBuilder = ServiceBuilder <$> newIORef Map.empty

-- | Build a service URI by name.
sbBuildServiceURI :: ServiceBuilder -> String -> IO (Maybe String)
sbBuildServiceURI sb name = Map.lookup name <$> readIORef (sbServiceMap sb)

-- | Simple RUSS format: replace {key} with values from the map.
russFormat :: String -> Map.Map String String -> String
russFormat [] _ = []
russFormat ('{':rest) ctx =
  case break (== '}') rest of
    (key, '}':after) ->
      case Map.lookup key ctx of
        Just val -> val ++ russFormat after ctx
        Nothing  -> '{' : key ++ "}" ++ russFormat after ctx
    _ -> '{' : russFormat rest ctx
russFormat (c:rest) ctx = c : russFormat rest ctx
