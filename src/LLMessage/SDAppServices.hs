-- | LLSD app services registration.
-- Replaces llsdappservices.h.
module LLMessage.SDAppServices
  ( appServicePaths
  ) where

-- | The standard /app service paths registered by useServices().
appServicePaths :: [String]
appServicePaths =
  [ "/app/config"
  , "/app/config/runtime-override"
  , "/app/config/command-line"
  , "/app/config/specific"
  , "/app/config/general"
  , "/app/config/default"
  , "/app/config/live"
  ]
