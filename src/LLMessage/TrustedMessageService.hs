-- | Trusted message service.
-- Replaces lltrustedmessageservice.h. Validates message sender trust.
module LLMessage.TrustedMessageService
  ( -- * Constants
    contextRemoteHost
  , contextRemotePort
    -- * Operations
  , validateTrustedSender
  ) where

import LLMessage.Host (LLHost, hostIsOk)

-- | Context key for remote host.
contextRemoteHost :: String
contextRemoteHost = "remote-host"

-- | Context key for remote port.
contextRemotePort :: String
contextRemotePort = "remote-port"

-- | Validate that a message sender is trusted.
-- In practice, checks that the sender's host is in the trusted circuit list.
validateTrustedSender :: LLHost -> [LLHost] -> Bool
validateTrustedSender sender trustedHosts =
  hostIsOk sender && sender `elem` trustedHosts
