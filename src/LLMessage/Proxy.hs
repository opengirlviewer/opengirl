{-# LANGUAGE PatternSynonyms #-}
-- | SOCKS5 and HTTP proxy support.
-- Replaces llproxy.h. Manages proxy configuration for UDP and HTTP connections.
module LLMessage.Proxy
  ( -- * Proxy types
    ProxyType(..)
    -- * SOCKS auth types
  , SocksAuthType(..)
    -- * Proxy config
  , ProxyConfig(..)
  , defaultProxyConfig
    -- * Status
  , ProxyStatus(..)
  ) where

import Data.Word (Word16)
import LLMessage.Host (LLHost, nullHost)

-- | Type of proxy to use.
data ProxyType
  = LLPROXY_NONE
  | LLPROXY_SOCKS
  | LLPROXY_HTTP
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | SOCKS5 authentication methods.
data SocksAuthType
  = SOCKS_AUTH_NONE
  | SOCKS_AUTH_PASSWORD
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Proxy status.
data ProxyStatus
  = SOCKS_OK
  | SOCKS_CONNECT
  | SOCKS_NOT_PERMITTED
  | SOCKS_NOT_ACCEPTABLE
  | SOCKS_AUTH_FAIL
  | SOCKS_UDP_FWD_NOT_GRANTED
  | SOCKS_HOST_CONNECT_FAILED
  | SOCKS_INVALID_HOST
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Proxy configuration.
data ProxyConfig = ProxyConfig
  { pcProxyType    :: !ProxyType
  , pcProxyHost    :: !LLHost
  , pcAuthType     :: !SocksAuthType
  , pcUsername      :: !String
  , pcPassword      :: !String
  , pcHttpProxyHost :: !String
  , pcHttpProxyPort :: !Word16
  } deriving (Show, Eq)

-- | Default proxy configuration (no proxy).
defaultProxyConfig :: ProxyConfig
defaultProxyConfig = ProxyConfig
  { pcProxyType = LLPROXY_NONE
  , pcProxyHost = nullHost
  , pcAuthType = SOCKS_AUTH_NONE
  , pcUsername = ""
  , pcPassword = ""
  , pcHttpProxyHost = ""
  , pcHttpProxyPort = 0
  }
