-- | HTTP request options, replacing LLCore::HttpOptions.
-- Configuration for timeout, retries, SSL, and other request behavior.
module LLCoreHttp.Options
  ( HttpOptions(..)
  , defaultHttpOptions
  ) where

-- | Request configuration options.
data HttpOptions = HttpOptions
  { optTimeout         :: !Int      -- ^ Connection timeout in seconds (0 = default)
  , optTransferTimeout :: !Int      -- ^ Transfer timeout in seconds (0 = default)
  , optRetries         :: !Int      -- ^ Maximum retry count
  , optMinBackoff      :: !Int      -- ^ Minimum retry backoff in seconds
  , optMaxBackoff      :: !Int      -- ^ Maximum retry backoff in seconds
  , optUseRetryAfter   :: !Bool     -- ^ Honor Retry-After header
  , optFollowRedirects :: !Bool     -- ^ Follow HTTP redirects
  , optSSLVerifyPeer   :: !Bool     -- ^ Verify SSL peer certificate
  , optSSLVerifyHost   :: !Bool     -- ^ Verify SSL hostname
  , optDNSCacheTimeout :: !Int      -- ^ DNS cache timeout in seconds (-1 = forever)
  , optWantHeaders     :: !Bool     -- ^ Include response headers
  , optHeadersOnly     :: !Bool     -- ^ HEAD-like: don't download body
  , optTrace           :: !Int      -- ^ Trace level (0 = none)
  } deriving (Show, Eq)

-- | Default options matching C++ HttpOptions defaults.
defaultHttpOptions :: HttpOptions
defaultHttpOptions = HttpOptions
  { optTimeout         = 0
  , optTransferTimeout = 0
  , optRetries         = 5
  , optMinBackoff      = 1
  , optMaxBackoff      = 5
  , optUseRetryAfter   = True
  , optFollowRedirects = True
  , optSSLVerifyPeer   = True
  , optSSLVerifyHost   = True
  , optDNSCacheTimeout = -1
  , optWantHeaders     = False
  , optHeadersOnly     = False
  , optTrace           = 0
  }
