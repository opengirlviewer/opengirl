-- | LLCoreHttpUtil replacement — HTTP utility bridge between llmessage and llcorehttp.
-- Replaces llcorehttputil.h. Provides LLSD-aware HTTP helpers.
module LLMessage.CoroHttpUtil
  ( -- * LLSD HTTP convenience functions
    httpGetLLSD
  , httpPostLLSD
  , httpPutLLSD
  , httpDeleteLLSD
    -- * Response helpers
  , responseToLLSD
  , responseToString
  , isHttpInfoStatus
  , isHttpGoodStatus
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import LLCommon.LLSD (LLSD)
import LLCommon.LLSDSerialize (deserializeXML)
import LLCoreHttp.Types (HttpStatus(..), StatusType(..), isHttpSuccess)
import LLCoreHttp.Request (HttpContext)

-- | Check if status is informational (1xx).
isHttpInfoStatus :: HttpStatus -> Bool
isHttpInfoStatus (HttpStatus StatusHttp code _) = code >= 100 && code < 200
isHttpInfoStatus _ = False

-- | Check if status is good (2xx).
isHttpGoodStatus :: HttpStatus -> Bool
isHttpGoodStatus = isHttpSuccess

-- | Parse an HTTP response body as LLSD XML.
responseToLLSD :: ByteString -> Either String LLSD
responseToLLSD = deserializeXML

-- | Get response body as a String (UTF-8 decoded, best effort).
responseToString :: ByteString -> String
responseToString = map (toEnum . fromIntegral) . BS.unpack

-- | Perform an HTTP GET expecting LLSD response.
-- Stub — returns 501 until HTTP backend is connected.
httpGetLLSD :: HttpContext -> String -> IO (HttpStatus, Either String LLSD)
httpGetLLSD _ctx _url =
  pure (HttpStatus StatusLLCore 501 "stub", Left "HTTP backend not connected")

-- | Perform an HTTP POST with LLSD body.
-- Stub — returns 501 until HTTP backend is connected.
httpPostLLSD :: HttpContext -> String -> LLSD -> IO (HttpStatus, Either String LLSD)
httpPostLLSD _ctx _url _body =
  pure (HttpStatus StatusLLCore 501 "stub", Left "HTTP backend not connected")

-- | Perform an HTTP PUT with LLSD body.
-- Stub — returns 501 until HTTP backend is connected.
httpPutLLSD :: HttpContext -> String -> LLSD -> IO (HttpStatus, Either String LLSD)
httpPutLLSD _ctx _url _body =
  pure (HttpStatus StatusLLCore 501 "stub", Left "HTTP backend not connected")

-- | Perform an HTTP DELETE.
-- Stub — returns 501 until HTTP backend is connected.
httpDeleteLLSD :: HttpContext -> String -> IO (HttpStatus, Either String LLSD)
httpDeleteLLSD _ctx _url =
  pure (HttpStatus StatusLLCore 501 "stub", Left "HTTP backend not connected")
