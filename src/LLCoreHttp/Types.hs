-- | Core types for llcorehttp replacement.
-- HttpStatus, HttpMethod, handles, and status utilities.
module LLCoreHttp.Types
  ( -- * HTTP Method
    HttpMethod(..)
  , httpMethodString
    -- * HTTP Status
  , HttpStatus(..)
  , StatusType(..)
  , httpStatusOk
  , httpStatusFromCode
  , isHttpSuccess
  , isHttpRetryable
  , httpStatusToString
    -- * Handles and IDs
  , HttpHandle
  , PolicyId
  , defaultPolicyId
  ) where

import Data.Word (Word64)

-- | HTTP request method.
data HttpMethod
  = HttpGet
  | HttpPost
  | HttpPut
  | HttpDelete
  | HttpPatch
  | HttpCopy
  | HttpMove
  | HttpHead
  deriving (Eq, Show, Enum, Bounded)

httpMethodString :: HttpMethod -> String
httpMethodString HttpGet    = "GET"
httpMethodString HttpPost   = "POST"
httpMethodString HttpPut    = "PUT"
httpMethodString HttpDelete = "DELETE"
httpMethodString HttpPatch  = "PATCH"
httpMethodString HttpCopy   = "COPY"
httpMethodString HttpMove   = "MOVE"
httpMethodString HttpHead   = "HEAD"

-- | Category of error/status.
data StatusType
  = StatusHttp       -- ^ Standard HTTP status code
  | StatusCurlEasy   -- ^ libcurl easy handle error (mapped from http-client exceptions)
  | StatusCurlMulti  -- ^ libcurl multi handle error
  | StatusLLCore     -- ^ Internal library error
  deriving (Eq, Show, Enum, Bounded)

-- | HTTP status encapsulation, matching C++ LLCore::HttpStatus.
data HttpStatus = HttpStatus
  { hsType    :: !StatusType
  , hsStatus  :: !Int
  , hsMessage :: !String
  } deriving (Show, Eq)

type HttpHandle = Word64
type PolicyId = Word64

defaultPolicyId :: PolicyId
defaultPolicyId = 0

-- | Construct a successful HTTP 200 status.
httpStatusOk :: HttpStatus
httpStatusOk = HttpStatus StatusHttp 200 "OK"

-- | Construct an HttpStatus from an HTTP status code.
httpStatusFromCode :: Int -> HttpStatus
httpStatusFromCode code = HttpStatus StatusHttp code (describeCode code)

-- | Check if status represents HTTP success (2xx).
isHttpSuccess :: HttpStatus -> Bool
isHttpSuccess hs = hsType hs == StatusHttp && hsStatus hs >= 200 && hsStatus hs < 300

-- | Check if status represents a retryable error.
isHttpRetryable :: HttpStatus -> Bool
isHttpRetryable hs = hsType hs == StatusHttp
  && hsStatus hs `elem` [429, 500, 502, 503]

httpStatusToString :: HttpStatus -> String
httpStatusToString hs =
  show (hsType hs) ++ " " ++ show (hsStatus hs) ++ " " ++ hsMessage hs

describeCode :: Int -> String
describeCode 200 = "OK"
describeCode 201 = "Created"
describeCode 204 = "No Content"
describeCode 206 = "Partial Content"
describeCode 301 = "Moved Permanently"
describeCode 302 = "Found"
describeCode 304 = "Not Modified"
describeCode 400 = "Bad Request"
describeCode 401 = "Unauthorized"
describeCode 403 = "Forbidden"
describeCode 404 = "Not Found"
describeCode 405 = "Method Not Allowed"
describeCode 408 = "Request Timeout"
describeCode 409 = "Conflict"
describeCode 429 = "Too Many Requests"
describeCode 499 = "Internal Error"
describeCode 500 = "Internal Server Error"
describeCode 502 = "Bad Gateway"
describeCode 503 = "Service Unavailable"
describeCode 504 = "Gateway Timeout"
describeCode _   = ""
