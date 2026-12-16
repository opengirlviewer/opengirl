{-# LANGUAGE PatternSynonyms #-}
-- | HTTP constants matching Firestorm's llhttpconstants.h.
-- Status codes, header names, content types, and HTTP verb strings.
module LLCoreHttp.Constants
  ( -- * HTTP status codes
    pattern HTTP_OK, pattern HTTP_CREATED, pattern HTTP_NO_CONTENT
  , pattern HTTP_PARTIAL_CONTENT, pattern HTTP_MOVED_PERMANENTLY
  , pattern HTTP_FOUND, pattern HTTP_NOT_MODIFIED
  , pattern HTTP_BAD_REQUEST, pattern HTTP_UNAUTHORIZED
  , pattern HTTP_FORBIDDEN, pattern HTTP_NOT_FOUND
  , pattern HTTP_METHOD_NOT_ALLOWED, pattern HTTP_REQUEST_TIMEOUT
  , pattern HTTP_CONFLICT, pattern HTTP_GONE
  , pattern HTTP_LENGTH_REQUIRED, pattern HTTP_REQUEST_ENTITY_TOO_LARGE
  , pattern HTTP_TOO_MANY_REQUESTS
  , pattern HTTP_INTERNAL_ERROR, pattern HTTP_INTERNAL_SERVER_ERROR
  , pattern HTTP_BAD_GATEWAY, pattern HTTP_SERVICE_UNAVAILABLE
  , pattern HTTP_GATEWAY_TIMEOUT
    -- * HTTP verb strings
  , pattern HTTP_VERB_GET, pattern HTTP_VERB_POST
  , pattern HTTP_VERB_PUT, pattern HTTP_VERB_DELETE
  , pattern HTTP_VERB_PATCH, pattern HTTP_VERB_COPY
  , pattern HTTP_VERB_MOVE, pattern HTTP_VERB_HEAD
    -- * Outgoing header names
  , httpOutHeaderAccept
  , httpOutHeaderAcceptCharset
  , httpOutHeaderAcceptEncoding
  , httpOutHeaderAcceptLanguage
  , httpOutHeaderAcceptRanges
  , httpOutHeaderAge
  , httpOutHeaderAllow
  , httpOutHeaderAuthorization
  , httpOutHeaderCacheControl
  , httpOutHeaderConnection
  , httpOutHeaderContentEncoding
  , httpOutHeaderContentLanguage
  , httpOutHeaderContentLength
  , httpOutHeaderContentLocation
  , httpOutHeaderContentMD5
  , httpOutHeaderContentRange
  , httpOutHeaderContentType
  , httpOutHeaderCookie
  , httpOutHeaderDestination
  , httpOutHeaderExpect
  , httpOutHeaderFrom
  , httpOutHeaderHost
  , httpOutHeaderIfMatch
  , httpOutHeaderIfModifiedSince
  , httpOutHeaderIfNoneMatch
  , httpOutHeaderIfRange
  , httpOutHeaderIfUnmodifiedSince
  , httpOutHeaderKeepAlive
  , httpOutHeaderPragma
  , httpOutHeaderProxyAuthenticate
  , httpOutHeaderProxyAuthorization
  , httpOutHeaderRange
  , httpOutHeaderReferer
  , httpOutHeaderRetryAfter
  , httpOutHeaderTE
  , httpOutHeaderTransferEncoding
  , httpOutHeaderUserAgent
    -- * Incoming header names
  , httpInHeaderContentType
  , httpInHeaderContentLength
  , httpInHeaderLocation
  , httpInHeaderRetryAfter
  , httpInHeaderContentRange
  , httpInHeaderAcceptRanges
    -- * Content types
  , httpContentLLSDXml
  , httpContentOctetStream
  , httpContentVndLLSDXml
  , httpContentXml
  , httpContentJSON
  , httpContentTextPlain
  , httpContentTextHTML
  , httpContentTextXml
  , httpContentFormUrlEncoded
  , httpContentMultipartFormData
  ) where

import Data.Int (Int32)

-- ============================================================
-- HTTP status codes
-- ============================================================

pattern HTTP_OK                    :: Int32
pattern HTTP_OK                    = 200
pattern HTTP_CREATED               :: Int32
pattern HTTP_CREATED               = 201
pattern HTTP_NO_CONTENT            :: Int32
pattern HTTP_NO_CONTENT            = 204
pattern HTTP_PARTIAL_CONTENT       :: Int32
pattern HTTP_PARTIAL_CONTENT       = 206
pattern HTTP_MOVED_PERMANENTLY     :: Int32
pattern HTTP_MOVED_PERMANENTLY     = 301
pattern HTTP_FOUND                 :: Int32
pattern HTTP_FOUND                 = 302
pattern HTTP_NOT_MODIFIED          :: Int32
pattern HTTP_NOT_MODIFIED          = 304
pattern HTTP_BAD_REQUEST           :: Int32
pattern HTTP_BAD_REQUEST           = 400
pattern HTTP_UNAUTHORIZED          :: Int32
pattern HTTP_UNAUTHORIZED          = 401
pattern HTTP_FORBIDDEN             :: Int32
pattern HTTP_FORBIDDEN             = 403
pattern HTTP_NOT_FOUND             :: Int32
pattern HTTP_NOT_FOUND             = 404
pattern HTTP_METHOD_NOT_ALLOWED    :: Int32
pattern HTTP_METHOD_NOT_ALLOWED    = 405
pattern HTTP_REQUEST_TIMEOUT       :: Int32
pattern HTTP_REQUEST_TIMEOUT       = 408
pattern HTTP_CONFLICT              :: Int32
pattern HTTP_CONFLICT              = 409
pattern HTTP_GONE                  :: Int32
pattern HTTP_GONE                  = 410
pattern HTTP_LENGTH_REQUIRED       :: Int32
pattern HTTP_LENGTH_REQUIRED       = 411
pattern HTTP_REQUEST_ENTITY_TOO_LARGE :: Int32
pattern HTTP_REQUEST_ENTITY_TOO_LARGE = 413
pattern HTTP_TOO_MANY_REQUESTS     :: Int32
pattern HTTP_TOO_MANY_REQUESTS     = 429
pattern HTTP_INTERNAL_ERROR        :: Int32
pattern HTTP_INTERNAL_ERROR        = 499
pattern HTTP_INTERNAL_SERVER_ERROR :: Int32
pattern HTTP_INTERNAL_SERVER_ERROR = 500
pattern HTTP_BAD_GATEWAY           :: Int32
pattern HTTP_BAD_GATEWAY           = 502
pattern HTTP_SERVICE_UNAVAILABLE   :: Int32
pattern HTTP_SERVICE_UNAVAILABLE   = 503
pattern HTTP_GATEWAY_TIMEOUT       :: Int32
pattern HTTP_GATEWAY_TIMEOUT       = 504

-- ============================================================
-- HTTP verb strings
-- ============================================================

pattern HTTP_VERB_GET    :: String
pattern HTTP_VERB_GET    = "GET"
pattern HTTP_VERB_POST   :: String
pattern HTTP_VERB_POST   = "POST"
pattern HTTP_VERB_PUT    :: String
pattern HTTP_VERB_PUT    = "PUT"
pattern HTTP_VERB_DELETE :: String
pattern HTTP_VERB_DELETE = "DELETE"
pattern HTTP_VERB_PATCH  :: String
pattern HTTP_VERB_PATCH  = "PATCH"
pattern HTTP_VERB_COPY   :: String
pattern HTTP_VERB_COPY   = "COPY"
pattern HTTP_VERB_MOVE   :: String
pattern HTTP_VERB_MOVE   = "MOVE"
pattern HTTP_VERB_HEAD   :: String
pattern HTTP_VERB_HEAD   = "HEAD"

-- ============================================================
-- Outgoing header names (matching HTTP_OUT_HEADER_* from C++)
-- ============================================================

httpOutHeaderAccept, httpOutHeaderAcceptCharset, httpOutHeaderAcceptEncoding :: String
httpOutHeaderAcceptLanguage, httpOutHeaderAcceptRanges, httpOutHeaderAge :: String
httpOutHeaderAllow, httpOutHeaderAuthorization, httpOutHeaderCacheControl :: String
httpOutHeaderConnection, httpOutHeaderContentEncoding, httpOutHeaderContentLanguage :: String
httpOutHeaderContentLength, httpOutHeaderContentLocation, httpOutHeaderContentMD5 :: String
httpOutHeaderContentRange, httpOutHeaderContentType, httpOutHeaderCookie :: String
httpOutHeaderDestination, httpOutHeaderExpect, httpOutHeaderFrom :: String
httpOutHeaderHost, httpOutHeaderIfMatch, httpOutHeaderIfModifiedSince :: String
httpOutHeaderIfNoneMatch, httpOutHeaderIfRange, httpOutHeaderIfUnmodifiedSince :: String
httpOutHeaderKeepAlive, httpOutHeaderPragma, httpOutHeaderProxyAuthenticate :: String
httpOutHeaderProxyAuthorization, httpOutHeaderRange, httpOutHeaderReferer :: String
httpOutHeaderRetryAfter, httpOutHeaderTE, httpOutHeaderTransferEncoding :: String
httpOutHeaderUserAgent :: String

httpOutHeaderAccept              = "Accept"
httpOutHeaderAcceptCharset       = "Accept-Charset"
httpOutHeaderAcceptEncoding      = "Accept-Encoding"
httpOutHeaderAcceptLanguage      = "Accept-Language"
httpOutHeaderAcceptRanges        = "Accept-Ranges"
httpOutHeaderAge                 = "Age"
httpOutHeaderAllow               = "Allow"
httpOutHeaderAuthorization       = "Authorization"
httpOutHeaderCacheControl        = "Cache-Control"
httpOutHeaderConnection          = "Connection"
httpOutHeaderContentEncoding     = "Content-Encoding"
httpOutHeaderContentLanguage     = "Content-Language"
httpOutHeaderContentLength       = "Content-Length"
httpOutHeaderContentLocation     = "Content-Location"
httpOutHeaderContentMD5          = "Content-MD5"
httpOutHeaderContentRange        = "Content-Range"
httpOutHeaderContentType         = "Content-Type"
httpOutHeaderCookie              = "Cookie"
httpOutHeaderDestination         = "Destination"
httpOutHeaderExpect              = "Expect"
httpOutHeaderFrom                = "From"
httpOutHeaderHost                = "Host"
httpOutHeaderIfMatch             = "If-Match"
httpOutHeaderIfModifiedSince     = "If-Modified-Since"
httpOutHeaderIfNoneMatch         = "If-None-Match"
httpOutHeaderIfRange             = "If-Range"
httpOutHeaderIfUnmodifiedSince   = "If-Unmodified-Since"
httpOutHeaderKeepAlive           = "Keep-Alive"
httpOutHeaderPragma              = "Pragma"
httpOutHeaderProxyAuthenticate   = "Proxy-Authenticate"
httpOutHeaderProxyAuthorization  = "Proxy-Authorization"
httpOutHeaderRange               = "Range"
httpOutHeaderReferer             = "Referer"
httpOutHeaderRetryAfter          = "Retry-After"
httpOutHeaderTE                  = "TE"
httpOutHeaderTransferEncoding    = "Transfer-Encoding"
httpOutHeaderUserAgent           = "User-Agent"

-- ============================================================
-- Incoming header names (matching HTTP_IN_HEADER_* from C++)
-- ============================================================

httpInHeaderContentType, httpInHeaderContentLength, httpInHeaderLocation :: String
httpInHeaderRetryAfter, httpInHeaderContentRange, httpInHeaderAcceptRanges :: String

httpInHeaderContentType   = "content-type"
httpInHeaderContentLength = "content-length"
httpInHeaderLocation      = "location"
httpInHeaderRetryAfter    = "retry-after"
httpInHeaderContentRange  = "content-range"
httpInHeaderAcceptRanges  = "accept-ranges"

-- ============================================================
-- Content types (matching HTTP_CONTENT_* from C++)
-- ============================================================

httpContentLLSDXml, httpContentOctetStream, httpContentVndLLSDXml :: String
httpContentXml, httpContentJSON, httpContentTextPlain :: String
httpContentTextHTML, httpContentTextXml :: String
httpContentFormUrlEncoded, httpContentMultipartFormData :: String

httpContentLLSDXml           = "application/llsd+xml"
httpContentOctetStream       = "application/octet-stream"
httpContentVndLLSDXml        = "application/xml+llsd"
httpContentXml               = "application/xml"
httpContentJSON              = "application/json"
httpContentTextPlain         = "text/plain"
httpContentTextHTML          = "text/html"
httpContentTextXml           = "text/xml"
httpContentFormUrlEncoded    = "application/x-www-form-urlencoded"
httpContentMultipartFormData = "multipart/form-data"
