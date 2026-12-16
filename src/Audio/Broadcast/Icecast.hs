{-# LANGUAGE OverloadedStrings #-}
-- | Source-client HTTP wire framing from public Icecast protocol documentation:
-- https://gist.github.com/ePirat/adc3b8ba00d85b7e3870/2a3932ff6e248c178d88febaf94c2aa5400b40d0
-- This module performs no network I/O. Credentials must only cross private
-- worker IPC and the configured authenticated connection.
module Audio.Broadcast.Icecast
  ( SourceRequest, sourceRequest, withSourceRequest
  , ResponseReader, newResponseReader, feedResponse
  , ResponseStep(..), Reply(..), ProtocolError(..)
  ) where

import Audio.Broadcast.Config
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Base64 as Base64
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)

-- Do not derive Show for raw authentication bytes.
newtype SourceRequest = SourceRequest B.ByteString
instance Show SourceRequest where show _ = "SourceRequest <redacted>"
data ProtocolError = WrongServerFamily | HeaderTooLarge | MalformedStatus
                   | MalformedHeader | UnsupportedHttpVersion
  deriving (Eq, Show)

sourceRequest :: Destination -> Either ProtocolError SourceRequest
sourceRequest d
  | destinationFamily d /= Icecast = Left WrongServerFamily
  | otherwise = Right . SourceRequest $ B.concat
      [ "PUT ", text (destinationPath d), " HTTP/1.1\r\nHost: "
      , text (destinationHost d), ":", C.pack (show (destinationPort d))
      , "\r\nAuthorization: Basic ", auth
      , "\r\nUser-Agent: opengirl-broadcast/1\r\nContent-Type: audio/mpeg"
      , "\r\nExpect: 100-continue\r\n\r\n"
      ]
  where
    text = TE.encodeUtf8
    auth = withDestinationPassword d $ \secret ->
      Base64.encode (text (destinationUser d) <> ":" <> text secret)

withSourceRequest :: SourceRequest -> (B.ByteString -> a) -> a
withSourceRequest (SourceRequest bytes) f = f bytes

-- Only one response header is buffered; a completed response returns trailing
-- bytes so the driver can consume multiple interim/final replies in one read.
newtype ResponseReader = ResponseReader B.ByteString deriving (Eq)
instance Show ResponseReader where show _ = "ResponseReader <buffered>"
data Reply = ContinueStreaming | SourceAccepted !Int | SourceRejected !Int
  deriving (Eq, Show)
data ResponseStep = NeedMore !ResponseReader | Response !Reply !B.ByteString
  deriving (Eq)
-- A rejected server could reflect credentials in its reply. Never print bytes.
instance Show ResponseStep where
  show (NeedMore _) = "NeedMore"
  show (Response reply _) = "Response " ++ show reply

newResponseReader :: ResponseReader
newResponseReader = ResponseReader B.empty

feedResponse :: ResponseReader -> B.ByteString -> Either ProtocolError ResponseStep
feedResponse (ResponseReader previous) input =
  let combined = previous <> input
      (header, ending) = B.breakSubstring "\r\n\r\n" combined
  in if B.length header > 16384
       then Left HeaderTooLarge
       else if B.null ending
         then Right (NeedMore (ResponseReader combined))
         else do
           reply <- parseHeader header
           Right (Response reply (B.drop 4 ending))

parseHeader :: B.ByteString -> Either ProtocolError Reply
parseHeader header =
  case splitLines header of
    [] -> Left MalformedStatus
    status:headers -> do
      code <- parseStatus status
      if all validHeader headers
        then Right $ if code == 100 then ContinueStreaming
                     else if code >= 200 && code < 300 then SourceAccepted code
                     else SourceRejected code
        else Left MalformedHeader
  where
    validHeader row =
      let (name, suffix) = B.break (== 58) row
      in not (B.null name) && not (B.null suffix)
         && B.all token name && B.all fieldValue (B.tail suffix)
    token w = (w >= 48 && w <= 57) || (w >= 65 && w <= 90)
           || (w >= 97 && w <= 122) || B.elem w "!#$%&'*+-.^_\x60|~"
    fieldValue w = w == 9 || (w >= 32 && w /= 127)

splitLines :: B.ByteString -> [B.ByteString]
splitLines bs =
  let (row, rest) = B.breakSubstring "\r\n" bs
  in row : if B.null rest then [] else splitLines (B.drop 2 rest)

parseStatus :: B.ByteString -> Either ProtocolError Int
parseStatus status
  | B.length status < 12 = Left MalformedStatus
  | notElem (B.take 8 status) ["HTTP/1.0","HTTP/1.1"] = Left UnsupportedHttpVersion
  | B.index status 8 /= 32 = Left MalformedStatus
  | not (B.all digit (B.take 3 (B.drop 9 status))) = Left MalformedStatus
  | B.length status > 12 && B.index status 12 /= 32 = Left MalformedStatus
  | not (B.all (\w -> w >= 32 && w /= 127) (B.drop 12 status)) = Left MalformedStatus
  | code < 100 || code > 599 = Left MalformedStatus
  | otherwise = Right code
  where
    digit :: Word8 -> Bool
    digit w = w >= 48 && w <= 57
    code = B.foldl' (\n w -> n * 10 + fromIntegral w - 48) 0
           (B.take 3 (B.drop 9 status))
