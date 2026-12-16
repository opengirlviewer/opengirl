{-# LANGUAGE OverloadedStrings #-}
-- | Configuration shared by the broadcast controller and worker. No I/O here.
module Audio.Broadcast.Config
  ( CaptureSource(..), CaptureSupport(..), sourceSupport
  , ServerFamily(..), Destination, destination, destinationFamily
  , destinationHost, destinationPort, destinationTls, destinationPath
  , destinationUser, withDestinationPassword
  , ConfigError(..), Mp3Profile, mp3Profile, sampleRate, channels, bitrateKbps
  ) where

import Data.Char (isAscii, isAlphaNum, isControl, isHexDigit)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64)

-- Endpoint identifiers are stable WASAPI IDs, never list indices.
-- A process ID is paired with its creation time to refuse PID reuse.
data CaptureSource = InputDevice !Text | SystemLoopback !Text
                   | ApplicationTree !Word32 !Word64
  deriving (Eq, Show)
data CaptureSupport = Supported | Unavailable !Text deriving (Eq, Show)

sourceSupport :: Word32 -> CaptureSource -> CaptureSupport
sourceSupport build (ApplicationTree pid born)
  | build < 20348 = Unavailable "Per-app capture requires Windows build 20348 or later"
  | pid == 0 || born == 0 = Unavailable "Select a running application"
  | otherwise = Supported
sourceSupport _ (InputDevice x) = endpointSupport x
sourceSupport _ (SystemLoopback x) = endpointSupport x

endpointSupport :: Text -> CaptureSupport
endpointSupport x
  | T.null x || T.any isControl x = Unavailable "Select an available audio device"
  | otherwise = Supported

data ServerFamily = Icecast | ShoutcastLegacy deriving (Eq, Show)
data ConfigError = InvalidHost | InvalidPort | InvalidMount
                 | InvalidUsername | InvalidPassword | InvalidSourcePath
                 | InvalidAudioProfile
  deriving (Eq, Show)

-- No Read/Generic instance: credentials must not enter ordinary settings files.
data Destination = Destination
  { destinationFamily :: !ServerFamily
  , destinationHost :: !Text
  , destinationPort :: !Int
  , destinationTls :: !Bool
  , destinationPath :: !Text
  , destinationUser :: !Text
  , password :: !Text
  }
instance Show Destination where
  show d = "Destination {family=" ++ show (destinationFamily d)
        ++ ", host=" ++ show (destinationHost d)
        ++ ", port=" ++ show (destinationPort d)
        ++ ", tls=" ++ show (destinationTls d)
        ++ ", credentials=<redacted>}"

-- | Caller supplies the actual source endpoint, not a derived listener port.
-- Host is ASCII DNS / IPv4, or a bracketed IPv6 literal. No URL/userinfo.
-- Mount is an already escaped HTTP absolute path; query/fragment are refused.
destination :: ServerFamily -> Text -> Int -> Bool -> Text -> Text -> Text
            -> Either ConfigError Destination
destination family host port tls path user secret
  | not (validHost host) = Left InvalidHost
  | port < 1 || port > 65535 = Left InvalidPort
  | family == Icecast && not (validPath path) = Left InvalidMount
  | family == ShoutcastLegacy && path /= "" = Left InvalidSourcePath
  | T.null user || T.any (\c -> isControl c || c == ':') user = Left InvalidUsername
  | T.null secret || T.any isControl secret = Left InvalidPassword
  | otherwise = Right (Destination family host port tls path user secret)

-- | Intended only for authentication serialization into private worker I/O.
-- Neither Destination nor an error message displays the secret.
withDestinationPassword :: Destination -> (Text -> a) -> a
withDestinationPassword d f = f (password d)

validHost :: Text -> Bool
validHost host
  | T.null host || T.length host > 253 = False
  | T.isPrefixOf "[" host && T.isSuffixOf "]" host =
      let body = T.dropEnd 1 (T.drop 1 host)
      in T.count ":" body >= 2
         && T.all (\c -> isAscii c && (isHexDigit c || c == ':' || c == '.')) body
  | otherwise = all label (T.splitOn "." host)
  where label x = not (T.null x) && T.length x <= 63
                  && T.head x /= '-' && T.last x /= '-'
                  && T.all (\c -> isAscii c && (isAlphaNum c || c == '-')) x

validPath :: Text -> Bool
validPath x = T.length x > 1 && T.length x <= 2048
           && T.isPrefixOf "/" x && escaped (T.unpack x)
  where
    escaped [] = True
    escaped ('%':a:b:r) = isHexDigit a && isHexDigit b && escaped r
    escaped ('%':_) = False
    escaped (c:r) = isAscii c && not (isControl c)
                    && notElem c (" ?#\\\"" :: String) && escaped r

data Mp3Profile = Mp3Profile
  { sampleRate :: !Int, channels :: !Int, bitrateKbps :: !Int }
  deriving (Eq, Show)

-- MPEG-1 profiles accepted by the documented Microsoft MP3 encoder.
mp3Profile :: Int -> Int -> Int -> Either ConfigError Mp3Profile
mp3Profile hz ch kbps
  | elem hz [32000,44100,48000] && elem ch [1,2]
    && elem kbps [32,40,48,56,64,80,96,112,128,160,192,224,256,320] =
      Right (Mp3Profile hz ch kbps)
  | otherwise = Left InvalidAudioProfile
