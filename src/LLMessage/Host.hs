-- | LLHost replacement — network host identifier (IP:port).
-- Used throughout the protocol layer for simulator addresses.
module LLMessage.Host
  ( LLHost(..)
  , nullHost
  , hostFromParts
  , hostIP
  , hostPort
  , hostToString
  , hostFromString
  , hostIsOk
  , hostIsNull
  ) where

import Data.Word (Word8, Word16, Word32)
import Data.Bits (shiftL, shiftR, (.&.))
import Data.Char (isDigit)
import Data.List (isPrefixOf)

-- | Network host: IPv4 address + port.
data LLHost = LLHost
  { hostIP   :: !Word32    -- ^ IPv4 address in host byte order
  , hostPort :: !Word16    -- ^ Port number
  } deriving (Eq, Ord)

instance Show LLHost where
  show h = hostToString h

-- | The null/invalid host.
nullHost :: LLHost
nullHost = LLHost 0 0

-- | Construct from IP octets and port.
hostFromParts :: Word8 -> Word8 -> Word8 -> Word8 -> Word16 -> LLHost
hostFromParts a b c d port = LLHost ip port
  where
    ip = fromIntegral a `shiftL` 24
       + fromIntegral b `shiftL` 16
       + fromIntegral c `shiftL` 8
       + fromIntegral d

-- | Format as "a.b.c.d:port".
hostToString :: LLHost -> String
hostToString (LLHost ip port) =
  show ((ip `shiftR` 24) .&. 0xFF) ++ "."
  ++ show ((ip `shiftR` 16) .&. 0xFF) ++ "."
  ++ show ((ip `shiftR` 8) .&. 0xFF) ++ "."
  ++ show (ip .&. 0xFF) ++ ":"
  ++ show port

-- | Parse "a.b.c.d:port" format. Returns nullHost on failure.
hostFromString :: String -> LLHost
hostFromString s = case parseIP s of
  Just (a, b, c, d, p) -> hostFromParts a b c d p
  Nothing -> nullHost
  where
    parseIP str = case break (== '.') str of
      (a', '.':r1) | all isDigit a' && not (null a') ->
        case break (== '.') r1 of
          (b', '.':r2) | all isDigit b' && not (null b') ->
            case break (== '.') r2 of
              (c', '.':r3) | all isDigit c' && not (null c') ->
                case break (== ':') r3 of
                  (d', ':':pStr) | all isDigit d' && not (null d')
                                 && all isDigit pStr && not (null pStr) ->
                    Just ( fromIntegral (read a' :: Int)
                         , fromIntegral (read b' :: Int)
                         , fromIntegral (read c' :: Int)
                         , fromIntegral (read d' :: Int)
                         , fromIntegral (read pStr :: Int) )
                  (d', []) | all isDigit d' && not (null d') ->
                    Just ( fromIntegral (read a' :: Int)
                         , fromIntegral (read b' :: Int)
                         , fromIntegral (read c' :: Int)
                         , fromIntegral (read d' :: Int)
                         , 0 )
                  _ -> Nothing
              _ -> Nothing
          _ -> Nothing
      _ -> Nothing

-- | Check if host is valid (non-zero IP or port).
hostIsOk :: LLHost -> Bool
hostIsOk (LLHost ip port) = ip /= 0 || port /= 0

-- | Check if host is null.
hostIsNull :: LLHost -> Bool
hostIsNull = not . hostIsOk
