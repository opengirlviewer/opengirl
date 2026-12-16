module Viewer.ReplaySocket
  ( module Base
  , socket
  , getAddrInfo
  , connect
  ) where

import Network.Socket as Base hiding
  ( connect, getAddrInfo, sendBuf, sendBufMsg, sendBufTo, socket )
import qualified Network.Socket as Raw
import Viewer.ReplayEgressPolicy (guardEndpoint)

socket :: Raw.Family -> Raw.SocketType -> Raw.ProtocolNumber -> IO Raw.Socket
{-# INLINE socket #-}
socket family socketType protocol =
  Raw.socket family socketType protocol

getAddrInfo
  :: Maybe Raw.AddrInfo
  -> Maybe Raw.HostName
  -> Maybe Raw.ServiceName
  -> IO [Raw.AddrInfo]
{-# INLINE getAddrInfo #-}
getAddrInfo hints host service =
  guardEndpoint "socket.resolve" (maybe False isLoopbackName host)
    (Raw.getAddrInfo hints host service)

connect :: Raw.Socket -> Raw.SockAddr -> IO ()
{-# INLINE connect #-}
connect sock addr =
  guardEndpoint "socket.connect" (isLocalSockAddr addr) (Raw.connect sock addr)

isLoopbackName :: String -> Bool
isLoopbackName name = name == "::1" || isIPv4Loopback name
  where
    isIPv4Loopback value = case traverse readOctet (splitDots value) of
      Just (first : rest) -> first == 127 && length rest == 3
      _ -> False
    readOctet value = case reads value of
      [(n, "")] | n >= (0 :: Int) && n <= 255 -> Just n
      _ -> Nothing
    splitDots value = case break (== '.') value of
      (part, []) -> [part]
      (part, _ : remaining) -> part : splitDots remaining

isLocalSockAddr :: SockAddr -> Bool
isLocalSockAddr addr = case addr of
  SockAddrInet _ host -> let (first, _, _, _) = hostAddressToTuple host
                         in first == 127
  SockAddrInet6 _ _ host _ ->
    hostAddress6ToTuple host == (0, 0, 0, 0, 0, 0, 0, 1)
  SockAddrUnix _ -> True
