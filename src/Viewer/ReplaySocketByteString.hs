module Viewer.ReplaySocketByteString
  ( module Base
  , send
  , sendAll
  , sendAllTo
  , sendMany
  , sendManyTo
  , sendMsg
  , sendTo
  ) where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as BS
import Network.Socket (Cmsg, MsgFlag, SockAddr(..), Socket, getPeerName,
                       hostAddress6ToTuple, hostAddressToTuple)
import Network.Socket.ByteString as Base hiding
  (send, sendAll, sendAllTo, sendMany, sendManyTo, sendMsg, sendTo)
import qualified Network.Socket.ByteString as Raw
import Viewer.ReplayEgressPolicy (guardEndpoint, replayEgressMode,
                                  ReplayEgressMode(..))

send :: Socket -> BS.ByteString -> IO Int
{-# INLINE send #-}
send sock bytes = guardConnected sock (Raw.send sock bytes)

sendAll :: Socket -> BS.ByteString -> IO ()
{-# INLINE sendAll #-}
sendAll sock bytes = guardConnected sock (Raw.sendAll sock bytes)

sendMany :: Socket -> [BS.ByteString] -> IO ()
{-# INLINE sendMany #-}
sendMany sock bytes = guardConnected sock (Raw.sendMany sock bytes)

sendTo :: Socket -> BS.ByteString -> SockAddr -> IO Int
{-# INLINE sendTo #-}
sendTo sock bytes addr = guardAddress addr (Raw.sendTo sock bytes addr)

sendAllTo :: Socket -> BS.ByteString -> SockAddr -> IO ()
{-# INLINE sendAllTo #-}
sendAllTo sock bytes addr = guardAddress addr (Raw.sendAllTo sock bytes addr)

sendManyTo :: Socket -> [BS.ByteString] -> SockAddr -> IO ()
{-# INLINE sendManyTo #-}
sendManyTo sock bytes addr = guardAddress addr (Raw.sendManyTo sock bytes addr)

sendMsg :: Socket -> SockAddr -> [BS.ByteString] -> [Cmsg] -> MsgFlag -> IO Int
{-# INLINE sendMsg #-}
sendMsg sock addr bytes control flags =
  guardAddress addr (Raw.sendMsg sock addr bytes control flags)

guardConnected :: Socket -> IO a -> IO a
guardConnected sock action = do
  mode <- replayEgressMode
  case mode of
    LiveUnrestricted -> action
    ReplayDenyNonLocal -> do
      peerResult <- try (getPeerName sock) :: IO (Either SomeException SockAddr)
      case peerResult of
        Right peer -> guardAddress peer action
        Left _ -> guardEndpoint "socket.send" False action

guardAddress :: SockAddr -> IO a -> IO a
guardAddress addr = guardEndpoint "socket.send" (isLocalSockAddr addr)

isLocalSockAddr :: SockAddr -> Bool
isLocalSockAddr addr = case addr of
  SockAddrInet _ host -> let (first, _, _, _) = hostAddressToTuple host
                         in first == 127
  SockAddrInet6 _ _ host _ ->
    hostAddress6ToTuple host == (0, 0, 0, 0, 0, 0, 0, 1)
  SockAddrUnix _ -> True
