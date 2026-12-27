-- | relogin-logout-selftest (Duet 138 protocol audit, rows S2-10 / S2-4, 2026-12-17).
--
-- When the seed caps come back empty the viewer abandons the session and logs in again
-- (or returns to the login menu). The abandoned session must be logged out, not left as a
-- ghost on the grid. A stub sim on 127.0.0.1 receives what Viewer.Login.logoutAbandonedCircuit
-- sends. PASS = a UseCircuitCode (Low 3) carrying the circuit code, session and agent, then
-- a reliable LogoutRequest (Low 252) carrying the agent and session. With master's behaviour
-- (nothing is sent) the stub hears nothing and every check FAILS. No grid, no GPU.
-- The same two datagrams must follow a login the grid accepted but whose region never
-- answered, built from the login reply itself (Viewer.Login.logoutAcceptedReply, 2026-12-22).
module Main (main) where

import Control.Exception (SomeException, try)
import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32)
import Network.Socket (Family(AF_INET), SockAddr(SockAddrInet), Socket, SocketOption(RecvTimeOut),
                       SocketType(Datagram), bind, close, defaultProtocol, setSocketOption,
                       socket, socketPort, tupleToHostAddress, withSocketsDo)
import qualified Network.Socket.ByteString as NSB
import System.Exit (exitFailure)
import System.IO (BufferMode(LineBuffering), hSetBuffering, stdout)
import System.Timeout (timeout)

import LLCommon.UUID (LLUUID(..), uuidFromString)
import LLXml.XMLRPC (XmlRpcValue(..))
import Viewer.Login (logoutAbandonedCircuit, logoutAcceptedReply)

tag :: String
tag = "[RELOGIN-LOGOUT-SELFTEST]"

uuid :: String -> LLUUID
uuid s = maybe (error ("bad uuid literal " ++ s)) id (uuidFromString s)

le32 :: Word32 -> [Word8]
le32 w = [fromIntegral (w `shiftR` k) | k <- [0, 8, 16, 24]]

-- | One datagram, or Nothing. RecvTimeOut (3 s) ends a Windows recv with an exception
-- (Viewer.Login M19: microseconds here, SO_RCVTIMEO milliseconds there); the outer
-- 'timeout' covers platforms where the option has no effect.
recvOne :: Socket -> IO (Maybe BS.ByteString)
recvOne s = do
  r <- timeout 4000000 (try (NSB.recv s 4096) :: IO (Either SomeException BS.ByteString))
  pure $ case r of
    Just (Right b) | not (BS.null b) -> Just b
    _                                -> Nothing

main :: IO ()
main = withSocketsDo $ do
  hSetBuffering stdout LineBuffering
  let agent = uuid "11111111-2222-3333-4444-555555555555"
      sess  = uuid "66666666-7777-8888-9999-aaaaaaaaaaaa"
      code  = 0x01020304 :: Word32
  sim <- socket AF_INET Datagram defaultProtocol
  bind sim (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  setSocketOption sim RecvTimeOut 3000000
  port <- socketPort sim
  putStrLn $ tag ++ " stub sim on 127.0.0.1:" ++ show port
  logoutAbandonedCircuit "127.0.0.1" (fromIntegral port) code sess agent
  p1 <- recvOne sim
  p2 <- recvOne sim
  logoutAcceptedReply $ RpcStruct $ Map.fromList
    [ ("agent_id", RpcString "11111111-2222-3333-4444-555555555555")
    , ("session_id", RpcString "66666666-7777-8888-9999-aaaaaaaaaaaa")
    , ("circuit_code", RpcInt 0x01020304)
    , ("sim_ip", RpcString "127.0.0.1")
    , ("sim_port", RpcInt (fromIntegral port))
    ]
  p3 <- recvOne sim
  p4 <- recvOne sim
  close sim
  putStrLn $ tag ++ " datagrams heard: " ++ show (map BS.length (concatMap (maybe [] pure) [p1, p2, p3, p4]))
  let ab = uuidBytes agent
      sb = uuidBytes sess
      useCircuit = BS.concat [BS.pack [0xFF, 0xFF, 0x00, 0x03], BS.pack (le32 code), sb, ab]
      logoutReq  = BS.concat [BS.pack [0xFF, 0xFF, 0x00, 0xFC], ab, sb]
      body = fmap (BS.drop 6)
      checks =
        [ ("UseCircuitCode carries the circuit code, session and agent", body p1 == Just useCircuit)
        , ("LogoutRequest carries the agent and session", body p2 == Just logoutReq)
        , ("LogoutRequest is sent reliable (flags 0x40)", fmap BS.head p2 == Just 0x40)
        , ("accepted login, dead region: UseCircuitCode from the login reply", body p3 == Just useCircuit)
        , ("accepted login, dead region: LogoutRequest from the login reply", body p4 == Just logoutReq)
        ]
  mapM_ (\(name, ok) -> putStrLn $ tag ++ (if ok then " PASS " else " FAIL ") ++ name) checks
  let failed = length (filter (not . snd) checks)
  putStrLn $ tag ++ " passed=" ++ show (length checks - failed) ++ " failed=" ++ show failed
  if failed > 0 then exitFailure else pure ()
