-- | extra-header-live-selftest: the extra header (byte 5) through the REAL receive path,
-- 'Viewer.UdpCircuit.handlePacket', on a real 'UdpConfig' (loopback sockets; nothing is sent to
-- a grid, no recording is read). Every datagram is built here.
--
-- Byte 5 counts extra-header bytes AFTER the message number, inside the zero-coded part. The
-- receive path must skip them after zero-decoding; an offset that runs past the datagram must be
-- dropped without a throw (a reliable one is still acked: the bytes arrived).
--
-- Cases (each through the unguarded 'handlePacket'; a throw is a FAIL):
--   L1 ImprovedInstantMessage, plain, extra header of 4 bytes -> the IM callback once, "Bo" / "hi"
--   L2 the same IM zero-coded and reliable, with zeros in its extra header and 2 appended ACKs
--      -> the callback once, the right text, its sequence number queued for our ACK
--   L3 ChatFromSimulator zero-coded with 255 zero bytes of extra header (2 bytes on the wire)
--      -> the chat callback once, "A" / "hi"
--   L4 offsets that run past the datagram (plain, and only after zero-decoding) -> no throw, no
--      callback, counted as dropped ([UDP-XHDR]); the reliable one is still queued for our ACK
--   L5 offset 0 -> read as before (the callback once)
--   C1 a neighbour region's StartPingCheck, zero-coded, extra header with zeros
--      (LLMessage.ChildRegionWire.decodeDatagram + decodeMessage) -> Ping with the right id
--   C2 the same with an offset past the end -> a clean Left
--   R1 network replay's AgentMovementComplete scan (Viewer.NetworkReplay.parseAgentMovementComplete),
--      zero-coded with an extra header -> the right AgentID + SessionID; R2 past the end -> Nothing
-- WITNESS: the receive path's own counters (udpExtraHeaderCounts): read >= 3 AND dropped >= 2,
-- printed FIRED.
--
-- Flags (each must make the run FAIL):
--   --mock-sender-no-offset  MOCK: the datagrams carry the extra bytes but byte 5 = 0 (a sender
--                            that forgets the count), so the receiver must misread them
-- NEG: build against a handlePacket that ignores byte 5 (tools/packet_header_selftest.sh
-- does it with a one-line mutation): L1-L3 and L4 must FAIL.
module Main (main) where

import qualified OpenGirl.Env
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (when)
import Data.Bits (shiftR, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef
import Data.Word (Word8, Word32)
import qualified Network.Socket as Socket
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hFlush, hSetBuffering, stdout)
import Control.Exception (bracket)

import LLCommon.UUID (nullUUID)
import LLMessage.ZeroCoding (zeroCodeEncode)
import Viewer.Terrain (newTerrainState)
import Viewer.UdpCircuit (UdpConfig (..), handlePacket, newUdpConfig, udpExtraHeaderCounts)
import LLMessage.ChildRegionWire (Message (Ping), datagramBody, decodeDatagram, decodeMessage)
import Viewer.NetworkReplay (parseAgentMovementComplete)

-- | ImprovedInstantMessage (Low 254): AgentData, MessageBlock (71 fixed bytes), FromAgentName
-- (Var1), Message (Var2), BinaryBucket (Var2). Number first, then the fields.
imNum, imFields :: [Word8]
imNum = [0xFF, 0xFF, 0x00, 0xFE]
imFields = concat
  [ replicate 16 0x22, replicate 16 0x33           -- AgentID (sender), SessionID
  , [0], replicate 16 0x44, replicate 4 0          -- FromGroup, ToAgentID, ParentEstateID
  , replicate 16 0, replicate 12 0, [0, 0]         -- RegionID, Position, Offline, Dialog
  , replicate 16 0x55, replicate 4 0               -- ID, Timestamp
  , [3], [0x42, 0x6F, 0]                           -- FromAgentName "Bo"
  , [3, 0], [0x68, 0x69, 0]                        -- Message "hi"
  , [0, 0] ]                                       -- BinaryBucket, empty

-- | ChatFromSimulator (Low 139).
chatNum, chatFields :: [Word8]
chatNum = [0xFF, 0xFF, 0x00, 0x8B]
chatFields = concat
  [ [2], [0x41, 0], replicate 16 0x66, replicate 16 0x77, [1, 1, 1], replicate 12 0
  , [3, 0], [0x68, 0x69, 0] ]

be32b :: Word32 -> [Word8]
be32b w = [ fromIntegral (w `shiftR` s) | s <- [24, 16, 8, 0] ]

-- | A datagram as a sender lays it out: 6 plain bytes (byte 5 = the extra length, or 0 under
-- the mock), then number ++ extra ++ fields, zero-coded when asked, then the ACK tail.
datagram :: Bool -> Bool -> Bool -> Word32 -> [Word8] -> [Word8] -> [Word8] -> [Word32] -> ByteString
datagram mockNoOffset zc reliable sq num extra fields acks =
  let flags = (if zc then 0x80 else 0) .|. (if reliable then 0x40 else 0) .|. (if null acks then 0 else 0x10)
      off = if mockNoOffset then 0 else fromIntegral (length extra)
      plain = BS.pack ([flags] ++ be32b sq ++ [off] ++ num ++ extra ++ fields)
      coded = if zc then zeroCodeEncode plain else plain
  in coded <> (if null acks then BS.empty else BS.pack (concatMap be32b acks ++ [fromIntegral (length acks)]))

-- | Force a pure result to normal form (via show); a throw becomes its text.
tryS :: Show a => a -> IO (Either String a)
tryS x = do
  r <- try (evaluate (length (show x) `seq` x))
  pure (either (\e -> Left (take 120 (show (e :: SomeException)))) Right r)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv
  hSetBuffering stdout LineBuffering
  args <- getArgs
  let mock = "--mock-sender-no-offset" `elem` args
      dg = datagram mock
  passRef <- newIORef (0 :: Int)
  failRef <- newIORef (0 :: Int)
  ims <- newIORef ([] :: [(String, String)])
  chats <- newIORef ([] :: [(String, String)])
  let ok good msg = do
        modifyIORef' (if good then passRef else failRef) (+ 1)
        putStrLn ((if good then "PASS " else "FAIL ") ++ msg)
        hFlush stdout
      feed cfg pkt = do
        r <- try (handlePacket cfg pkt >>= evaluate) :: IO (Either SomeException ())
        pure (either (Just . take 120 . show) (const Nothing) r)
      clean (n, m) = (filter (/= '\0') n, filter (/= '\0') m)
  putStrLn ("[extra-header-live-selftest]" ++ (if mock then " MOCK: byte 5 = 0 on every datagram" else ""))
  terrain <- newTerrainState
  bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \receiver ->
    bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \sock -> do
      Socket.bind receiver (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      Socket.getSocketName receiver >>= Socket.connect sock
      cfg <- newUdpConfig sock nullUUID nullUUID 0 terrain
      writeIORef (ucOnIM cfg) $ \_ name msg dialog _ ->
        (length name + length msg + dialog) `seq` modifyIORef' ims (clean (name, msg) :)
      writeIORef (ucOnChat cfg) $ \name msg chatType sourceType _ ->
        (length name + length msg + chatType + sourceType) `seq` modifyIORef' chats (clean (name, msg) :)
      let expectCb label ref want pkt = do
            writeIORef ref []
            e <- feed cfg pkt
            got <- readIORef ref
            ok (e == Nothing && got == [want])
              (label ++ ": callback " ++ show got ++ maybe "" (" THREW " ++) e)
          pending = readIORef (ucPendingAcks cfg)
      (r0, d0) <- udpExtraHeaderCounts
      -- L1
      expectCb "L1 IM plain, extra header 4 bytes" ims ("Bo", "hi")
        (dg False False 101 imNum [0xE1, 0xE2, 0xE3, 0xE4] imFields [])
      -- L2
      writeIORef (ucPendingAcks cfg) []
      expectCb "L2 IM zero-coded + reliable + 2 ACKs, zeros in the extra header" ims ("Bo", "hi")
        (dg True True 102 imNum [0, 0, 0x09, 0, 0] imFields [7, 8])
      p2 <- pending
      ok (102 `elem` p2) ("L2 its sequence number is queued for our ACK: " ++ show p2)
      -- L3
      expectCb "L3 chat zero-coded, 255 zero bytes of extra header" chats ("A", "hi")
        (dg True False 103 chatNum (replicate 255 0) chatFields [])
      -- L4
      writeIORef ims []
      writeIORef (ucPendingAcks cfg) []
      let full = dg False True 104 imNum [] imFields []
          past = BS.take 5 full <> BS.singleton 250 <> BS.drop 6 full    -- 250 > the bytes after the number
          shortAfterDecode = BS.pack [0x80, 0, 0, 0, 105, 2, 0x05, 0x00, 0x01]  -- 3 wire bytes, 2 decoded
      e4a <- feed cfg past
      e4b <- feed cfg shortAfterDecode
      got4 <- readIORef ims
      p4 <- pending
      (_, d4) <- udpExtraHeaderCounts
      ok (e4a == Nothing && e4b == Nothing && null got4 && d4 - d0 >= 2)
        ("L4 offsets past the end: no throw (" ++ show (e4a, e4b) ++ "), no callback " ++ show got4
         ++ ", dropped +" ++ show (d4 - d0))
      ok (104 `elem` p4) ("L4 the reliable one is still queued for our ACK: " ++ show p4)
      -- L5
      expectCb "L5 offset 0, read as before" ims ("Bo", "hi") (dg False False 106 imNum [] imFields [])
      -- C1 / C2: child-region circuit
      let ping = dg True False 107 [0x01] [0, 0, 0x07] [0x2A, 0, 0, 0, 0] []
          pingPast = BS.take 5 ping <> BS.singleton 9 <> BS.drop 6 ping
          child raw = do
            d <- decodeDatagram raw
            decodeMessage (datagramBody d)
      c1 <- tryS (either (const Nothing) (\m -> case m of Ping k -> Just k; _ -> Nothing) (child ping))
      ok (c1 == Right (Just 0x2A)) ("C1 child StartPingCheck, extra header: " ++ show c1)
      c2 <- tryS (either (const True) (const False) (child pingPast))
      ok (c2 == Right True) ("C2 child offset past the end: clean Left " ++ show c2)
      -- R1 / R2: replay's AgentMovementComplete scan
      let agent = BS.pack [0x61 .. 0x70]
          sess = BS.pack [0x81 .. 0x90]
          amcFields = BS.unpack agent ++ BS.unpack sess ++ replicate 12 0 ++ replicate 12 0 ++ replicate 8 0
          amc = dg True False 108 [0xFF, 0xFF, 0x00, 0xFA] [0, 0x05] amcFields []
          amcPast = BS.take 5 amc <> BS.singleton 255 <> BS.drop 6 amc
      r1r <- tryS (parseAgentMovementComplete amc)
      ok (r1r == Right (Just (agent, sess))) ("R1 replay AgentMovementComplete, extra header: " ++ show r1r)
      r2r <- tryS (parseAgentMovementComplete amcPast)
      ok (r2r == Right Nothing) ("R2 replay offset past the end: Nothing " ++ show r2r)
      (r1, d1) <- udpExtraHeaderCounts
      let witness = r1 - r0 >= 3 && d1 - d0 >= 2
      putStrLn ("[extra-header-live-selftest] WITNESS udpExtraHeaderCounts read=" ++ show (r1 - r0)
                ++ " dropped=" ++ show (d1 - d0) ++ ": " ++ (if witness then "FIRED" else "NOT FIRED"))
      when (not witness) (modifyIORef' failRef (+ 1))
  p <- readIORef passRef
  f <- readIORef failRef
  putStrLn ("EXTRA-HEADER-LIVE-SELFTEST: " ++ show p ++ " PASS, " ++ show f ++ " FAIL")
  hFlush stdout
  when (f /= 0) exitFailure
