-- | udp-guard-selftest (lane-DEVTOOLS, 2026-11-18): the oracle for the UDP receive path.
--
-- SWEEP. For each well-formed packet in the table, every truncated prefix is fed to the real
-- 'handlePacket' (no guard around it) and the prefix lengths at which it throws are listed.
-- Nothing on the receive path catches such a throw, so each one is a packet that ends the
-- receive thread. The table is small on purpose: only handlers that end in a callback are in
-- it. Handlers that call the engine (objects, terrain, sound) are NOT swept here; that needs
-- an engine-backed harness, which this is not.
--
-- The callbacks installed here force what they are handed, the way a consumer would, so a
-- lazy value that throws when read is counted too.
--
-- Known-bad row: an ImprovedInstantMessage cut so that its MessageBlock is exactly 71 bytes.
-- With the length guard at 71 the handler reads the name-length byte one past the end; with
-- the guard at 72 the same prefix is dropped silently. Both results PASS and the line says
-- which one this tree is. Any OTHER throw is a FAIL.
--
-- GUARD CASES (G1-G11): 'guardPacket' (a handler throw is counted, logged with one
-- [UDP-THROW] line and the next packet is still handled; a kill, a blocked-forever and an
-- exit request pass through) and 'receiveLoopLastResort' (a loop that leaves by an exception
-- marks the circuit dead, unless its socket was already replaced). In a tree with the guard
-- at 71 this prints exactly two [UDP-THROW] lines (G1 and G2); with the guard at 72, one.
--
-- LOOP CASES (G12-G14, [NO-END], 2026-12-24): the real 'runReceiveLoop' on a real socket. A limit ends it while the circuit
-- still counts as alive (what logged people out after 24 hours in one region); without one it goes on listening, and it
-- ends with its circuit. That the session starts pass no limit is read by the Gate (suite loop_end).
--
-- RECV ERRORS (R1, R2): the real receive loop on a closed socket, so every recv fails, as with
-- the network adapter off. R1: the shipping limit; after 8 s of errors the circuit must still
-- be alive (until 2026-12-22 the 50th error, about 5 s, ended the session). R2: a 2 s limit;
-- the same loop must then mark the circuit dead. --neg-short-limit gives R1 a 4 s limit, about
-- what the old count was: R1 must FAIL.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkFinally, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryReadMVar)
import Control.Concurrent.STM (atomically, readTVar, writeTVar)
import Control.Exception (AsyncException (ThreadKilled), BlockedIndefinitelyOnMVar (..),
                          BlockedIndefinitelyOnSTM (..), SomeException, bracket,
                          fromException, throwIO, try)
import Control.Monad (forM, forM_, when)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (isLeft)
import Data.IORef
import Data.Maybe (isJust)
import Data.Word (Word8, Word32)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as NSB
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure), exitFailure)
import System.IO (BufferMode (LineBuffering), hFlush, hSetBuffering, hSetEncoding, stdout, utf8)
import System.Timeout (timeout)

import LLCommon.UUID (nullUUID)
import LLMessage.ZeroCoding (setZeroCodingFlag, zeroCodeDecode, zeroCodeEncode)
import Viewer.Terrain (newTerrainState)
import Viewer.UdpCircuit (UdpConfig (..), guardPacket, handlePacket, newUdpConfig,
                          receiveLoopLastResort, runReceiveLoop, runReceiveLoopFor,
                          udpThrowCountRef, udpThrowLine)

-- ---------------------------------------------------------------------------
-- Packets (built from the layouts quoted in the handlers' own header comments)
-- ---------------------------------------------------------------------------

-- | Packet header: flags, sequence number (big endian), extra-header length 0.
hdr :: Word8 -> Word32 -> [Word8]
hdr flags sq = [flags, b 24, b 16, b 8, b 0, 0]
  where b s = fromIntegral (sq `shiftR` s)

-- | ImprovedInstantMessage (Low 254). MessageBlock fixed part = 71 bytes, then
-- FromAgentName (Var1), Message (Var2), BinaryBucket (Var2).
imBody :: [Word8]
imBody = concat
  [ [0xFF, 0xFF, 0x00, 0xFE]
  , replicate 16 0x22            -- AgentData.AgentID (the sender)
  , replicate 16 0x33            -- AgentData.SessionID
  , [0]                          -- FromGroup
  , replicate 16 0x44            -- ToAgentID
  , replicate 4 0                -- ParentEstateID
  , replicate 16 0               -- RegionID
  , replicate 12 0               -- Position
  , [0, 0]                       -- Offline, Dialog
  , replicate 16 0x55            -- ID
  , replicate 4 0                -- Timestamp
  , [3], [0x42, 0x6F, 0]         -- FromAgentName "Bo" + NUL
  , [3, 0], [0x68, 0x69, 0]      -- Message "hi" + NUL
  , [0, 0]                       -- BinaryBucket, empty
  ]

-- | ChatFromSimulator (Low 139): FromName (Var1), SourceID, OwnerID, SourceType, ChatType,
-- Audible, Position, Message (Var2). SourceID is not our agent id, so it is not self-filtered.
chatBody :: [Word8]
chatBody = concat
  [ [0xFF, 0xFF, 0x00, 0x8B]
  , [2], [0x41, 0]               -- FromName "A" + NUL
  , replicate 16 0x66            -- SourceID
  , replicate 16 0x77            -- OwnerID
  , [1, 1, 1]                    -- SourceType, ChatType, Audible
  , replicate 12 0               -- Position
  , [3, 0], [0x68, 0x69, 0]      -- Message "hi" + NUL
  ]

plainPacket :: Word32 -> [Word8] -> ByteString
plainPacket sq body = BS.pack (hdr 0x00 sq ++ body)

zeroCodedPacket :: Word32 -> [Word8] -> ByteString
zeroCodedPacket sq body = setZeroCodingFlag (zeroCodeEncode (BS.pack (hdr 0x00 sq ++ body)))

-- | Decoded length at which the IM MessageBlock is exactly 71 bytes:
-- header 6 + message id 4 + AgentData 32 + 71.
imBadDecodedLen :: Int
imBadDecodedLen = 6 + 4 + 32 + 71

data Row = Row
  { rowLabel   :: String
  , rowPacket  :: ByteString
  , rowWhich   :: Which
  , rowBadAt   :: ByteString -> Bool   -- ^ the known-bad prefixes of this row (none: const False)
  }

data Which = IsIM | IsChat

rows :: [Row]
rows =
  [ Row "im254-plain"     (plainPacket 7 imBody)       IsIM   (\p -> BS.length p == imBadDecodedLen)
  , Row "im254-zerocoded" (zeroCodedPacket 8 imBody)   IsIM   (\p -> BS.length (zeroCodeDecode p) == imBadDecodedLen)
  , Row "chat139-plain"     (plainPacket 9 chatBody)      IsChat (const False)
  , Row "chat139-zerocoded" (zeroCodedPacket 10 chatBody) IsChat (const False)
  ]

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Run one packet through the unguarded handler; 'Just' the exception text if it threw.
feed :: UdpConfig -> ByteString -> IO (Maybe String)
feed cfg pkt = do
  r <- try (handlePacket cfg pkt) :: IO (Either SomeException ())
  pure (either (Just . take 120 . show) (const Nothing) r)

verdict :: IORef Int -> IORef Int -> Bool -> String -> IO ()
verdict passRef failRef ok msg = do
  modifyIORef' (if ok then passRef else failRef) (+ 1)
  putStrLn ((if ok then "PASS " else "FAIL ") ++ msg)
  hFlush stdout

sweepRow :: UdpConfig -> IORef Int -> IORef Int -> IORef Int -> IORef Int -> Row -> IO ()
sweepRow cfg imHits chatHits passRef failRef row = do
  let pkt   = rowPacket row
      len   = BS.length pkt
      label = rowLabel row
      hitsRef = case rowWhich row of
        IsIM   -> imHits
        IsChat -> chatHits
  -- 1. The whole packet must reach its callback exactly once, or the sweep proves nothing.
  writeIORef hitsRef 0
  whole <- feed cfg pkt
  hits <- readIORef hitsRef
  verdict passRef failRef (whole == Nothing && hits == 1)
    ("wellformed " ++ label ++ ": len=" ++ show len ++ " callback=" ++ show hits
     ++ maybe "" (" THREW " ++) whole)
  -- 2. Every proper prefix.
  results <- forM [0 .. len - 1] $ \n -> do
    r <- feed cfg (BS.take n pkt)
    pure (n, r)
  let threw    = [ (n, e) | (n, Just e) <- results ]
      actual   = map fst threw
      expected = [ n | n <- [0 .. len - 1], rowBadAt row (BS.take n pkt) ]
  mapM_ (\(n, e) -> putStrLn ("[SWEEP-THROW] " ++ label ++ " n=" ++ show n ++ " exc=" ++ e))
        (take 5 threw)
  let base = "sweep " ++ label ++ ": prefixes=" ++ show len ++ " throws=" ++ show actual
  if actual == expected
    then verdict passRef failRef True
           (base ++ (if null expected then ""
                     else " (KNOWN-BAD: the 71-byte MessageBlock, guard at 71 in this tree)"))
    else if null actual
      then verdict passRef failRef True
             (base ++ " (known-bad prefix " ++ show expected ++ " is SILENT: guard at 72 in this tree)")
      else verdict passRef failRef False (base ++ " expected=" ++ show expected)

-- | The guard and the last resort. @otherSock@ is only a second socket value to stand in
-- for "the socket a teleport put in place" (nothing is sent on it).
guardCases :: UdpConfig -> Socket.Socket -> IORef Int -> IORef Int -> IORef Int -> IO ()
guardCases cfg otherSock imHits passRef failRef = do
  let ok = verdict passRef failRef
      full = plainPacket 11 imBody
      bad = BS.take imBadDecodedLen full
      count = readIORef udpThrowCountRef
      alive = atomically (readTVar (ucCircuitAlive cfg))
      setAlive = atomically (writeTVar (ucCircuitAlive cfg) True)
  -- G1: a handler that throws. The guard returns, counts it, prints one line (msg=header:
  -- the throw is before dispatch).
  c0 <- count
  guardPacket full (throwIO (userError "selftest boom"))
  c1 <- count
  ok (c1 == c0 + 1)
    ("guard G1 handler throw: guardPacket returned, count " ++ show c0 ++ " -> " ++ show c1)
  -- G2: the 71-byte IM block through the guarded real handler.
  guardPacket bad (handlePacket cfg bad)
  c2 <- count
  ok (c2 == c1 || c2 == c1 + 1)
    ("guard G2 71-byte IM block, guarded real handler: returned, throw lines="
     ++ show (c2 - c1)
     ++ (if c2 == c1 then " (silent: guard at 72 in this tree)"
                     else " (msg=low/254: guard at 71 in this tree)"))
  -- G3: the loop goes on: the next packet is handled.
  writeIORef imHits 0
  guardPacket full (handlePacket cfg full)
  h3 <- readIORef imHits
  c3 <- count
  ok (h3 == 1 && c3 == c2) "guard G3 the next packet is handled (callback=1, no new throw)"
  -- G4: killThread on a thread inside the guarded call still ends it.
  started <- newEmptyMVar
  done <- newEmptyMVar
  tid <- forkFinally (guardPacket full (putMVar started () >> threadDelay 30000000))
                     (putMVar done)
  takeMVar started
  killThread tid
  r4 <- timeout 5000000 (takeMVar done)
  c4 <- count
  let killed = case r4 of
        Just (Left e) -> (fromException e :: Maybe AsyncException) == Just ThreadKilled
        _             -> False
  ok (killed && c4 == c3)
    "guard G4 killThread inside the guarded call ends the thread (ThreadKilled, not counted)"
  -- G5: blocked-forever and an exit request pass through.
  r5a <- try (guardPacket full (throwIO BlockedIndefinitelyOnMVar)) :: IO (Either SomeException ())
  r5b <- try (guardPacket full (throwIO BlockedIndefinitelyOnSTM)) :: IO (Either SomeException ())
  r5c <- try (guardPacket full (throwIO (ExitFailure 3))) :: IO (Either SomeException ())
  c5 <- count
  ok (all isLeft [r5a, r5b, r5c] && c5 == c4)
    "guard G5 blocked-forever (MVar, STM) and an exit request pass through (not counted)"
  -- G6: the last resort marks the circuit dead.
  setAlive
  r6 <- try (receiveLoopLastResort cfg (guardPacket full (throwIO BlockedIndefinitelyOnMVar)))
          :: IO (Either SomeException ())
  a6 <- alive
  ok (isLeft r6 && not a6)
    "lastresort G6 blocked-forever leaves the loop: rethrown, circuit marked dead"
  -- G7: a stale loop (its socket was replaced) must not kill the new circuit.
  setAlive
  sockA <- readIORef (ucSocketRef cfg)
  r7 <- try (receiveLoopLastResort cfg
               (writeIORef (ucSocketRef cfg) otherSock >> throwIO (userError "stale loop")))
          :: IO (Either SomeException ())
  a7 <- alive
  writeIORef (ucSocketRef cfg) sockA
  ok (isLeft r7 && a7)
    "lastresort G7 stale loop (socket replaced): rethrown, circuit NOT marked dead"
  -- G8: a normal return changes nothing.
  setAlive
  receiveLoopLastResort cfg (pure ())
  a8 <- alive
  ok a8 "lastresort G8 normal return: circuit stays alive"
  -- G9-G11: the line.
  let line9 = udpThrowLine 3 (BS.pack [0xFF, 0xFF, 0x00, 0xFE]) full "a\nb"
      want9 = "[UDP-THROW] n=3 msg=low/254 seq=11 len=" ++ show (BS.length full) ++ " exc=a b"
  ok (line9 == want9) ("line G9 low message, newline flattened: " ++ drop 12 line9)
  ok (udpThrowLine 1 BS.empty BS.empty "x" == "[UDP-THROW] n=1 msg=header seq=? len=0 exc=x")
    "line G10 empty packet, no dispatch: total"
  ok (udpThrowLine 2 (BS.pack [12, 1, 2, 3]) BS.empty "x"
        == "[UDP-THROW] n=2 msg=high/12 seq=? len=0 exc=x")
    "line G11 high message"

-- | [NO-END] G12-G14: the real loop, with a chat line every 50 ms from the other end of its socket.
loopCases :: UdpConfig -> Socket.Socket -> IORef Int -> IORef Int -> IORef Int -> IO ()
loopCases cfg region chatHits passRef failRef = do
  let ok = verdict passRef failRef
      setAlive = atomically . writeTVar (ucCircuitAlive cfg)
      chat = plainPacket 12 chatBody
  home <- readIORef (ucSocketRef cfg) >>= Socket.getSocketName
  let say n = forM_ [1 .. n :: Int] $ \_ -> NSB.sendTo region chat home >> threadDelay 50000
      start limit = do
        setAlive True
        ready <- newEmptyMVar
        gone <- newEmptyMVar
        _ <- forkFinally (runReceiveLoop cfg limit (Just ready)) (\_ -> putMVar gone ())
        takeMVar ready
        pure gone
  -- G12: what a limit does. It is also the row that shows G13 can fail.
  gone12 <- start (Just 1)
  say 40
  left12 <- isJust <$> tryReadMVar gone12
  alive12 <- atomically (readTVar (ucCircuitAlive cfg))
  ok (left12 && alive12) "loop G12 a limit ends the loop and the circuit still counts as alive (test programs only)"
  -- G13: a session's loop has no limit. After the same time it still hands on what the region says.
  gone13 <- start Nothing
  say 40
  writeIORef chatHits 0
  say 5
  left13 <- isJust <$> tryReadMVar gone13
  heard <- readIORef chatHits
  ok (not left13 && heard >= 1) ("loop G13 without a limit the loop goes on listening (heard=" ++ show heard ++ ")")
  -- G14: it ends with its circuit.
  setAlive False
  say 1
  end14 <- timeout 5000000 (takeMVar gone13)
  ok (isJust end14) "loop G14 a dead circuit ends the loop"

-- | The receive loop on a socket whose every recv fails: is the circuit still alive after 8 s?
recvErrorCase :: (UdpConfig -> IO ()) -> IO Bool
recvErrorCase runLoop = do
  terrain <- newTerrainState
  deadSock <- Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol
  Socket.close deadSock
  cfg <- newUdpConfig deadSock nullUUID nullUUID 0 terrain
  done <- newEmptyMVar
  tid <- forkFinally (runLoop cfg) (putMVar done)
  threadDelay 8000000
  aliveNow <- atomically (readTVar (ucCircuitAlive cfg))
  killThread tid
  _ <- timeout 5000000 (takeMVar done)
  atomically (writeTVar (ucCircuitAlive cfg) False)  -- also ends the loop's heartbeat thread
  pure aliveNow

recvErrorCases :: Bool -> IORef Int -> IORef Int -> IO ()
recvErrorCases neg passRef failRef = do
  let ok good label = do
        putStrLn ((if good then "PASS " else "FAIL ") ++ label)
        modifyIORef' (if good then passRef else failRef) (+ 1)
  r1 <- recvErrorCase (\c -> (if neg then runReceiveLoopFor 4 else runReceiveLoop) c (Just 60) Nothing)
  ok r1 "recverr R1 8 s of recv errors: circuit still alive"
  r2 <- recvErrorCase (\c -> runReceiveLoopFor 2 c (Just 60) Nothing)
  ok (not r2) "recverr R2 recv errors past the limit: circuit marked dead"

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  -- As the viewer does (OpenGirl.hs main). On a console in code page 437 (ssh) the receive loop's
  -- "circuit dead" line, which holds a long dash, threw before the circuit was marked dead: R2 failed.
  hSetEncoding stdout utf8
  passRef <- newIORef (0 :: Int)
  failRef <- newIORef (0 :: Int)
  imHits <- newIORef (0 :: Int)
  chatHits <- newIORef (0 :: Int)
  terrain <- newTerrainState
  bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol)
          Socket.close $ \receiver ->
    bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol)
            Socket.close $ \sock -> do
      Socket.bind receiver
        (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      receiverAddress <- Socket.getSocketName receiver
      Socket.connect sock receiverAddress
      cfg <- newUdpConfig sock nullUUID nullUUID 0 terrain
      writeIORef (ucOnIM cfg) $ \_ name msg dialog _ ->
        (length name + length msg + dialog) `seq` modifyIORef' imHits (+ 1)
      writeIORef (ucOnChat cfg) $ \name msg chatType sourceType _ ->
        (length name + length msg + chatType + sourceType) `seq` modifyIORef' chatHits (+ 1)
      mapM_ (sweepRow cfg imHits chatHits passRef failRef) rows
      guardCases cfg receiver imHits passRef failRef
      loopCases cfg receiver chatHits passRef failRef
  args <- getArgs
  recvErrorCases ("--neg-short-limit" `elem` args) passRef failRef
  p <- readIORef passRef
  f <- readIORef failRef
  putStrLn ("UDP-GUARD-SELFTEST: " ++ show p ++ " PASS, " ++ show f ++ " FAIL")
  hFlush stdout
  when (f /= 0) exitFailure
