-- | tp-xing-selftest (lane-VIDEO, 2026-12-13): the landing proof for [XING-2] and [TP-NOREPLY].
--
-- THE BUG (owner log 12-13 16:59, L97984-L98255): a second region crossing arrived (EQG CrossedRegion) while the first
-- crossing's teleport was on its loading screen. engine/teleport_handler.cpp stored Pending over the TP in flight, and
-- that TP's Complete then stored Idle: the second hand-off was wiped, the viewer stayed on a sim that no longer held the
-- avatar, and 14 teleport requests got no answer with nothing on screen saying why.
--
-- PATH: each hand-off is a real EQG event (LLSD) through the production 'dispatchOne' (the CrossedRegion /
-- TeleportFinish parse), whose callback is CallbackWiring's body (teleportSetPending ...) minus its console line, into
-- the real C++ state machine in sl-engine-dll. The teleport itself is driven the way
-- Viewer.TeleportHandler.handleLivePendingTeleport drives the state machine, one call per phase: read the params,
-- Clearing, Reconnecting, Loading, Complete (or Failed + reset when the connect fails). Hand-offs are injected between
-- those calls, i.e. while the loading screen is up. The no-reply net runs on a real UdpConfig: the real request
-- senders mark, and TeleportStart / TeleportFailed packets go through the real 'handlePacket'.
--
-- POS (pre-stated, Envy 12-13 17:2x)
--   P1 his log: crossing A, then crossing B during A's loading screen = TWO teleports, the 2nd to B (ip, port,
--      region handle, seed cap all B's), the count +2, then Idle.
--   P2 the same with B arriving in each in-flight phase: Pending (not yet picked up), Clearing, Reconnecting, Loading.
--   P3 B then C during one TP = two TPs, the 2nd to C (the latest hand-off is where the avatar is).
--   P4 B arrives, then A's connect FAILS (Failed + reset): the reset hands over to B = one TP to B.
--   P5 a chain: B during A, C during B = three TPs A, B, C.
--   P6 a reset on another thread promotes B while A is still running: A's Complete keeps B Pending, B runs next.
-- NEG
--   N1 one crossing = one TP, count +1, Idle.   N2 a duplicate of the TP in flight (same sim) = still one TP.
--   N3 a user teleport (Requested, then the EQG TeleportFinish) = one TP; a Requested phase is not queued.
--   N4 nothing arrives = 0 TPs.   N5 a crossing after the TP completed = an ordinary second TP (unchanged).
-- NO-REPLY NET (UdpCircuit.tpNoReplyDue; OpenGirl.hs shows the toast once per request)
--   R1 the rule's edges: 9.999 s quiet, 10 s fires (Just 10), no request = quiet.
--   R2 a TeleportLocationRequest with no answer: marked, fires at +10 s.  R3 a home request is marked too.
--   R4 TeleportStart answers in time: quiet even at +60 s.  R5 TeleportFailed in time: quiet.
--   R6 a TeleportFailed with a short body still counts as an answer.  R7 the notice's words.
-- NEGCTL
--   a P1 run by this exe in a child process with OPENGIRL_XING2=0 (the old C++ path): P1 must FAIL there with ONE TP
--     and no [XING-2] line. That is the bug, reproduced by the same check that passes above.
--   b the no-reply mark as it stood BEFORE the TeleportStart would have fired: the reply is what silences the net.
module Main (main) where

import qualified OpenGirl.Env
import Control.Exception (bracket)
import Control.Monad (forM_, replicateM_, when)
import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Time.Clock (addUTCTime, getCurrentTime)
import qualified Data.Vector as V
import Data.Word (Word16, Word32, Word64, Word8)
import qualified Network.Socket as Socket
import System.Environment (getArgs, getEnvironment, getExecutablePath)
import System.Exit (ExitCode (..), exitFailure)
import System.IO (BufferMode (LineBuffering), hFlush, hSetBuffering, stdout)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

import LLCommon.LLSD (LLSD (..))
import LLCommon.UUID (nullUUID)
import Viewer.EventQueue (EQCallback (..), dispatchOne)
import Viewer.Terrain (newTerrainState)
import Viewer.TeleportFFI
import Viewer.UdpCircuit (UdpConfig, handlePacket, newUdpConfig, sendTeleportHome, sendTeleportToRegion,
                          teleportRequestClear, teleportRequestPendingSince, tpNoReplyDue, tpNoReplyNotice,
                          tpNoReplySecs)

-- ---------------------------------------------------------------------------------------------------------------
-- Tally

data Tally = Tally (IORef Int) (IORef Int)

check :: Tally -> String -> Bool -> IO ()
check (Tally p f) name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  hFlush stdout
  modifyIORef' (if ok then p else f) (+ 1)

-- ---------------------------------------------------------------------------------------------------------------
-- Sims and the EQG events (LLSD, as EventQueueGet delivers them)

data Sim = Sim { sIp :: String, sIpBytes :: [Word8], sPort :: Int, sHandle :: Word64, sCap :: String }

mkSim :: (Word8, Word8, Word8, Word8) -> Int -> (Word64, Word64) -> String -> Sim
mkSim (a, b, c, d) port (gx, gy) cap =
  Sim (show a ++ "." ++ show b ++ "." ++ show c ++ "." ++ show d) [a, b, c, d] port ((gx `shiftL` 32) .|. gy) cap

-- | A = his log's TP #3 target (port 13001, handle 1096213093155840); B = the crossing that arrived during
-- its loading screen (port 13034; its handle is not in the log: the east neighbour stands in); C = a third.
-- All three addresses are RFC 5737 documentation addresses (A and B are not the logged ones).
simA, simB, simC :: Sim
simA = mkSim (192, 0, 2, 53) 13001 (255232, 263168) "https://sim-a.invalid/cap/a"
simB = mkSim (198, 51, 100, 35) 13034 (255488, 263168) "https://sim-b.invalid/cap/b"
simC = mkSim (203, 0, 113, 3) 13003 (255744, 263168) "https://sim-c.invalid/cap/c"

be64 :: Word64 -> BS.ByteString
be64 w = BS.pack [fromIntegral (w `shiftR` (8 * k)) | k <- [7, 6 .. 0]]

regionInfo :: Sim -> [(String, LLSD)] -> LLSD
regionInfo s extra = LLSDMap (Map.fromList (
  [ ("SimIP", LLSDBinary (BS.pack (sIpBytes s)))
  , ("SimPort", LLSDInteger (fromIntegral (sPort s)))
  , ("RegionHandle", LLSDBinary (be64 (sHandle s)))
  , ("SeedCapability", LLSDString (sCap s))
  , ("SimAccess", LLSDInteger 13)
  ] ++ extra))

crossedRegion :: Sim -> LLSD
crossedRegion s = LLSDMap (Map.fromList
  [ ("message", LLSDString "CrossedRegion")
  , ("body", LLSDMap (Map.fromList
      [ ("RegionData", LLSDArray (V.fromList [regionInfo s []]))
      , ("Info", LLSDArray (V.fromList [LLSDMap Map.empty])) ])) ])

teleportFinish :: Sim -> LLSD
teleportFinish s = LLSDMap (Map.fromList
  [ ("message", LLSDString "TeleportFinish")
  , ("body", LLSDMap (Map.fromList
      [ ("Info", LLSDArray (V.fromList [regionInfo s [("TeleportFlags", LLSDInteger 16)]])) ])) ])

-- | CallbackWiring.hs's EQG callbacks for the two hand-offs, minus their console lines (and the retry controller
-- on TeleportFinish); every other event is ignored.
callbacks :: EQCallback
callbacks = EQCallback
  { eqOnChildEvent = \_ _ -> pure ()
  , eqOnParcelProperties = \_ _ _ _ _ -> pure ()
  , eqOnTeleportFinish = \simIp simPort regionHandle seedCap simAccess tpFlags -> do
      teleportRequestClear
      teleportSetPending simIp (fromIntegral simPort) regionHandle seedCap (fromIntegral simAccess)
                         (fromIntegral tpFlags)
  , eqOnTeleportLocal = \_ _ _ _ _ _ _ -> pure ()
  , eqOnTeleportFailed = \_ _ -> pure ()
  , eqOnGenericMessage = \_ -> pure ()
  , eqOnChatterBoxInvitation = \_ _ _ _ _ -> pure ()
  , eqOnChatterBoxSessionStart = \_ _ -> pure ()
  , eqOnChatterBoxSessionEvent = \_ _ _ _ -> pure ()
  , eqOnChatterBoxAgentListUpdate = \_ _ -> pure ()
  , eqOnCrossedRegion = \simIp simPort regionHandle seedCap simAccess ->
      teleportSetPending simIp (fromIntegral simPort) regionHandle seedCap (fromIntegral simAccess) 0
  , eqOnObjectAnimation = \_ _ -> pure ()
  , eqOnAgentGroupDataUpdate = \_ -> pure ()
  }

cross :: Sim -> IO ()
cross s = dispatchOne callbacks (crossedRegion s)

-- ---------------------------------------------------------------------------------------------------------------
-- The teleport driver (one render frame = handlePendingTeleport's state-machine calls)

data Tp = Tp { tIp :: String, tPort :: Word16, tHandle :: Word64, tCap :: String } deriving (Eq, Show)

simTp :: Sim -> Tp
simTp s = Tp (sIp s) (fromIntegral (sPort s)) (sHandle s) (sCap s)

-- | The hook runs after each phase store of TP number n (0-based): whatever arrives while that phase is up.
-- 'fails n' = TP n's connect fails at Reconnecting (production: Failed, then reset).
frameStep :: IORef [Tp] -> (Int -> Word32 -> IO ()) -> (Int -> Bool) -> IO ()
frameStep rec hook fails = do
  p <- teleportHasPending
  when p $ do
    tp <- Tp <$> teleportGetSimIp <*> teleportGetSimPort <*> teleportGetRegionHandle <*> teleportGetSeedCap
    n <- length <$> readIORef rec
    modifyIORef' rec (++ [tp])
    hook n tpPending
    -- production: teleportClearEngineState (the same Clearing store, plus renderer work this test has no renderer for)
    teleportAdvancePhase tpClearing
    hook n tpClearing
    teleportAdvancePhase tpReconnecting
    hook n tpReconnecting
    if fails n
      then teleportAdvancePhase tpFailed >> teleportReset
      else do
        teleportAdvancePhase tpLoading
        hook n tpLoading
        teleportAdvancePhase tpComplete

-- | Two resets always reach Idle (the first may hand over to a queued hand-off).
fresh :: IO ()
fresh = teleportReset >> teleportReset

type Result = ([Tp], Word32, Word32)   -- (teleports carried out, completed-count delta, final phase)

scenario :: IO () -> (Int -> Word32 -> IO ()) -> (Int -> Bool) -> IO Result
scenario before hook fails = do
  fresh
  c0 <- teleportGetCount
  rec <- newIORef []
  before
  replicateM_ 12 (frameStep rec hook fails)
  tps <- readIORef rec
  c1 <- teleportGetCount
  ph <- teleportGetPhase
  pure (tps, c1 - c0, ph)

at :: Int -> Word32 -> IO () -> (Int -> Word32 -> IO ())
at n0 ph0 act n ph = when (n == n0 && ph == ph0) act

noHook :: Int -> Word32 -> IO ()
noHook _ _ = pure ()

never :: Int -> Bool
never = const False

expect :: [Sim] -> Word32 -> Result -> Bool
expect sims delta (tps, d, ph) = tps == map simTp sims && d == delta && ph == tpIdle

showRes :: Result -> String
showRes (tps, d, ph) = " [tps=" ++ show (map tIp tps) ++ " delta=" ++ show d ++ " phase=" ++ show ph ++ "]"

pos1 :: IO Result
pos1 = scenario (cross simA) (at 0 tpLoading (cross simB)) never

xingCases :: Tally -> IO ()
xingCases t = do
  r1 <- pos1
  check t ("P1 his log: A, then B during A's loading screen = two TPs, the 2nd to B (ip, port, handle, cap)"
           ++ showRes r1) (expect [simA, simB] 2 r1)
  forM_ [(tpPending, "Pending"), (tpClearing, "Clearing"), (tpReconnecting, "Reconnecting"), (tpLoading, "Loading")] $
    \(ph, nm) -> do
      r <- scenario (cross simA) (at 0 ph (cross simB)) never
      check t ("P2 B arriving while A is in " ++ nm ++ " = two TPs, the 2nd to B" ++ showRes r) (expect [simA, simB] 2 r)
  r3 <- scenario (cross simA) (at 0 tpLoading (cross simB >> cross simC)) never
  check t ("P3 B then C during one TP = two TPs, the 2nd to C (latest wins)" ++ showRes r3) (expect [simA, simC] 2 r3)
  r4 <- scenario (cross simA) (at 0 tpReconnecting (cross simB)) (== 0)
  check t ("P4 B arrives, A's connect fails (Failed + reset): the reset hands over to B, B completes" ++ showRes r4)
    (expect [simA, simB] 1 r4)
  r5 <- scenario (cross simA) (\n ph -> at 0 tpLoading (cross simB) n ph >> at 1 tpLoading (cross simC) n ph) never
  check t ("P5 a chain: B during A, C during B = three TPs A, B, C" ++ showRes r5) (expect [simA, simB, simC] 3 r5)
  r6 <- scenario (cross simA) (at 0 tpLoading (cross simB >> teleportReset)) never
  check t ("P6 a reset promotes B while A still runs: A's Complete keeps B Pending, B runs next" ++ showRes r6)
    (expect [simA, simB] 2 r6)
  n1 <- scenario (cross simA) noHook never
  check t ("N1 one crossing = one TP, count +1, Idle" ++ showRes n1) (expect [simA] 1 n1)
  n2 <- scenario (cross simA) (at 0 tpLoading (cross simA)) never
  check t ("N2 a duplicate of the TP in flight = still one TP" ++ showRes n2) (expect [simA] 1 n2)
  n3pending <- newIORef False
  n3 <- scenario (do teleportSetRequested
                     dispatchOne callbacks (teleportFinish simA)
                     p <- teleportGetPhase
                     writeIORef n3pending (p == tpPending))
                 noHook never
  directly <- readIORef n3pending
  check t ("N3 a user TP (Requested, then the EQG TeleportFinish) = Pending at once, one TP" ++ showRes n3)
    (directly && expect [simA] 1 n3)
  n4 <- scenario (pure ()) noHook never
  check t ("N4 nothing arrives = 0 TPs" ++ showRes n4) (expect [] 0 n4)
  n5 <- scenario (cross simA) noHook never
  rec5 <- newIORef []
  cross simB
  replicateM_ 4 (frameStep rec5 noHook never)
  tps5 <- readIORef rec5
  ph5 <- teleportGetPhase
  check t "N5 a crossing after the TP completed = an ordinary second TP to B (unchanged)"
    (expect [simA] 1 n5 && tps5 == [simTp simB] && ph5 == tpIdle)

-- ---------------------------------------------------------------------------------------------------------------
-- The no-reply net

hdr :: Word32 -> BS.ByteString
hdr sq = BS.pack [0, b 24, b 16, b 8, b 0, 0] where b s = fromIntegral (sq `shiftR` s)

le32 :: Word32 -> BS.ByteString
le32 w = BS.pack [fromIntegral (w `shiftR` k) | k <- [0, 8, 16, 24]]

-- | Low 73 TeleportStart: Info { TeleportFlags U32 }.
teleportStartMsg :: BS.ByteString
teleportStartMsg = BS.append (BS.pack [0xFF, 0xFF, 0x00, 0x49]) (le32 0x10)

-- | Low 74 TeleportFailed: Info { AgentID, Reason Variable 1 } + AlertInfo count 0.
teleportFailedMsg :: BS.ByteString
teleportFailedMsg =
  let reason = BS.snoc (BS8.pack "Region unavailable") 0
  in BS.concat [BS.pack [0xFF, 0xFF, 0x00, 0x4A], BS.replicate 16 0, BS.cons (fromIntegral (BS.length reason)) reason,
                BS.pack [0]]

inject :: UdpConfig -> IORef Word32 -> BS.ByteString -> IO ()
inject cfg sq msg = do
  s <- atomicModifyIORef' sq (\n -> (n + 1, n))
  handlePacket cfg (BS.append (hdr s) msg)

netCases :: Tally -> UdpConfig -> IORef Word32 -> IO ()
netCases t cfg sq = do
  t0 <- getCurrentTime
  check t "R1 the rule: 9.999 s quiet, 10 s = Just 10, 11.5 s = Just 11, no request = quiet"
    (isNothing (tpNoReplyDue (Just t0) (addUTCTime 9.999 t0)) && tpNoReplyDue (Just t0) (addUTCTime 10 t0) == Just 10
     && tpNoReplyDue (Just t0) (addUTCTime 11.5 t0) == Just 11 && isNothing (tpNoReplyDue Nothing (addUTCTime 60 t0))
     && tpNoReplySecs == 10)
  let sendReq = sendTeleportToRegion cfg (sHandle simA) 128 128 25
  teleportRequestClear
  sendReq
  s2 <- teleportRequestPendingSince
  check t "R2 a TeleportLocationRequest with no answer: marked, the net fires at +10 s"
    (case s2 of
       Just ts -> tpNoReplyDue s2 (addUTCTime 10 ts) == Just 10 && isNothing (tpNoReplyDue s2 (addUTCTime 9 ts))
       Nothing -> False)
  teleportRequestClear
  sendTeleportHome cfg
  s3 <- teleportRequestPendingSince
  check t "R3 a home request (TeleportLandmarkRequest) is marked too" (isJust s3)
  teleportRequestClear
  sendReq
  before4 <- teleportRequestPendingSince
  inject cfg sq teleportStartMsg
  s4 <- teleportRequestPendingSince
  now4 <- getCurrentTime
  check t "R4 TeleportStart (Low 73, real handlePacket) in time: quiet even at +60 s"
    (isJust before4 && isNothing s4 && isNothing (tpNoReplyDue s4 (addUTCTime 60 now4)))
  check t "NEGCTL b: the mark as it stood before that TeleportStart WOULD fire at +60 s (the reply silences it)"
    (case before4 of
       Just ts -> isJust (tpNoReplyDue before4 (addUTCTime 60 ts))
       Nothing -> False)
  sendReq
  inject cfg sq teleportFailedMsg
  s5 <- teleportRequestPendingSince
  check t "R5 TeleportFailed (Low 74, real handlePacket) in time: quiet" (isNothing s5)
  sendReq
  inject cfg sq (BS.append (BS.pack [0xFF, 0xFF, 0x00, 0x4A]) (BS.replicate 8 0))
  s6 <- teleportRequestPendingSince
  check t "R6 a TeleportFailed with a short body (8 bytes) is still an answer: quiet" (isNothing s6)
  check t "R7 the notice says \"Lost contact with this region - please relog\""
    (tpNoReplyNotice == "Lost contact with this region - please relog")
  teleportRequestClear

-- ---------------------------------------------------------------------------------------------------------------
-- NEGCTL a: the old C++ path, in a child process

childArg :: String
childArg = "--negctl-old-xing"

negctlChild :: IO ()
negctlChild = do
  r <- pos1
  let (tps, d, ph) = r
  putStrLn ("NEGCTL-CHILD pos1=" ++ (if expect [simA, simB] 2 r then "PASS" else "FAIL")
            ++ " tps=" ++ show (length tps) ++ " delta=" ++ show d ++ " phase=" ++ show ph)
  hFlush stdout

negctlOld :: Tally -> IO ()
negctlOld t = do
  exe <- getExecutablePath
  envNow <- getEnvironment
  let env' = ("OPENGIRL_XING2", "0") : filter ((/= "OPENGIRL_XING2") . fst) envNow
  (code, out, err) <- readCreateProcessWithExitCode ((proc exe [childArg]) { env = Just env' }) ""
  putStr out
  check t ("NEGCTL a: P1 under OPENGIRL_XING2=0 (the old path) FAILS with one TP and no [XING-2] line (child "
           ++ show code ++ ")")
    (code == ExitSuccess && "NEGCTL-CHILD pos1=FAIL tps=1 " `isInfixOf` out && not ("[XING-2]" `isInfixOf` err))

-- ---------------------------------------------------------------------------------------------------------------

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  hSetBuffering stdout LineBuffering
  args <- getArgs
  if args == [childArg] then negctlChild else do
    passRef <- newIORef (0 :: Int)
    failRef <- newIORef (0 :: Int)
    let t = Tally passRef failRef
    xingCases t
    terrain <- newTerrainState
    sq <- newIORef (100 :: Word32)
    bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \receiver ->
      bracket (Socket.socket Socket.AF_INET Socket.Datagram Socket.defaultProtocol) Socket.close $ \sock -> do
        Socket.bind receiver (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
        receiverAddress <- Socket.getSocketName receiver
        Socket.connect sock receiverAddress
        cfg <- newUdpConfig sock nullUUID nullUUID 0 terrain
        netCases t cfg sq
    negctlOld t
    p <- readIORef passRef
    f <- readIORef failRef
    putStrLn ("TP-XING-SELFTEST: " ++ show p ++ " PASS, " ++ show f ++ " FAIL")
    hFlush stdout
    when (f /= 0) exitFailure
