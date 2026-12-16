{-# LANGUAGE BangPatterns #-}

-- | Default-on, observation-only telemetry for one live region circuit.
module Viewer.CircuitHealth
  ( CircuitHealth
  , CircuitHealthSnapshot(..)
  , EqgPollPhase(..)
  , circuitHealthEnabled
  , circuitHealthStallSeconds
  , circuitHealthFloodPps
  , newCircuitHealth
  , newCircuitHealthAt
  , circuitHealthEpoch
  , circuitHealthReset
  , circuitHealthResetAt
  , circuitHealthNoteRx
  , circuitHealthNoteRxAt
  , circuitHealthNoteStaleTimeout
  , circuitHealthNoteChildless
  , circuitHealthEqgStart
  , circuitHealthEqgSetPhase
  , circuitHealthNoteEqgTimeout
  , circuitHealthNoteEqgRestart
  , circuitHealthSample
  , circuitHealthSampleAt
  , circuitHealthPeek
  , circuitHealthPeekAt
  , formatCircuitHealth
  , formatCircuitStall
  , formatCircuitFlood
  , formatHudKillCorrelation
  ) where

import Data.IORef
import Data.Word (Word32, Word64)
import GHC.Clock (getMonotonicTime)
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- | Only an explicit zero opts out; the instruments ship enabled.
{-# NOINLINE circuitHealthEnabled #-}
circuitHealthEnabled :: Bool
circuitHealthEnabled = unsafePerformIO $ do
  value <- lookupEnv "OPENGIRL_CIRCUIT_HEALTH"
  pure (value /= Just "0")

circuitHealthStallSeconds :: Double
circuitHealthStallSeconds = 5.0

circuitHealthFloodPps :: Double
circuitHealthFloodPps = 500.0

data EqgPollPhase
  = EqgStopped
  | EqgStarting
  | EqgPolling
  | EqgDispatching
  | EqgBackoff
  deriving (Eq, Show)

data EqgView = EqgView
  { evLoopId :: !Word64
  , evLabel  :: !String
  , evPhase  :: !EqgPollPhase
  }

data CircuitHealth = CircuitHealth
  { chEnabled       :: !Bool
  , chEpoch         :: !(IORef Word64)
  , chLastRxMono    :: !(IORef Double)
  , chRxTotals      :: !(IORef (Word64, Word64, Word64)) -- packets, bytes, resent
  , chStaleTimeouts :: !(IORef Word64)
  -- | Presence-completeness scalar (2026-08-16, task #29 / solicitation scope §6).
  -- Count of pcode-47 roots resident >10s with ZERO children. Every other counter
  -- in this record is transport-level, and a circuit delivering 2 MB/s of healthy
  -- traffic while omitting 22 avatars' bodies reads as perfectly healthy on all of
  -- them. This is the one number that witnesses that face of #29. Written by the
  -- [VIS] census fold on hs-render (app/OpenGirl.hs ~:18137); a scene-derived
  -- gauge, not a transport accumulator, hence a plain write rather than a bump.
  , chAvatarsChildless :: !(IORef Word32)
  , chRateBase      :: !(IORef (Double, Word64, Word64))
  , chLastRate      :: !(IORef (Double, Double))          -- pps, bytes/s
  , chLastAnomaly   :: !(IORef (Bool, Bool))              -- stall, flood
  , chEqgNextId     :: !(IORef Word64)
  , chEqgView       :: !(IORef EqgView)
  , chEqgStarts     :: !(IORef Word64)
  , chEqgTimeouts   :: !(IORef Word64)
  , chEqgRestarts   :: !(IORef Word64)
  }

data CircuitHealthSnapshot = CircuitHealthSnapshot
  { chsEpoch            :: !Word64
  , chsLastRxAgeSec     :: !Double
  , chsRxPackets        :: !Word64
  , chsRxBytes          :: !Word64
  , chsRxPps            :: !Double
  , chsRxBytesPerSec    :: !Double
  , chsResentPackets    :: !Word64
  , chsStaleTimeouts    :: !Word64
  , chsAvatarsChildless :: !Word32
  , chsEqgLabel         :: !String
  , chsEqgPhase         :: !EqgPollPhase
  , chsEqgStarts        :: !Word64
  , chsEqgTimeouts      :: !Word64
  , chsEqgRestarts      :: !Word64
  , chsStalled          :: !Bool
  , chsFlooding         :: !Bool
  , chsStallFired       :: !Bool
  , chsFloodFired       :: !Bool
  } deriving (Eq, Show)

newCircuitHealth :: IO CircuitHealth
newCircuitHealth = getMonotonicTime >>= newCircuitHealthAt circuitHealthEnabled

-- | Supplied-clock constructor used by the deterministic firing-control harness.
newCircuitHealthAt :: Bool -> Double -> IO CircuitHealth
newCircuitHealthAt enabled now = do
  epochRef <- newIORef 1
  lastRxRef <- newIORef (-1)
  totalsRef <- newIORef (0, 0, 0)
  staleRef <- newIORef 0
  childlessRef <- newIORef 0
  rateBaseRef <- newIORef (now, 0, 0)
  lastRateRef <- newIORef (0, 0)
  anomalyRef <- newIORef (False, False)
  nextEqgRef <- newIORef 0
  eqgViewRef <- newIORef (EqgView 0 "none" EqgStopped)
  startsRef <- newIORef 0
  eqgTimeoutRef <- newIORef 0
  restartRef <- newIORef 0
  pure CircuitHealth
    { chEnabled = enabled
    , chEpoch = epochRef
    , chLastRxMono = lastRxRef
    , chRxTotals = totalsRef
    , chStaleTimeouts = staleRef
    , chAvatarsChildless = childlessRef
    , chRateBase = rateBaseRef
    , chLastRate = lastRateRef
    , chLastAnomaly = anomalyRef
    , chEqgNextId = nextEqgRef
    , chEqgView = eqgViewRef
    , chEqgStarts = startsRef
    , chEqgTimeouts = eqgTimeoutRef
    , chEqgRestarts = restartRef
    }

circuitHealthEpoch :: CircuitHealth -> IO Word64
circuitHealthEpoch = readIORef . chEpoch

circuitHealthReset :: CircuitHealth -> IO Word64
circuitHealthReset health = getMonotonicTime >>= circuitHealthResetAt health

circuitHealthResetAt :: CircuitHealth -> Double -> IO Word64
circuitHealthResetAt health now = do
  epoch <- atomicModifyIORef' (chEpoch health) $ \e -> let e' = e + 1 in (e', e')
  writeIORef (chLastRxMono health) (-1)
  writeIORef (chRxTotals health) (0, 0, 0)
  writeIORef (chStaleTimeouts health) 0
  -- Epoch reset = teleport. objectsRaw empties with it, so a childless count
  -- carried across would describe a region we have left.
  writeIORef (chAvatarsChildless health) 0
  writeIORef (chRateBase health) (now, 0, 0)
  writeIORef (chLastRate health) (0, 0)
  writeIORef (chLastAnomaly health) (False, False)
  loopId <- atomicModifyIORef' (chEqgNextId health) $ \n -> let n' = n + 1 in (n', n')
  writeIORef (chEqgView health) (EqgView loopId "none" EqgStopped)
  writeIORef (chEqgStarts health) 0
  writeIORef (chEqgTimeouts health) 0
  writeIORef (chEqgRestarts health) 0
  pure epoch

circuitHealthNoteRx :: CircuitHealth -> Word64 -> Int -> Bool -> IO ()
circuitHealthNoteRx health epoch bytes isResent = do
  now <- getMonotonicTime
  circuitHealthNoteRxAt health epoch now bytes isResent

-- | Supplied-clock receive note. The Bool is the decoded LL_RESENT_FLAG.
circuitHealthNoteRxAt :: CircuitHealth -> Word64 -> Double -> Int -> Bool -> IO ()
circuitHealthNoteRxAt health epoch now bytes isResent
  | not (chEnabled health) = pure ()
  | otherwise = do
      current <- readIORef (chEpoch health)
      if current /= epoch
        then pure () -- late packet from the old receive loop after TP socket swap
        else do
          writeIORef (chLastRxMono health) now
          atomicModifyIORef' (chRxTotals health) $ \(packets, totalBytes, resent) ->
            let !next = ( packets + 1
                        , totalBytes + fromIntegral (max 0 bytes)
                        , resent + if isResent then 1 else 0
                        )
            in (next, ())

circuitHealthNoteStaleTimeout :: CircuitHealth -> IO ()
circuitHealthNoteStaleTimeout health
  | not (chEnabled health) = pure ()
  | otherwise = atomicModifyIORef' (chStaleTimeouts health) (\n -> (n + 1, ()))

-- | Publish the current childless-avatar-root census (2026-08-16, scope §6).
-- A gauge, not a counter: the caller recomputes the whole number each sweep, so
-- this overwrites rather than accumulates. Cheap enough to call unconditionally;
-- the enabled gate keeps a disabled instrument at zero rather than stale.
circuitHealthNoteChildless :: CircuitHealth -> Word32 -> IO ()
circuitHealthNoteChildless health n
  | not (chEnabled health) = pure ()
  | otherwise = writeIORef (chAvatarsChildless health) n

circuitHealthEqgStart :: CircuitHealth -> String -> IO Word64
circuitHealthEqgStart health label = do
  loopId <- atomicModifyIORef' (chEqgNextId health) $ \n -> let n' = n + 1 in (n', n')
  if not (chEnabled health)
    then pure loopId
    else do
      atomicModifyIORef' (chEqgStarts health) (\n -> (n + 1, ()))
      writeIORef (chEqgView health) (EqgView loopId label EqgStarting)
      pure loopId

circuitHealthEqgSetPhase :: CircuitHealth -> Word64 -> EqgPollPhase -> IO ()
circuitHealthEqgSetPhase health loopId phase
  | not (chEnabled health) = pure ()
  | otherwise = atomicModifyIORef' (chEqgView health) $ \view ->
      if evLoopId view == loopId then (view { evPhase = phase }, ()) else (view, ())

circuitHealthNoteEqgTimeout :: CircuitHealth -> Word64 -> IO ()
circuitHealthNoteEqgTimeout health loopId
  | not (chEnabled health) = pure ()
  | otherwise = do
      view <- readIORef (chEqgView health)
      if evLoopId view /= loopId
        then pure ()
        else atomicModifyIORef' (chEqgTimeouts health) (\n -> (n + 1, ()))

circuitHealthNoteEqgRestart :: CircuitHealth -> IO ()
circuitHealthNoteEqgRestart health
  | not (chEnabled health) = pure ()
  | otherwise = atomicModifyIORef' (chEqgRestarts health) (\n -> (n + 1, ()))

circuitHealthSample :: CircuitHealth -> IO CircuitHealthSnapshot
circuitHealthSample health = getMonotonicTime >>= circuitHealthSampleAt health

circuitHealthSampleAt :: CircuitHealth -> Double -> IO CircuitHealthSnapshot
circuitHealthSampleAt health now = do
  (packets, bytes, _) <- readIORef (chRxTotals health)
  (baseTime, basePackets, baseBytes) <- readIORef (chRateBase health)
  let elapsed = max 0 (now - baseTime)
      packetDelta = if packets >= basePackets then packets - basePackets else 0
      byteDelta = if bytes >= baseBytes then bytes - baseBytes else 0
      pps = if elapsed <= 0 then 0 else fromIntegral packetDelta / elapsed
      bytesPerSec = if elapsed <= 0 then 0 else fromIntegral byteDelta / elapsed
  writeIORef (chRateBase health) (now, packets, bytes)
  writeIORef (chLastRate health) (pps, bytesPerSec)
  snapshot <- circuitHealthPeekAt health now
  (wasStalled, wasFlooding) <- readIORef (chLastAnomaly health)
  let stalled = chsStalled snapshot
      flooding = chsFlooding snapshot
  writeIORef (chLastAnomaly health) (stalled, flooding)
  pure snapshot
    { chsStallFired = stalled && not wasStalled
    , chsFloodFired = flooding && not wasFlooding
    }

circuitHealthPeek :: CircuitHealth -> IO CircuitHealthSnapshot
circuitHealthPeek health = getMonotonicTime >>= circuitHealthPeekAt health

circuitHealthPeekAt :: CircuitHealth -> Double -> IO CircuitHealthSnapshot
circuitHealthPeekAt health now = do
  epoch <- readIORef (chEpoch health)
  lastRx <- readIORef (chLastRxMono health)
  (packets, bytes, resent) <- readIORef (chRxTotals health)
  staleTimeouts <- readIORef (chStaleTimeouts health)
  childless <- readIORef (chAvatarsChildless health)
  (pps, bytesPerSec) <- readIORef (chLastRate health)
  eqgView <- readIORef (chEqgView health)
  starts <- readIORef (chEqgStarts health)
  eqgTimeouts <- readIORef (chEqgTimeouts health)
  restarts <- readIORef (chEqgRestarts health)
  let age = if lastRx < 0 then -1 else max 0 (now - lastRx)
      stalled = age >= circuitHealthStallSeconds
      flooding = pps >= circuitHealthFloodPps
  pure CircuitHealthSnapshot
    { chsEpoch = epoch
    , chsLastRxAgeSec = age
    , chsRxPackets = packets
    , chsRxBytes = bytes
    , chsRxPps = pps
    , chsRxBytesPerSec = bytesPerSec
    , chsResentPackets = resent
    , chsStaleTimeouts = staleTimeouts
    , chsAvatarsChildless = childless
    , chsEqgLabel = evLabel eqgView
    , chsEqgPhase = evPhase eqgView
    , chsEqgStarts = starts
    , chsEqgTimeouts = eqgTimeouts
    , chsEqgRestarts = restarts
    , chsStalled = stalled
    , chsFlooding = flooding
    , chsStallFired = False
    , chsFloodFired = False
    }

formatCircuitHealth :: CircuitHealthSnapshot -> String
formatCircuitHealth snapshot =
  "[CIRCUIT-HEALTH] epoch=" ++ show (chsEpoch snapshot)
  ++ " lastRxAgeSec=" ++ f3 (chsLastRxAgeSec snapshot)
  ++ " rxPps=" ++ f1 (chsRxPps snapshot)
  ++ " rxKiBps=" ++ f1 (chsRxBytesPerSec snapshot / 1024)
  ++ " rxPackets=" ++ show (chsRxPackets snapshot)
  ++ " resent=" ++ show (chsResentPackets snapshot)
  ++ " staleTimeouts=" ++ show (chsStaleTimeouts snapshot)
  ++ " avChildless=" ++ show (chsAvatarsChildless snapshot)
  ++ " eqg=" ++ chsEqgLabel snapshot ++ ":" ++ phaseName (chsEqgPhase snapshot)
  ++ " eqgStarts=" ++ show (chsEqgStarts snapshot)
  ++ " eqgTimeouts=" ++ show (chsEqgTimeouts snapshot)
  ++ " eqgRestarts=" ++ show (chsEqgRestarts snapshot)
  ++ " stall=" ++ show (chsStalled snapshot)
  ++ " flood=" ++ show (chsFlooding snapshot)

formatCircuitStall :: CircuitHealthSnapshot -> String
formatCircuitStall snapshot =
  "[CIRCUIT-STALL] epoch=" ++ show (chsEpoch snapshot)
  ++ " lastRxAgeSec=" ++ f3 (chsLastRxAgeSec snapshot)
  ++ " eqg=" ++ chsEqgLabel snapshot ++ ":" ++ phaseName (chsEqgPhase snapshot)
  ++ " resent=" ++ show (chsResentPackets snapshot)
  ++ " timeouts=" ++ show (chsStaleTimeouts snapshot + chsEqgTimeouts snapshot)

formatCircuitFlood :: CircuitHealthSnapshot -> String
formatCircuitFlood snapshot =
  "[RX-FLOOD] epoch=" ++ show (chsEpoch snapshot)
  ++ " rxPps=" ++ f1 (chsRxPps snapshot)
  ++ " rxKiBps=" ++ f1 (chsRxBytesPerSec snapshot / 1024)
  ++ " resent=" ++ show (chsResentPackets snapshot)

formatHudKillCorrelation :: CircuitHealthSnapshot -> [Word32] -> String
formatHudKillCorrelation snapshot lids =
  "[CIRCUIT-HUD-KILL] epoch=" ++ show (chsEpoch snapshot)
  ++ " lids=" ++ show lids
  ++ " lastRxAgeSec=" ++ f3 (chsLastRxAgeSec snapshot)
  ++ " rxPps=" ++ f1 (chsRxPps snapshot)
  ++ " resent=" ++ show (chsResentPackets snapshot)
  ++ " staleTimeouts=" ++ show (chsStaleTimeouts snapshot)
  ++ " eqg=" ++ chsEqgLabel snapshot ++ ":" ++ phaseName (chsEqgPhase snapshot)
  ++ " eqgTimeouts=" ++ show (chsEqgTimeouts snapshot)
  ++ " eqgRestarts=" ++ show (chsEqgRestarts snapshot)

phaseName :: EqgPollPhase -> String
phaseName EqgStopped = "stopped"
phaseName EqgStarting = "starting"
phaseName EqgPolling = "polling"
phaseName EqgDispatching = "dispatch"
phaseName EqgBackoff = "backoff"

f1 :: Double -> String
f1 value = showFFloat (Just 1) value ""

f3 :: Double -> String
f3 value = showFFloat (Just 3) value ""
