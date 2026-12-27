-- | Dead-session detection: a session the grid has dropped must end at the
-- login screen with a readable reason, never hang.
--
-- PIN class: FREE. Everything here is scalar IORefs; no scene thunks are
-- forced. UDP handlers and the caps worker only WRITE; the render thread's
-- 1 s tick is the only reader that acts.
--
-- Definitive signals (act at once): KickUser, an unrequested LogoutReply, the
-- circuit's own no-packet death ('circuitSilenceSec'), and DisableSimulator for the agent's own
-- region (only when not loading/TP and the circuit then stays silent).
-- Inferred release acts only when two signals agree: seed-cap fetches have been
-- failing for >= 'inferredSpanSec' AND no inbound traffic for >= the same span.
-- Never during TP, crossing, loading or replay.
--
-- OPENGIRL_SESSION_DEATH=0 disables the whole feature; =log runs the detectors
-- and logs what they WOULD do (the false-positive witness mode).
module Viewer.SessionDeath
  ( DeathMode(..)
  , sessionDeathMode
  , noteDefinitive
  , noteDisableSimulator
  , noteCircuitDead
  , noteSeedFail
  , noteSeedOk
  , evaluateSessionDeath
  , silenceStep
  , circuitSilenceSec
  , circuitLostText
  , ConnectionNotice(..)
  , connectionNotice
  , silentForSec
  , connectionNoticeStep
  , firedReason
  , markFired
  , inferredSpanSec
  ) where

import Data.IORef
import GHC.Clock (getMonotonicTime)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

data DeathMode = DeathAct | DeathLogOnly | DeathOff
  deriving (Eq, Show)

{-# NOINLINE sessionDeathMode #-}
sessionDeathMode :: DeathMode
sessionDeathMode = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_SESSION_DEATH"
  pure $ case v of
    Just "0"   -> DeathOff
    Just "log" -> DeathLogOnly
    _          -> DeathAct

-- | Seed-fail span and rx-silence span that must BOTH be reached for an
-- inferred release.
inferredSpanSec :: Double
inferredSpanSec = 10.0

-- | DisableSimulator is only believed if the circuit stays silent this long
-- afterwards (a live sim keeps sending).
disableSilenceSec :: Double
disableSilenceSec = 3.0

{-# NOINLINE definitiveRef #-}
definitiveRef :: IORef (Maybe String)
definitiveRef = unsafePerformIO (newIORef Nothing)

-- | (monotonic receipt time, whether the viewer was busy at receipt)
{-# NOINLINE disableRef #-}
disableRef :: IORef (Maybe (Double, Bool))
disableRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE seedFailSinceRef #-}
seedFailSinceRef :: IORef (Maybe Double)
seedFailSinceRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE firedRef #-}
firedRef :: IORef (Maybe String)
firedRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE busyNowRef #-}
busyNowRef :: IORef Bool
busyNowRef = unsafePerformIO (newIORef False)

-- | First definitive reason wins.
noteDefinitive :: String -> IO ()
noteDefinitive why = do
  atomicModifyIORef' definitiveRef $ \m -> (maybe (Just why) Just m, ())
  putStrLn ("[SESSION-DEATH] definitive signal: " ++ why)
  hFlush stdout

-- | Called from the UDP DisableSimulator handler for the main circuit.
noteDisableSimulator :: IO ()
noteDisableSimulator = do
  now <- getMonotonicTime
  busy <- readIORef busyNowRef
  atomicModifyIORef' disableRef $ \m -> (maybe (Just (now, busy)) Just m, ())
  putStrLn ("[SESSION-DEATH] DisableSimulator on main circuit (busy=" ++ show busy ++ ")")
  hFlush stdout

noteCircuitDead :: IO ()
noteCircuitDead = noteDefinitive circuitLostText

circuitLostText :: String
circuitLostText = "The connection to the region was lost. Check your internet connection."

-- | No inbound packet for this long (not loading / TP / replay) = the session is over.
-- 100 s = the Second Life Viewer's circuit_timeout (llstartup.cpp:536).  It was 30 s until
-- 2026-12-22: a Wi-Fi drop of half a minute, or a short sleep of the PC, threw the person
-- out of a session the grid was still holding for them.  'connectionNotice' tells them
-- meanwhile why nothing moves.
-- The receive loop's own check runs only when a recv returns, and recv has no
-- timeout, so a real outage (Wi-Fi off, cable out, NAT drop) never trips it; this tick
-- reads the receipt-time stamp instead (CircuitHealth, -1 until the first packet of an
-- epoch, so it can't fire across a TP).
circuitSilenceSec :: Double
circuitSilenceSec = 100.0

-- | Is the circuit silent for good?  @rxKnown@: is a receipt time measured at all (off with
-- OPENGIRL_CIRCUIT_HEALTH=0); @rxAgeSec@ is -1 until the first packet of an epoch.  Until
-- 2026-12-22 that -1 never counted, so a region that went silent right after the login left
-- an empty world forever.  First argument: since when no packet has come in this epoch while
-- not busy.  Pure.
silenceStep :: Maybe Double -> Bool -> Bool -> Double -> Double -> (Maybe Double, Bool)
silenceStep noRxSince rxKnown busy rxAgeSec now
  | busy || not rxKnown = (Nothing, False)
  | rxAgeSec >= 0 = (Nothing, rxAgeSec >= circuitSilenceSec)
  | otherwise = case noRxSince of
      Nothing -> (Just now, False)
      Just t0 -> (Just t0, now - t0 >= circuitSilenceSec)

{-# NOINLINE noRxSinceRef #-}
noRxSinceRef :: IORef (Maybe Double)
noRxSinceRef = unsafePerformIO (newIORef Nothing)

-- | Silence that is worth telling the person.  A live region pings every 5 s.
connectionNoticeSec :: Double
connectionNoticeSec = 10.0

{-# NOINLINE connectionWarnedRef #-}
connectionWarnedRef :: IORef Bool
connectionWarnedRef = unsafePerformIO (newIORef False)

-- | What the viewer does with the outage notice now.
data ConnectionNotice
  = NoticeShow String   -- ^ the region went quiet: show this until told otherwise
  | NoticeBack String   -- ^ data again: take the warning away and show this
  | NoticeClear         -- ^ a teleport or loading took over: take the warning away, no word
  deriving (Eq, Show)

-- | How long the region has been silent: the age of its last packet, or the time waited
-- for a first one ('silenceStep').  -1 = not counting.  Pure.
silentForSec :: Maybe Double -> Double -> Double -> Double
silentForSec noRxSince rxAgeSec now
  | rxAgeSec >= 0 = rxAgeSec
  | otherwise = maybe (-1) (now -) noRxSince

-- | The change to make now, if any: the warning once when the region goes quiet, and once
-- when it is back.  First argument and first result: is the warning out?  Pure.
connectionNoticeStep :: Bool -> Bool -> Double -> (Bool, Maybe ConnectionNotice)
connectionNoticeStep warned busy silentSec
  | busy || silentSec < 0 = (False, if warned then Just NoticeClear else Nothing)
  | not warned && silentSec >= connectionNoticeSec =
      (True, Just (NoticeShow "No data from the region. Waiting for the connection to come back."))
  | warned && silentSec < connectionNoticeSec = (False, Just (NoticeBack "The connection is back."))
  | otherwise = (warned, Nothing)

-- | Called from the render thread's 1 s tick, right after 'evaluateSessionDeath' (which
-- keeps 'noRxSinceRef') and with the same arguments.
connectionNotice :: Bool -> Double -> IO (Maybe ConnectionNotice)
connectionNotice busy rxAgeSec = do
  warned <- readIORef connectionWarnedRef
  noRx <- readIORef noRxSinceRef
  now <- getMonotonicTime
  let (warned', change) = connectionNoticeStep warned busy (silentForSec noRx rxAgeSec now)
  writeIORef connectionWarnedRef $! warned'
  pure change

-- | A seed-cap fetch failed (404 / HTTP error). Starts the fail span.
noteSeedFail :: IO ()
noteSeedFail = do
  now <- getMonotonicTime
  atomicModifyIORef' seedFailSinceRef $ \m -> (maybe (Just now) Just m, ())

noteSeedOk :: IO ()
noteSeedOk = writeIORef seedFailSinceRef Nothing

firedReason :: IO (Maybe String)
firedReason = readIORef firedRef

markFired :: String -> IO ()
markFired = writeIORef firedRef . Just

-- | Called from the render thread's 1 s tick. @busy@ = loading screen, TP in
-- flight or replay; @rxAgeSec@ = seconds since the last inbound packet (-1 = none yet);
-- @rxKnown@ = is that measured at all.
-- Returns the user-facing reason when the session must end now.
evaluateSessionDeath :: Bool -> Bool -> Double -> IO (Maybe String)
evaluateSessionDeath rxKnown busy rxAgeSec
  | sessionDeathMode == DeathOff = pure Nothing
  | otherwise = do
      writeIORef busyNowRef busy
      now <- getMonotonicTime
      prior <- readIORef firedRef
      case prior of
        Just _ -> pure Nothing
        Nothing -> do
          defi <- readIORef definitiveRef
          dis  <- readIORef disableRef
          sf   <- readIORef seedFailSinceRef
          noRx <- readIORef noRxSinceRef
          let (noRx', silent) = silenceStep noRx rxKnown busy rxAgeSec now
          writeIORef noRxSinceRef $! noRx'
          let disableOk = case dis of
                Just (t, busyThen) | not busyThen && not busy
                                   , rxAgeSec >= disableSilenceSec
                                   , now - t >= 0 -> True
                _ -> False
              inferredOk = case sf of
                Just t0 | not busy
                        , now - t0 >= inferredSpanSec
                        , rxAgeSec >= inferredSpanSec -> True
                _ -> False
              verdict = case () of
                _ | Just why <- defi -> Just ("definitive", why)
                  | disableOk -> Just ("definitive",
                      "The grid closed your region connection.")
                  | silent -> Just ("definitive", circuitLostText)
                  | inferredOk -> Just ("inferred",
                      "The grid no longer recognises this session (it may have been signed in elsewhere).")
                  | otherwise -> Nothing
          case verdict of
            Nothing -> pure Nothing
            Just (kind, why) -> do
              putStrLn ("[SESSION-DEATH] " ++ kind ++ " verdict ("
                        ++ (if sessionDeathMode == DeathLogOnly then "LOG-ONLY, no action" else "acting")
                        ++ "): " ++ why ++ " rxAge=" ++ show rxAgeSec)
              hFlush stdout
              if sessionDeathMode == DeathLogOnly
                then do
                  -- log once per signal class, then forget the evidence
                  writeIORef definitiveRef Nothing
                  writeIORef disableRef Nothing
                  writeIORef seedFailSinceRef Nothing
                  pure Nothing
                else do
                  writeIORef firedRef (Just why)
                  pure (Just why)
