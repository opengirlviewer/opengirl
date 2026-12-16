-- | LLTimer and LLFrameTimer replacement (55 + 29 includers).
-- Uses Data.Time for high-resolution timing.
module LLCommon.Timer
  ( -- * LLTimer
    LLTimer
  , newTimer
  , startTimer
  , stopTimer
  , resetTimer
  , timerElapsedF64
  , timerElapsedF32
  , timerHasExpired
  , timerRemainingF32
  , timerSetExpiry

    -- * LLFrameTimer
  , LLFrameTimer
  , newFrameTimer
  , startFrameTimer
  , stopFrameTimer
  , resetFrameTimer
  , frameTimerElapsedF32
  , frameTimerElapsedF64
  , frameTimerHasExpired
  , frameTimerSetExpiry
  , frameTimerResetWithExpiry
  , frameTimerStarted

    -- * Global clock
  , getElapsedSeconds
  , getCurrentClockCount
  ) where

import Data.IORef
import Data.Word (Word64)
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.Types (F32, F64)

-- ============================================================
-- Global clock (module-level, initialized at load time)
-- ============================================================

{-# NOINLINE globalStartTime #-}
globalStartTime :: IORef UTCTime
globalStartTime = unsafePerformIO (getCurrentTime >>= newIORef)

-- | Seconds since program start (global clock).
getElapsedSeconds :: IO F64
getElapsedSeconds = do
  start <- readIORef globalStartTime
  now <- getCurrentTime
  pure (realToFrac (diffUTCTime now start))

-- | High-resolution clock count (microseconds since epoch).
getCurrentClockCount :: IO Word64
getCurrentClockCount = do
  t <- getPOSIXTime
  pure (round (t * 1000000))

-- ============================================================
-- LLTimer
-- ============================================================

data LLTimer = LLTimer
  { timerStart   :: !(IORef UTCTime)
  , timerRunning :: !(IORef Bool)
  , timerExpiry  :: !(IORef F64)  -- seconds
  }

newTimer :: IO LLTimer
newTimer = do
  now <- getCurrentTime
  LLTimer <$> newIORef now <*> newIORef True <*> newIORef 0.0

startTimer :: LLTimer -> IO ()
startTimer t = do
  now <- getCurrentTime
  writeIORef (timerStart t) now
  writeIORef (timerRunning t) True

stopTimer :: LLTimer -> IO ()
stopTimer t = writeIORef (timerRunning t) False

resetTimer :: LLTimer -> IO ()
resetTimer t = do
  now <- getCurrentTime
  writeIORef (timerStart t) now

timerSetExpiry :: LLTimer -> F32 -> IO ()
timerSetExpiry t secs = writeIORef (timerExpiry t) (realToFrac secs)

timerElapsedF64 :: LLTimer -> IO F64
timerElapsedF64 t = do
  running <- readIORef (timerRunning t)
  if running
    then do
      start <- readIORef (timerStart t)
      now <- getCurrentTime
      pure (realToFrac (diffUTCTime now start))
    else pure 0.0

timerElapsedF32 :: LLTimer -> IO F32
timerElapsedF32 t = realToFrac <$> timerElapsedF64 t

timerHasExpired :: LLTimer -> IO Bool
timerHasExpired t = do
  elapsed <- timerElapsedF64 t
  expiry <- readIORef (timerExpiry t)
  pure (expiry > 0 && elapsed >= expiry)

timerRemainingF32 :: LLTimer -> IO F32
timerRemainingF32 t = do
  elapsed <- timerElapsedF64 t
  expiry <- readIORef (timerExpiry t)
  pure (realToFrac (max 0 (expiry - elapsed)))

-- ============================================================
-- LLFrameTimer
-- ============================================================

data LLFrameTimer = LLFrameTimer
  { ftStart   :: !(IORef UTCTime)
  , ftRunning :: !(IORef Bool)
  , ftExpiry  :: !(IORef F64)
  }

newFrameTimer :: IO LLFrameTimer
newFrameTimer = do
  now <- getCurrentTime
  LLFrameTimer <$> newIORef now <*> newIORef False <*> newIORef 0.0

startFrameTimer :: LLFrameTimer -> IO ()
startFrameTimer ft = do
  now <- getCurrentTime
  writeIORef (ftStart ft) now
  writeIORef (ftRunning ft) True

stopFrameTimer :: LLFrameTimer -> IO ()
stopFrameTimer ft = writeIORef (ftRunning ft) False

resetFrameTimer :: LLFrameTimer -> IO ()
resetFrameTimer ft = do
  now <- getCurrentTime
  writeIORef (ftStart ft) now

frameTimerElapsedF64 :: LLFrameTimer -> IO F64
frameTimerElapsedF64 ft = do
  running <- readIORef (ftRunning ft)
  if running
    then do
      start <- readIORef (ftStart ft)
      now <- getCurrentTime
      pure (realToFrac (diffUTCTime now start))
    else pure 0.0

frameTimerElapsedF32 :: LLFrameTimer -> IO F32
frameTimerElapsedF32 ft = realToFrac <$> frameTimerElapsedF64 ft

frameTimerHasExpired :: LLFrameTimer -> IO Bool
frameTimerHasExpired ft = do
  elapsed <- frameTimerElapsedF64 ft
  expiry <- readIORef (ftExpiry ft)
  pure (expiry > 0 && elapsed >= expiry)

frameTimerSetExpiry :: LLFrameTimer -> F32 -> IO ()
frameTimerSetExpiry ft secs = writeIORef (ftExpiry ft) (realToFrac secs)

frameTimerResetWithExpiry :: LLFrameTimer -> F32 -> IO ()
frameTimerResetWithExpiry ft secs = do
  resetFrameTimer ft
  startFrameTimer ft
  frameTimerSetExpiry ft secs

frameTimerStarted :: LLFrameTimer -> IO Bool
frameTimerStarted ft = readIORef (ftRunning ft)
