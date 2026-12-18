-- | The slow seed re-try that runs once a region's fast seed-capability tries
-- ('Viewer.Capabilities.requestCapabilities') have given up and the region has no event
-- queue. 'Viewer.EventQueueManager' runs it on its seed re-fetch worker. Everything it touches
-- comes in through 'SeedRetry', so the schedule and the user lines are tested without a
-- network (test/SeedRetry). Duet queue item 140.
-- PIN class FREE: POD in/out; the caller's callbacks decide which thread does what.
module Viewer.SeedRetry
  ( SeedRetry(..)
  , SeedRetryEnd(..)
  , runSeedRetry
  , seedRetryDelayUs
  , seedRetryLostLine
  , seedRetryBackLine
  ) where

import qualified Data.Map.Strict as Map

data SeedRetry = SeedRetry
  { srPost     :: IO (Either String (Map.Map String String))  -- ^ one seed POST ('requestCapabilitiesOnce')
  , srSleepUs  :: Int -> IO ()                                -- ^ wait between tries
  , srNowSec   :: IO Double                                   -- ^ monotonic clock, seconds
  , srStop     :: IO (Maybe String)                           -- ^ Just why = stop now (region changed, TP owns the queue, ...)
  , srOnFail   :: String -> IO ()                             -- ^ one failed try (log + session-death evidence)
  , srGotCaps  :: Map.Map String String -> IO ()              -- ^ fresh caps that carry EventQueueGet
  , srTellUser :: String -> IO ()                             -- ^ a line the user sees
  }

data SeedRetryEnd = SeedRetryGotQueue | SeedRetryStopped String
  deriving (Eq, Show)

-- | Wait after the try with this index (0-based): 2 s for the first minute (30 tries), 10 s
-- until about ten minutes, then 30 s for as long as the region is current. It never stops on a
-- count: the caller's 'srStop' ends it (region changed, queue running, TP owns the queue,
-- session ended). For comparison, the Second Life Viewer makes 31 quick tries and then stops
-- for good (llviewerregion.cpp:99, :297-302).
seedRetryDelayUs :: Int -> Int
seedRetryDelayUs attempt
  | attempt < 30 = 2000000
  | attempt < 84 = 10000000
  | otherwise    = 30000000

-- | Failing this long before the user hears about it: a short hiccup stays quiet.
seedRetryTellAfterSec :: Double
seedRetryTellAfterSec = 20

seedRetryLostLine :: String
-- Envy 12-17: the plain toast text (no forced logout; the player decides).
seedRetryLostLine = "Lost the connection to this region's services. Retrying. If it doesn't come back,"
                    ++ " log in again."

seedRetryBackLine :: String
seedRetryBackLine = "The connection to this region is back."

runSeedRetry :: SeedRetry -> IO SeedRetryEnd
runSeedRetry sr = do
  t0 <- srNowSec sr
  go t0 False (0 :: Int)
  where
    go t0 told attempt = do
      stop <- srStop sr
      case stop of
        Just why -> pure (SeedRetryStopped why)
        Nothing -> do
          r <- srPost sr
          case r of
            Right fresh | Map.member "EventQueueGet" fresh -> do
              srGotCaps sr fresh
              if told then srTellUser sr seedRetryBackLine else pure ()
              pure SeedRetryGotQueue
            Right _ -> failed t0 told attempt "Seed re-fetch returned no EventQueueGet — sim has released this agent"
            Left e  -> failed t0 told attempt ("Seed re-fetch failed: " ++ e)
    failed t0 told attempt msg = do
      srOnFail sr msg
      now <- srNowSec sr
      told' <- if not told && now - t0 >= seedRetryTellAfterSec
                 then srTellUser sr seedRetryLostLine >> pure True
                 else pure told
      srSleepUs sr (seedRetryDelayUs attempt)
      go t0 told' (attempt + 1)
