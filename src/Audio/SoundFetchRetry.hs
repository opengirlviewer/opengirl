-- | Retries for a sound asset's GET (Duet 138, 2026-12-17).  Pure apart from
-- the loop's callbacks; no FFI, so a test can link it on any OS.
module Audio.SoundFetchRetry
  ( SoundTry(..)
  , soundRetryDelay
  , retrySoundFetch
  ) where

-- | One try at a sound's GET: the HTTP status, or a transport failure (no reply,
-- timeout, connection reset).
data SoundTry
  = SoundHttp !Int
  | SoundTransport !String
  deriving (Eq, Show)

-- | After try @n@ (0 = the first) of a sound's GET ended as @t@, the seconds to
-- wait before the next try, or Nothing to stop.
--
-- Matches the Second Life Viewer's asset GET (llviewerassetstorage.cpp uses
-- llcorehttp's default options): retry a status 499..599 or a transport error
-- (httpcommon.cpp isRetryable), up to 5 times (_httpinternal.h
-- HTTP_RETRY_COUNT_DEFAULT), waiting min(1 s * 2^n, 5 s) (_httppolicy.cpp
-- retryLater), so 1, 2, 4, 5, 5 s.  Anything else (404, 403, ...) is final.
-- Before this, one failed try left the sound SEFailed for the session: a
-- single 503 under load meant it never played again.
soundRetryDelay :: Int -> SoundTry -> Maybe Double
soundRetryDelay n t
  | n >= soundRetries = Nothing
  | retryable = Just (min 5 (2 ^ n))
  | otherwise = Nothing
  where
    soundRetries = 5
    retryable = case t of
      SoundHttp st -> st >= 499 && st <= 599
      SoundTransport _ -> True

-- | Run a sound GET, retrying as 'soundRetryDelay' says; @pause@ sleeps between
-- tries (outside any HTTP slot).  Returns the last try's outcome.
retrySoundFetch :: (Double -> IO ()) -> (Int -> IO SoundTry) -> IO SoundTry
retrySoundFetch pause oneTry = go 0
  where
    go n = do
      t <- oneTry n
      case t of
        SoundHttp 200 -> pure t
        _ -> case soundRetryDelay n t of
          Nothing -> pure t
          Just secs -> pause secs >> go (n + 1)
