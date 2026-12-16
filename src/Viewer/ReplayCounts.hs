{-# LANGUAGE BangPatterns #-}
-- | Replay cursor counts for the per-frame @[TRAJECTORY]@ line: (pos, udp, eqg, resp), where the three counts are the
-- UDP_RECV / EQG_EVENT / HTTP_RESP records in the consumed prefix @[0, pos)@ of the capture.
--
-- MEASUREMENT FIX (laneBox 2026-10-30, Envy ruling on page A175C829), not a frame-path rung: the old
-- 'Viewer.NetworkReplay.replayPosAndCounts' re-counted the whole consumed prefix with three @V.filter@ passes EVERY
-- frame (40,115 records after EOF on the TestVenue rmat2 capture; ~1.2 ms/frame on BoxName, replay legs only, live play 0).
-- Now the counts are running totals, advanced by exactly the slice each 'advanceReplayToFrame' walked, so the per-frame
-- read is O(1). 'prefixCounts' keeps the old definition as the oracle's reference.
--
-- Pure and dependency-light on purpose: @replay-counts-selftest@ QuickChecks 'advanceCounts' against 'prefixCounts'
-- without linking the replay module.
module Viewer.ReplayCounts
  ( RecKind (..)
  , PosCounts (..)
  , zeroCounts
  , advanceCounts
  , prefixCounts
  ) where

import qualified Data.Vector as V

-- | What a record contributes to the counts. Frame markers and every other record type count nothing.
data RecKind = KUdp | KEqg | KResp | KOther
  deriving (Eq, Show)

-- | (pos, udp, eqg, resp). Strict, so a running total never builds a thunk chain across frames.
data PosCounts = PosCounts !Int !Int !Int !Int
  deriving (Eq, Show)

zeroCounts :: PosCounts
zeroCounts = PosCounts 0 0 0 0
{-# INLINE zeroCounts #-}

-- | Advance the running counts from their own pos to @newPos@ by counting only the records in between.
-- @newPos@ below the current pos is a caller bug (the cursor only moves forward; a rewind resets to 'zeroCounts'
-- first): it is answered with the full reference count so the result is still exact.
advanceCounts :: (a -> RecKind) -> V.Vector a -> PosCounts -> Int -> PosCounts
advanceCounts kind recs c@(PosCounts p0 u0 e0 r0) newPos
  | newPos' == p0 = c
  | newPos' < p0  = prefixCounts kind recs newPos'
  | otherwise     = go u0 e0 r0 p0
  where
    newPos' = max 0 (min newPos (V.length recs))
    go !u !e !r !i
      | i >= newPos' = PosCounts newPos' u e r
      | otherwise = case kind (V.unsafeIndex recs i) of
          KUdp   -> go (u + 1) e r (i + 1)
          KEqg   -> go u (e + 1) r (i + 1)
          KResp  -> go u e (r + 1) (i + 1)
          KOther -> go u e r (i + 1)
{-# INLINE advanceCounts #-}

-- | The old per-frame definition (three filters over @V.take pos@), kept as the oracle's reference.
prefixCounts :: (a -> RecKind) -> V.Vector a -> Int -> PosCounts
prefixCounts kind recs pos =
  let prefix = V.take pos recs
      cnt k  = V.length (V.filter (\x -> kind x == k) prefix)
  in PosCounts (V.length prefix) (cnt KUdp) (cnt KEqg) (cnt KResp)
{-# INLINE prefixCounts #-}
