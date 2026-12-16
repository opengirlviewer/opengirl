-- | When the viewer asks the region which parcel the avatar stands in (ParcelPropertiesRequest).
--
-- Two triggers: the TICK (frame 30, then every 900 frames) and a sit/stand FLIP (the avatar's
-- seated-ness differs from the last request sent), which asks at once so the parcel and sky follow
-- a sit. A seated avatar's position is seat-relative, so the caller can only ask once the seat's
-- parent chain resolves to a world point. Until 11-11 an unresolvable seat retried that resolve on
-- EVERY frame (Envy's r3 READ, follow-up 2). Now a failed flip retries after 15 frames, then 30,
-- 60, ... capped at 900 (about 10 tries in the first minute instead of 3600). The wait is kept per
-- seat parent: sitting on a different seat, or standing up, asks at once again.
--
-- Render thread only (the frame loop in app/OpenGirl.hs owns the one IORef holding this state).
module Viewer.ParcelPoll
  ( ParcelPollState(..)
  , PollWhy(..)
  , initialParcelPoll
  , parcelPollDue
  , parcelPollAfter
  , parcelPollFirstGap
  , parcelPollMaxGap
  ) where

-- | @p@ is the avatar's seat parent id (0 = not seated).
data ParcelPollState p = ParcelPollState
  { ppSentSeat :: !(Maybe Bool)
    -- ^ seated-ness of the last request SENT (Nothing = none sent yet)
  , ppWaitFor  :: !(Maybe (p, Int, Int))
    -- ^ an unresolvable seat parent: (parent id, earliest retry frame, the gap after the next miss)
  } deriving (Eq, Show)

data PollWhy = PollTick | PollFlip
  deriving (Eq, Show)

{-# INLINE initialParcelPoll #-}
initialParcelPoll :: ParcelPollState p
initialParcelPoll = ParcelPollState { ppSentSeat = Nothing, ppWaitFor = Nothing }

{-# INLINE parcelPollFirstGap #-}
parcelPollFirstGap :: Int
parcelPollFirstGap = 15

{-# INLINE parcelPollMaxGap #-}
parcelPollMaxGap :: Int
parcelPollMaxGap = 900

-- | Should this frame try a request? @parent@ = the avatar's seat parent id (Nothing = no avatar).
{-# INLINE parcelPollDue #-}
parcelPollDue :: (Eq p, Num p) => Int -> Maybe p -> ParcelPollState p -> Maybe PollWhy
parcelPollDue frame parent st
  | flipping && not waiting = Just PollFlip
  | tick                    = Just PollTick
  | otherwise               = Nothing
  where
    tick = frame == 30 || (frame > 30 && frame `mod` 900 == 0)
    seatNow = fmap (/= 0) parent
    flipping = frame > 30 && seatNow /= Nothing && seatNow /= ppSentSeat st
    waiting = case ppWaitFor st of
      Just (p, nextF, _) -> Just p == parent && frame < nextF
      Nothing -> False

-- | The state after a try. @sent@ = the world point resolved and the request went out.
{-# INLINE parcelPollAfter #-}
parcelPollAfter :: (Eq p, Num p) => Int -> Maybe p -> Bool -> ParcelPollState p -> ParcelPollState p
parcelPollAfter _ parent True _ =
  ParcelPollState { ppSentSeat = fmap (/= 0) parent, ppWaitFor = Nothing }
parcelPollAfter frame parent False st = case parent of
  Nothing -> st
  Just p ->
    let gap = case ppWaitFor st of
          Just (q, _, g) | q == p -> g
          _ -> parcelPollFirstGap
    in st { ppWaitFor = Just (p, frame + gap, min parcelPollMaxGap (2 * gap)) }
