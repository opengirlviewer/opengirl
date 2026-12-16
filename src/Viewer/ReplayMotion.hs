{-# LANGUAGE BangPatterns #-}
-- | Deterministic motion inputs for hermetic network replay.
module Viewer.ReplayMotion
  ( ReplayMotionMode(..)
  , parseReplayMotionMode
  , replayMotionModeName
  , synthMotionInput
  , scriptedCameraOffset
  , motionWitnessDue
  , cameraPathChecksum
  ) where

import Data.Bits (xor)
import Data.Char (toLower)
import Data.Word (Word64)
import Viewer.Camera (InputState(..), Vec3)

data ReplayMotionMode
  = ReplayMotionOff
  | ReplayMotionWalk
  | ReplayMotionOrbitTranslate
  deriving (Eq, Show)

{-# INLINE parseReplayMotionMode #-}
parseReplayMotionMode :: Maybe String -> ReplayMotionMode
parseReplayMotionMode raw = case fmap (map toLower) raw of
  Just "walk"            -> ReplayMotionWalk
  Just "orbit-translate" -> ReplayMotionOrbitTranslate
  _                      -> ReplayMotionOff

{-# INLINE replayMotionModeName #-}
replayMotionModeName :: ReplayMotionMode -> String
replayMotionModeName mode = case mode of
  ReplayMotionOff            -> "off"
  ReplayMotionWalk           -> "walk"
  ReplayMotionOrbitTranslate -> "orbit-translate"

-- The caller writes this result to the SAME inputRef/runModeRef used by real
-- window input, making synthetic and real key state identical downstream.
{-# INLINE synthMotionInput #-}
synthMotionInput :: ReplayMotionMode -> Int -> InputState -> Bool -> (InputState, Bool)
synthMotionInput mode !_frame inp runMode = case mode of
  ReplayMotionWalk ->
    ( inp { isForward = True, isBack = False
          , isLeft = False, isRight = False, isUp = False, isDown = False
          , isStrafeLeft = False, isStrafeRight = False }
    , False )
  _ -> (inp, runMode)

-- Closed translating orbit, derived only from the replay frame counter.
{-# INLINE scriptedCameraOffset #-}
scriptedCameraOffset :: ReplayMotionMode -> Int -> Vec3
scriptedCameraOffset mode frame = case mode of
  ReplayMotionOrbitTranslate ->
    let !phase = fromIntegral (frame `mod` 2400) * (2 * pi / 2400)
    in (12 * cos phase, 0, 12 * sin phase)
  _ -> (0, 0, 0)

-- Prime period avoids aliasing the many 600-frame diagnostics.
{-# INLINE motionWitnessDue #-}
motionWitnessDue :: Int -> Bool
motionWitnessDue frame = frame > 0 && frame `mod` 601 == 0

{-# INLINE cameraPathChecksum #-}
cameraPathChecksum :: Int -> Vec3 -> Word64
cameraPathChecksum frame (x, y, z) = foldl step 14695981039346656037
  [ fromIntegral frame, quant x, quant y, quant z ]
  where
    step !h !v = (h `xor` v) * 1099511628211
    quant v = fromIntegral (round (v * 1000000) :: Int)
