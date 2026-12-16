{-# LANGUAGE ForeignFunctionInterface #-}
-- | C FFI exports for llcharacter — joint hierarchy and animation constants.
module LLCharacter.FFI where

import Foreign.C.Types
import Foreign.C.String
import Data.Int (Int32)
import Data.Word (Word32)

import LLCharacter.Joint
import LLCharacter.HandMotion
import LLCharacter.Gesture
import LLCharacter.KeyframeMotion
import LLCharacter.VisualParam
import LLCharacter.BVHConstants

-- ============================================================
-- Joint constants
-- ============================================================

-- | Get maximum animated joints.
foreign export ccall llchar_max_animated_joints :: IO CInt
llchar_max_animated_joints :: IO CInt
llchar_max_animated_joints = pure (fromIntegral LL_CHARACTER_MAX_ANIMATED_JOINTS)

-- | Get maximum joints per mesh.
foreign export ccall llchar_max_joints_per_mesh :: IO CInt
llchar_max_joints_per_mesh :: IO CInt
llchar_max_joints_per_mesh = pure (fromIntegral LL_CHARACTER_MAX_JOINTS_PER_MESH)

-- | Get maximum priority level.
foreign export ccall llchar_max_priority :: IO CInt
llchar_max_priority :: IO CInt
llchar_max_priority = pure (fromIntegral LL_CHARACTER_MAX_PRIORITY)

-- ============================================================
-- Hand pose enum values
-- ============================================================

-- | Get hand pose count (14).
foreign export ccall llchar_hand_pose_count :: IO CInt
llchar_hand_pose_count :: IO CInt
llchar_hand_pose_count = pure (fromIntegral (fromEnum (maxBound :: EHandPose) + 1))

-- | Get hand pose name from enum value. Caller must free.
foreign export ccall llchar_hand_pose_name :: CInt -> IO CString
llchar_hand_pose_name :: CInt -> IO CString
llchar_hand_pose_name idx
  | idx >= 0 && idx <= fromIntegral (fromEnum (maxBound :: EHandPose)) =
      newCString (show (toEnum (fromIntegral idx) :: EHandPose))
  | otherwise = newCString "INVALID"

-- ============================================================
-- Gesture step types
-- ============================================================

-- | Get gesture step type count.
foreign export ccall llchar_gesture_step_count :: IO CInt
llchar_gesture_step_count :: IO CInt
llchar_gesture_step_count = pure (fromIntegral (fromEnum (maxBound :: EStepType) + 1))

-- ============================================================
-- Animation constants
-- ============================================================

-- | Get max animation duration.
foreign export ccall llchar_max_anim_duration :: IO CFloat
llchar_max_anim_duration :: IO CFloat
llchar_max_anim_duration = pure (realToFrac MAX_ANIM_DURATION)

-- | Get keyframe motion version.
foreign export ccall llchar_keyframe_version :: IO CInt
llchar_keyframe_version :: IO CInt
llchar_keyframe_version = pure (fromIntegral KEYFRAME_MOTION_VERSION)

-- | Get max chain length for IK.
foreign export ccall llchar_max_chain_length :: IO CInt
llchar_max_chain_length :: IO CInt
llchar_max_chain_length = pure (fromIntegral MAX_CHAIN_LENGTH)

-- ============================================================
-- Visual param constants
-- ============================================================

-- | Get max transmitted visual params.
foreign export ccall llchar_max_visual_params :: IO CInt
llchar_max_visual_params :: IO CInt
llchar_max_visual_params = pure (fromIntegral MAX_TRANSMITTED_VISUAL_PARAMS)
