-- | QuickCheck properties for LLCharacter modules.
module LLCharacter.Properties (llcharacterProperties) where

import Test.QuickCheck
import QCReplay (qcReplay)
import LLCharacter.Joint
import LLCharacter.JointState
import LLCharacter.Motion
import LLCharacter.AnimationStates
import LLCharacter.BVHConstants
import LLCharacter.HandMotion
import LLCharacter.Gesture
import LLCharacter.Pose
import LLCharacter.KeyframeMotion
import LLCharacter.VisualParam
import LLCharacter.StateMachine

llcharacterProperties :: IO Bool
llcharacterProperties = do
  let qc name prop = do
        putStrLn $ "  " ++ name ++ "..."
        qcReplay name prop
  results <- sequence
    [ qc "joint_priority_enum"       (property prop_joint_priority_enum)
    , qc "joint_dirty_flags"         (property prop_joint_dirty_flags)
    , qc "joint_support_enum"        (property prop_joint_support_enum)
    , qc "joint_constants"           (property prop_joint_constants)
    , qc "joint_state_blend_enum"    (property prop_blend_phase_enum)
    , qc "joint_usage_flags"         (property prop_joint_usage_flags)
    , qc "motion_blend_enum"         (property prop_motion_blend_enum)
    , qc "motion_init_enum"          (property prop_motion_init_enum)
    , qc "max_concurrent_anims"      (property prop_max_concurrent_anims)
    , qc "bvh_constraint_enum"       (property prop_bvh_constraint_enum)
    , qc "bvh_target_enum"           (property prop_bvh_target_enum)
    , qc "bvh_max_duration"          (property prop_bvh_max_duration)
    , qc "hand_pose_enum"            (property prop_hand_pose_enum)
    , qc "gesture_step_enum"         (property prop_gesture_step_enum)
    , qc "gesture_flags"             (property prop_gesture_flags)
    , qc "pose_constants"            (property prop_pose_constants)
    , qc "keyframe_asset_enum"       (property prop_keyframe_asset_enum)
    , qc "keyframe_interp_enum"      (property prop_keyframe_interp_enum)
    , qc "keyframe_constants"        (property prop_keyframe_constants)
    , qc "visual_param_sex_enum"     (property prop_visual_param_sex_enum)
    , qc "visual_param_group_enum"   (property prop_visual_param_group_enum)
    , qc "visual_param_location"     (property prop_visual_param_location)
    , qc "visual_param_max_transmitted" (property prop_visual_param_max)
    , qc "state_machine_types"       (property prop_state_machine_types)
    ]
  let n = length results; p = length (filter id results)
  putStrLn $ "  LLCharacter: " ++ show p ++ "/" ++ show n ++ " passed"
  return (and results)

prop_joint_priority_enum :: Bool
prop_joint_priority_enum = length ([minBound..maxBound] :: [JointPriority]) == 7

prop_joint_dirty_flags :: Bool
prop_joint_dirty_flags = [minBound..maxBound] == [MATRIX_DIRTY, ROTATION_DIRTY, POSITION_DIRTY]

prop_joint_support_enum :: Bool
prop_joint_support_enum = [minBound..maxBound] == [SUPPORT_BASE, SUPPORT_EXTENDED]

prop_joint_constants :: Bool
prop_joint_constants =
  LL_CHARACTER_MAX_ANIMATED_JOINTS == 216
  && LL_MAX_JOINTS_PER_MESH_OBJECT == 110
  && LL_CHARACTER_MAX_PRIORITY == 7

prop_blend_phase_enum :: Bool
prop_blend_phase_enum = length ([minBound..maxBound] :: [BlendPhase]) == 4

prop_joint_usage_flags :: Bool
prop_joint_usage_flags =
  JOINT_USAGE_POS == 1 && JOINT_USAGE_ROT == 2 && JOINT_USAGE_SCALE == 4

prop_motion_blend_enum :: Bool
prop_motion_blend_enum = [minBound..maxBound] == [NORMAL_BLEND, ADDITIVE_BLEND]

prop_motion_init_enum :: Bool
prop_motion_init_enum = [minBound..maxBound] == [STATUS_FAILURE, STATUS_SUCCESS, STATUS_HOLD]

prop_max_concurrent_anims :: Bool
prop_max_concurrent_anims = MAX_CONCURRENT_ANIMS == 16

prop_bvh_constraint_enum :: Bool
prop_bvh_constraint_enum = [minBound..maxBound] == [CONSTRAINT_TYPE_POINT, CONSTRAINT_TYPE_PLANE]

prop_bvh_target_enum :: Bool
prop_bvh_target_enum = [minBound..maxBound] == [CONSTRAINT_TARGET_TYPE_BODY, CONSTRAINT_TARGET_TYPE_GROUND]

prop_bvh_max_duration :: Bool
prop_bvh_max_duration = MAX_ANIM_DURATION == 60.0

prop_hand_pose_enum :: Bool
prop_hand_pose_enum = length ([minBound..maxBound] :: [EHandPose]) == 14

prop_gesture_step_enum :: Bool
prop_gesture_step_enum = length ([minBound..maxBound] :: [EStepType]) == 5

prop_gesture_flags :: Bool
prop_gesture_flags =
  ANIM_FLAG_STOP == 0x01 && WAIT_FLAG_ALL_ANIM == 0x02

prop_pose_constants :: Bool
prop_pose_constants = JSB_NUM_JOINT_STATES == 6

prop_keyframe_asset_enum :: Bool
prop_keyframe_asset_enum = length ([minBound..maxBound] :: [AssetStatus]) == 5

prop_keyframe_interp_enum :: Bool
prop_keyframe_interp_enum = [minBound..maxBound] == [IT_STEP, IT_LINEAR, IT_SPLINE]

prop_keyframe_constants :: Bool
prop_keyframe_constants =
  KEYFRAME_MOTION_VERSION == 1 && MAX_CHAIN_LENGTH == 4

prop_visual_param_sex_enum :: Bool
prop_visual_param_sex_enum = length ([minBound..maxBound] :: [ESex]) == 3

prop_visual_param_group_enum :: Bool
prop_visual_param_group_enum = length ([minBound..maxBound] :: [EVisualParamGroup]) == 4

prop_visual_param_location :: Bool
prop_visual_param_location = length ([minBound..maxBound] :: [EParamLocation]) == 4

prop_visual_param_max :: Bool
prop_visual_param_max = MAX_TRANSMITTED_VISUAL_PARAMS == 255

prop_state_machine_types :: Bool
prop_state_machine_types =
  let s = FSMState 1 "test"
      t = FSMTransition 2 "trans"
  in fsmStateId s == 1 && fsmTransId t == 2
