-- | QuickCheck properties for LLAppearance modules.
module LLAppearance.Properties (llappearanceProperties) where

import Test.QuickCheck
import QCReplay (qcReplay)
import LLAppearance.AppearanceDefines
import LLAppearance.WearableType
import LLAppearance.AvatarJoint
import LLAppearance.TexLayer

llappearanceProperties :: IO Bool
llappearanceProperties = do
  let qc name prop = do
        putStrLn $ "  " ++ name ++ "..."
        qcReplay name prop
  results <- sequence
    [ qc "texture_index_enum"     (property prop_texture_index_enum)
    , qc "baked_index_enum"       (property prop_baked_index_enum)
    , qc "mesh_index_enum"        (property prop_mesh_index_enum)
    , qc "tex_num_indices"        (property prop_tex_num_indices)
    , qc "avatar_hover"           (property prop_avatar_hover)
    , qc "wearable_type_enum"     (property prop_wearable_type_enum)
    , qc "wearable_count"         (property prop_wearable_count)
    , qc "max_clothing_layers"    (property prop_max_clothing_layers)
    , qc "joint_pick_enum"        (property prop_joint_pick_enum)
    , qc "render_pass_enum"       (property prop_render_pass_enum)
    , qc "joint_components_enum"  (property prop_joint_components_enum)
    , qc "tex_render_pass_enum"   (property prop_tex_render_pass_enum)
    , qc "color_operation_enum"   (property prop_color_operation_enum)
    , qc "max_color_values"       (property prop_max_color_values)
    ]
  let n = length results; p = length (filter id results)
  putStrLn $ "  LLAppearance: " ++ show p ++ "/" ++ show n ++ " passed"
  return (and results)

prop_texture_index_enum :: Bool
prop_texture_index_enum = length ([minBound..maxBound] :: [ETextureIndex]) == 45

prop_baked_index_enum :: Bool
prop_baked_index_enum = length ([minBound..maxBound] :: [EBakedTextureIndex]) == 11

prop_mesh_index_enum :: Bool
prop_mesh_index_enum = length ([minBound..maxBound] :: [EMeshIndex]) == 8

prop_tex_num_indices :: Bool
prop_tex_num_indices = TEX_NUM_INDICES == 45 && BAKED_NUM_INDICES == 11

prop_avatar_hover :: Bool
prop_avatar_hover = AVATAR_HOVER == 11001

prop_wearable_type_enum :: Bool
prop_wearable_type_enum = length ([minBound..maxBound] :: [EWearableType]) == 17

prop_wearable_count :: Bool
prop_wearable_count = WT_COUNT == 17

prop_max_clothing_layers :: Bool
prop_max_clothing_layers = MAX_CLOTHING_LAYERS == 60

prop_joint_pick_enum :: Bool
prop_joint_pick_enum = length ([minBound..maxBound] :: [LLJointPickName]) == 7

prop_render_pass_enum :: Bool
prop_render_pass_enum = length ([minBound..maxBound] :: [AvatarRenderPass]) == 3

prop_joint_components_enum :: Bool
prop_joint_components_enum = length ([minBound..maxBound] :: [JointComponents]) == 3

prop_tex_render_pass_enum :: Bool
prop_tex_render_pass_enum = [minBound..maxBound] == [RP_COLOR, RP_BUMP, RP_SHINE]

prop_color_operation_enum :: Bool
prop_color_operation_enum = [minBound..maxBound] == [OP_ADD, OP_MULTIPLY, OP_BLEND]

prop_max_color_values :: Bool
prop_max_color_values = MAX_COLOR_VALUES == 20
