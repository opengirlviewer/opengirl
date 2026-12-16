{-# LANGUAGE ScopedTypeVariables #-}
-- | QuickCheck properties for LLPrimitive modules.
module LLPrimitive.Properties
  ( llprimitiveProperties
  ) where

import Test.QuickCheck
import QCReplay (qcReplay)

import LLPrimitive.LegacyObjectTypes
import LLPrimitive.LSLConstants
import LLPrimitive.Material
import LLPrimitive.MaterialId
import LLPrimitive.MaterialTable
import LLPrimitive.MediaEntry
import qualified LLPrimitive.ObjectFlags as OF
import LLPrimitive.Primitive
import LLPrimitive.PrimLinkInfo
import LLPrimitive.PrimTextureList
import LLPrimitive.TextureAnim
import LLPrimitive.TextureEntry
import LLPrimitive.TreeCommon
import LLPrimitive.TreeParams
import LLPrimitive.GLTFMaterial
import LLPrimitive.VolumeMessage
import LLPrimitive.MaterialCodes

-- | Run all llprimitive property tests.
llprimitiveProperties :: IO Bool
llprimitiveProperties = do
  let qc name prop = do
        putStrLn $ "  " ++ name ++ "..."
        qcReplay name prop
  results <- sequence
    [ -- LegacyObjectTypes
      qc "legacy_object_types"         (property prop_legacy_object_types)
      -- LSLConstants
    , qc "lsl_agent_flags"             (property prop_lsl_agent_flags)
    , qc "lsl_prim_types"              (property prop_lsl_prim_types)
    , qc "lsl_materials"               (property prop_lsl_materials)
    , qc "lsl_bump_range"              (property prop_lsl_bump_range)
    , qc "lsl_link_constants"          (property prop_lsl_link_constants)
    , qc "lsl_changed_flags"           (property prop_lsl_changed_flags)
      -- Material
    , qc "mat_default_empty"           (property prop_mat_default_empty)
    , qc "mat_specular_exponent"       (property prop_mat_specular_exponent)
    , qc "mat_alpha_mode_enum"         (property prop_mat_alpha_mode_enum)
      -- MaterialId
    , qc "matid_null"                  (property prop_matid_null)
      -- MaterialTable
    , qc "mattable_friction_range"     (property prop_mattable_friction_range)
    , qc "mattable_restitution_range"  (property prop_mattable_restitution_range)
    , qc "mattable_density"            (property prop_mattable_density)
    , qc "mattable_default_info"       (property prop_mattable_default_info)
      -- MaterialCodes
    , qc "mcode_range"                 (property prop_mcode_range)
      -- MediaEntry
    , qc "media_controls_enum"         (property prop_media_controls_enum)
    , qc "media_default_perms"         (property prop_media_default_perms)
    , qc "media_size_limits"           (property prop_media_size_limits)
      -- ObjectFlags
    , qc "objflags_bitfield"           (property prop_objflags_bitfield)
    , qc "objflags_combined"           (property prop_objflags_combined)
    , qc "objflags_havok_enum"         (property prop_objflags_havok_enum)
      -- Primitive
    , qc "prim_geom_enum"              (property prop_prim_geom_enum)
    , qc "prim_network_data_enum"      (property prop_prim_network_data_enum)
    , qc "prim_flags"                  (property prop_prim_flags)
    , qc "prim_light_defaults"         (property prop_prim_light_defaults)
    , qc "prim_flexible_defaults"      (property prop_prim_flexible_defaults)
    , qc "prim_sculpt_defaults"        (property prop_prim_sculpt_defaults)
    , qc "prim_reflection_probe"       (property prop_prim_reflection_probe)
      -- PrimLinkInfo
    , qc "primlink_can_link"           (property prop_primlink_can_link)
    , qc "primlink_constants"          (property prop_primlink_constants)
      -- PrimTextureList
    , qc "ptl_new_size"                (property prop_ptl_new_size)
    , qc "ptl_get_texture"             (property prop_ptl_get_texture)
    , qc "ptl_resize"                  (property prop_ptl_resize)
      -- TextureAnim
    , qc "texanim_flags"               (property prop_texanim_flags)
    , qc "texanim_default"             (property prop_texanim_default)
      -- TextureEntry
    , qc "texentry_default"            (property prop_texentry_default)
    , qc "texentry_bump_extract"       (property prop_texentry_bump_extract)
    , qc "texentry_masks"              (property prop_texentry_masks)
    , qc "texentry_texgen_enum"        (property prop_texentry_texgen_enum)
      -- TreeCommon
    , qc "tree_gene_scale"             (property prop_tree_gene_scale)
    , qc "tree_gene_twist"             (property prop_tree_gene_twist)
    , qc "tree_gene_default"           (property prop_tree_gene_default)
      -- TreeParams
    , qc "tree_shape_enum"             (property prop_tree_shape_enum)
    , qc "tree_params_default"         (property prop_tree_params_default)
      -- GLTFMaterial
    , qc "gltf_alpha_mode_enum"        (property prop_gltf_alpha_mode_enum)
    , qc "gltf_texture_info_enum"      (property prop_gltf_texture_info_enum)
    , qc "gltf_default_material"       (property prop_gltf_default_material)
    , qc "gltf_default_transform"      (property prop_gltf_default_transform)
      -- VolumeMessage
    , qc "vol_constrain_profile"       prop_vol_constrain_profile
    , qc "vol_constrain_path"          prop_vol_constrain_path
    ]
  let numTotal = length results
      numPassed = length (filter id results)
  putStrLn $ "  LLPrimitive: " ++ show numPassed ++ "/" ++ show numTotal ++ " passed"
  return (and results)

-- LegacyObjectTypes
prop_legacy_object_types :: Bool
prop_legacy_object_types =
  LEGACY_PLAYER == 0x63 && LEGACY_TREE == 0x54 && LEGACY_TREE_NEW == 0x52
  && LEGACY_GRASS == 0x64 && LEGACY_PART_SYS == 0x50
  && LEGACY_PRIMITIVE_VOLUME == 0x76

-- LSLConstants
prop_lsl_agent_flags :: Bool
prop_lsl_agent_flags =
  AGENT_FLYING == 0x0001 && AGENT_ATTACHMENTS == 0x0002
  && AGENT_AUTOPILOT == 0x2000

prop_lsl_prim_types :: Bool
prop_lsl_prim_types =
  LSL_PRIM_TYPE_BOX == 0 && LSL_PRIM_TYPE_SCULPT == 7

prop_lsl_materials :: Bool
prop_lsl_materials =
  LSL_PRIM_MATERIAL_STONE == 0 && LSL_PRIM_MATERIAL_LIGHT == 7

prop_lsl_bump_range :: Bool
prop_lsl_bump_range =
  LSL_PRIM_BUMP_NONE == 0 && LSL_PRIM_BUMP_WEAVE == 17

prop_lsl_link_constants :: Bool
prop_lsl_link_constants =
  LSL_LINK_ROOT == 1 && LSL_LINK_THIS == (-4)
  && LSL_ALL_SIDES == (-1)

prop_lsl_changed_flags :: Bool
prop_lsl_changed_flags =
  CHANGED_NONE == 0 && CHANGED_MEDIA == 0x800

-- Material
prop_mat_default_empty :: Bool
prop_mat_default_empty = matIsEmpty defaultMaterial

prop_mat_specular_exponent :: Bool
prop_mat_specular_exponent =
  DEFAULT_SPECULAR_LIGHT_EXPONENT == 51

prop_mat_alpha_mode_enum :: Bool
prop_mat_alpha_mode_enum =
  [minBound .. maxBound] ==
    [ DIFFUSE_ALPHA_MODE_NONE, DIFFUSE_ALPHA_MODE_BLEND
    , DIFFUSE_ALPHA_MODE_MASK, DIFFUSE_ALPHA_MODE_EMISSIVE
    , DIFFUSE_ALPHA_MODE_DEFAULT ]

-- MaterialId
prop_matid_null :: Bool
prop_matid_null = materialIDIsNull nullMaterialID

-- MaterialTable
prop_mattable_friction_range :: Bool
prop_mattable_friction_range =
  FRICTION_MIN <= FRICTION_GLASS && FRICTION_RUBBER <= FRICTION_MAX

prop_mattable_restitution_range :: Bool
prop_mattable_restitution_range =
  RESTITUTION_MIN <= RESTITUTION_LIGHT && RESTITUTION_RUBBER <= RESTITUTION_MAX

prop_mattable_density :: Bool
prop_mattable_density =
  DEFAULT_OBJECT_DENSITY == 1000.0
  && LEGACY_DEFAULT_OBJECT_DENSITY == 10.0
  && DEFAULT_AVATAR_DENSITY == 445.3

prop_mattable_default_info :: Bool
prop_mattable_default_info =
  miFriction defaultMaterialInfo == FRICTION_STONE
  && miRestitution defaultMaterialInfo == RESTITUTION_STONE

-- MaterialCodes
prop_mcode_range :: Bool
prop_mcode_range =
  LL_MCODE_STONE == 0 && LL_MCODE_LIGHT == 7
  && LL_MCODE_END == 8 && LL_MCODE_MASK == 0x0F

-- MediaEntry
prop_media_controls_enum :: Bool
prop_media_controls_enum =
  [minBound .. maxBound] == [MEDIA_STANDARD, MEDIA_MINI]

prop_media_default_perms :: Bool
prop_media_default_perms =
  mePermsInteract defaultMediaEntry == MEDIA_PERM_ALL
  && mePermsControl defaultMediaEntry == MEDIA_PERM_ALL

prop_media_size_limits :: Bool
prop_media_size_limits =
  MAX_URL_LENGTH == 1024 && MAX_WIDTH_PIXELS == 2048

-- ObjectFlags
prop_objflags_bitfield :: Bool
prop_objflags_bitfield =
  OF.FLAGS_USE_PHYSICS == 0x1 && OF.FLAGS_PHANTOM == 0x400
  && OF.FLAGS_TEMPORARY_ON_REZ == 0x20000000

prop_objflags_combined :: Bool
prop_objflags_combined =
  OF.FLAGS_LOCAL == (OF.FLAGS_ANIM_SOURCE + OF.FLAGS_CAMERA_SOURCE)

prop_objflags_havok_enum :: Bool
prop_objflags_havok_enum =
  [minBound .. maxBound] == [OF.HJT_INVALID, OF.HJT_HINGE, OF.HJT_POINT, OF.HJT_EOF]

-- Primitive
prop_prim_geom_enum :: Bool
prop_prim_geom_enum =
  length ([minBound .. maxBound] :: [LLGeomType]) == 8

prop_prim_network_data_enum :: Bool
prop_prim_network_data_enum =
  length ([minBound .. maxBound] :: [NetworkDataType]) == 9

prop_prim_flags :: Bool
prop_prim_flags =
  PRIM_FLAG_PHANTOM == 0x1 && PRIM_FLAG_SITTING_ON_GROUND == 0x200

prop_prim_light_defaults :: Bool
prop_prim_light_defaults =
  lpRadius defaultLightParams == LIGHT_DEFAULT_RADIUS
  && lpFalloff defaultLightParams == LIGHT_DEFAULT_FALLOFF

prop_prim_flexible_defaults :: Bool
prop_prim_flexible_defaults =
  fdSimulateLOD defaultFlexibleData == FLEXIBLE_OBJECT_DEFAULT_NUM_SECTIONS

prop_prim_sculpt_defaults :: Bool
prop_prim_sculpt_defaults =
  spSculptType defaultSculptParams == 0

prop_prim_reflection_probe :: Bool
prop_prim_reflection_probe =
  RP_FLAG_BOX_VOLUME == 0x01 && RP_FLAG_DYNAMIC == 0x02 && RP_FLAG_MIRROR == 0x04

-- PrimLinkInfo
prop_primlink_can_link :: Bool
prop_primlink_can_link =
  canLink 50.0 1.0 1.0  -- 52 < 56 (54 + 2)
  && not (canLink 55.0 1.0 1.0)  -- 57 > 56

prop_primlink_constants :: Bool
prop_primlink_constants =
  MAX_OBJECT_SPAN == 54.0 && MAX_PRIMS_PER_OBJECT == 256

-- PrimTextureList
prop_ptl_new_size :: Bool
prop_ptl_new_size =
  ptlSize (newPrimTextureList 6) == 6

prop_ptl_get_texture :: Bool
prop_ptl_get_texture =
  ptlGetTexture (newPrimTextureList 3) 0 == Just defaultTextureEntry
  && ptlGetTexture (newPrimTextureList 3) 5 == Nothing

prop_ptl_resize :: Bool
prop_ptl_resize =
  let ptl = newPrimTextureList 3
      grown = ptlSetSize ptl 6
      shrunk = ptlSetSize ptl 1
  in ptlSize grown == 6 && ptlSize shrunk == 1

-- TextureAnim
prop_texanim_flags :: Bool
prop_texanim_flags =
  TA_ON == 0x01 && TA_LOOP == 0x02 && TA_ROTATE == 0x20 && TA_SCALE == 0x40

prop_texanim_default :: Bool
prop_texanim_default =
  taMode defaultTextureAnim == 0 && taRate defaultTextureAnim == 1.0

-- TextureEntry
prop_texentry_default :: Bool
prop_texentry_default =
  teScaleS defaultTextureEntry == 1.0
  && teScaleT defaultTextureEntry == 1.0
  && teGlow defaultTextureEntry == 0.0

prop_texentry_bump_extract :: Bool
prop_texentry_bump_extract =
  let te = defaultTextureEntry { teBump = 0xE5 }  -- bump=5, fullbright=1, shiny=3
  in teGetBumpMap te == 5
  && teGetFullbright te
  && teGetShiny te == 3

prop_texentry_masks :: Bool
prop_texentry_masks =
  TEM_BUMP_MASK == 0x1F && TEM_SHINY_MASK == 0x03
  && TEM_BUMPMAP_COUNT == 32

prop_texentry_texgen_enum :: Bool
prop_texentry_texgen_enum =
  length ([minBound .. maxBound] :: [ETexGen]) == 4

-- TreeCommon
prop_tree_gene_scale :: Bool
prop_tree_gene_scale =
  geneScaleMeters defaultTreeGene == 1.0

prop_tree_gene_twist :: Bool
prop_tree_gene_twist =
  geneTwistDegrees defaultTreeGene == 0.0

prop_tree_gene_default :: Bool
prop_tree_gene_default =
  tgBranches defaultTreeGene == 3 && tgMaxDepth defaultTreeGene == 3

-- TreeParams
prop_tree_shape_enum :: Bool
prop_tree_shape_enum =
  length ([minBound .. maxBound] :: [EShapeRatio]) == 9

prop_tree_params_default :: Bool
prop_tree_params_default =
  tpLevels defaultTreeParams == 3 && tpShape defaultTreeParams == SR_CONICAL

-- GLTFMaterial
prop_gltf_alpha_mode_enum :: Bool
prop_gltf_alpha_mode_enum =
  [minBound .. maxBound] == [ALPHA_MODE_OPAQUE, ALPHA_MODE_BLEND, ALPHA_MODE_MASK]

prop_gltf_texture_info_enum :: Bool
prop_gltf_texture_info_enum =
  length ([minBound .. maxBound] :: [TextureInfo]) == 4

prop_gltf_default_material :: Bool
prop_gltf_default_material =
  gltfAlphaMode defaultGLTFMaterial == ALPHA_MODE_OPAQUE
  && gltfMetallicFactor defaultGLTFMaterial == 1.0
  && not (gltfDoubleSided defaultGLTFMaterial)

prop_gltf_default_transform :: Bool
prop_gltf_default_transform =
  ttScaleX defaultTextureTransform == 1.0
  && ttScaleY defaultTextureTransform == 1.0
  && ttRotation defaultTextureTransform == 0.0

-- VolumeMessage
prop_vol_constrain_profile :: Property
prop_vol_constrain_profile = forAll arbitrary $ \(x :: Float) ->
  let c = constrainProfileParam x
  in c >= 0.0 && c <= 1.0

prop_vol_constrain_path :: Property
prop_vol_constrain_path = forAll arbitrary $ \(x :: Float) ->
  let c = constrainPathParam x
  in c >= (-1.0) && c <= 1.0
