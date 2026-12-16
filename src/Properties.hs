{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | Layer 7: QuickCheck properties for the SL -> Vulkan transform pipeline.
--
-- Every exported function in TransformModel has at least one property here.
-- If Haskell and C++ disagree, Haskell wins.

module Properties
  ( -- * All properties as a named list
    allProperties

    -- * Individual properties
  , prop_roundTrip_slToEngine
  , prop_roundTrip_engineToSL
  , prop_unitQuat_preserved
  , prop_rotation_preserves_length
  , prop_identity_parent
  , prop_modelMatrix_xAxis
  , prop_camera_zero_heading
  , prop_buildAgentUpdate_known
  ) where

import Test.QuickCheck hiding (allProperties)
import Linear
import TransformModel

------------------------------------------------------------------------
-- Approximate equality helpers
------------------------------------------------------------------------

-- | Floating-point approximate equality with tolerance 1e-3.
approxEq :: Float -> Float -> Bool
approxEq a b = abs (a - b) < 1e-3

v3ApproxEq :: V3 Float -> V3 Float -> Bool
v3ApproxEq (V3 a1 a2 a3) (V3 b1 b2 b3) =
  approxEq a1 b1 && approxEq a2 b2 && approxEq a3 b3

posApproxEq :: Pos s -> Pos s -> Bool
posApproxEq (Pos a) (Pos b) = v3ApproxEq a b

------------------------------------------------------------------------
-- Arbitrary instances
------------------------------------------------------------------------

instance Arbitrary (V3 Float) where
  arbitrary = V3 <$> arbitrary <*> arbitrary <*> arbitrary

instance Arbitrary (Pos SL) where
  arbitrary = Pos <$> (V3 <$> arbitrary <*> arbitrary <*> arbitrary)

instance Arbitrary (Pos Engine) where
  arbitrary = Pos <$> (V3 <$> arbitrary <*> arbitrary <*> arbitrary)

instance Arbitrary (Rot SL) where
  arbitrary = do
    w <- arbitrary
    x <- arbitrary
    y <- arbitrary
    z <- arbitrary
    let q = Quaternion w (V3 x y z)
        len = norm q
    if len < 0.0001
      then return (Rot (Quaternion 1 (V3 0 0 0)))  -- fallback to identity
      else return (Rot (signorm q))

instance Arbitrary (Scale SL) where
  arbitrary = Scale <$> (V3 <$> pos <*> pos <*> pos)
    where pos = abs <$> (arbitrary `suchThat` (\x -> abs x > (0.001 :: Float)))

instance Arbitrary CameraOffset where
  arbitrary = CameraOffset <$> (V3 <$> arbitrary <*> arbitrary <*> arbitrary)

------------------------------------------------------------------------
-- Properties
------------------------------------------------------------------------

-- | Round-trip: engineToSL . slToEngine == id for any Pos SL.
prop_roundTrip_slToEngine :: Pos SL -> Bool
prop_roundTrip_slToEngine p =
  posApproxEq (engineToSL (slToEngine p)) p

-- | Round-trip: slToEngine . engineToSL == id for any Pos Engine.
prop_roundTrip_engineToSL :: Pos Engine -> Bool
prop_roundTrip_engineToSL p =
  posApproxEq (slToEngine (engineToSL p)) p

-- | Hamilton product of two unit quaternions produces a unit quaternion.
prop_unitQuat_preserved :: Rot SL -> Rot SL -> Bool
prop_unitQuat_preserved r1 r2 =
  let Rot q = hamiltonProduct r1 r2
  in approxEq (norm q) 1.0

-- | Rotation by a unit quaternion preserves vector length.
prop_rotation_preserves_length :: Rot SL -> V3 Float -> Bool
prop_rotation_preserves_length r v =
  let v' = rotateVector r v
  in approxEq (norm v') (norm v)

-- | Identity parent (zero rotation, zero position) leaves child unchanged.
prop_identity_parent :: Pos SL -> Rot SL -> Bool
prop_identity_parent childPos childRot =
  let identityRot = Rot (Quaternion 1 (V3 0 0 0))
      zeroPos     = Pos (V3 0 0 0)
      (wPos, wRot) = childWorldTransform identityRot zeroPos childPos childRot
      Rot wq = wRot
      Rot cq = childRot
  in posApproxEq wPos childPos
     && approxEq (norm (wq - cq)) 0

-- | For identity rotation and unit scale, column 0 of the model matrix
--   should be the CFR remap of (1,0,0) = (0, 0, -1).
--
--   Column 0 in row-major M44 is (row0[0], row1[0], row2[0]).
prop_modelMatrix_xAxis :: Pos SL -> Bool
prop_modelMatrix_xAxis pos =
  let identityRot = Rot (Quaternion 1 (V3 0 0 0))
      unitScale   = Scale (V3 1 1 1)
      V4 (V4 a0 _ _ _)
         (V4 a1 _ _ _)
         (V4 a2 _ _ _)
         (V4 _  _ _ _) = buildModelMatrix pos identityRot unitScale
      -- SL X-forward (1,0,0) -> CFR remap -> Engine (0, 0, -1)
  in v3ApproxEq (V3 a0 a1 a2) (V3 0 0 (-1))

-- | Camera with heading=0 just adds raw offset then converts to engine space.
prop_camera_zero_heading :: Pos SL -> CameraOffset -> Bool
prop_camera_zero_heading avatarP offset =
  let result   = cameraWorldPosEngine 0 avatarP offset
      expected = slToEngine (Pos (unPos avatarP + unCameraOffset offset))
  in posApproxEq result expected

-- | buildAgentUpdate from a confirmed avatar returns the correct position
--   and rotation.
prop_buildAgentUpdate_known :: Pos SL -> Rot SL -> Bool
prop_buildAgentUpdate_known p r =
  let st = confirmAvatar p r
      AgentUpdate ap ar = buildAgentUpdate st
  in ap == p && ar == r

------------------------------------------------------------------------
-- Collected properties
------------------------------------------------------------------------

-- | All properties as a named list for the test runner.
allProperties :: [(String, Property)]
allProperties =
  [ ("roundTrip_slToEngine"     , property prop_roundTrip_slToEngine     )
  , ("roundTrip_engineToSL"     , property prop_roundTrip_engineToSL     )
  , ("unitQuat_preserved"       , property prop_unitQuat_preserved       )
  , ("rotation_preserves_length", property prop_rotation_preserves_length)
  , ("identity_parent"          , property prop_identity_parent          )
  , ("modelMatrix_xAxis"        , property prop_modelMatrix_xAxis        )
  , ("camera_zero_heading"      , property prop_camera_zero_heading      )
  , ("buildAgentUpdate_known"   , property prop_buildAgentUpdate_known   )
  ]
