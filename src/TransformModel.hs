{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE StandaloneDeriving #-}

-- | Haskell verification model for the SL -> Vulkan transform pipeline.
--
-- Phantom-typed coordinate spaces ensure at compile time that SL-native
-- and Engine/Vulkan positions can never be silently mixed.
--
-- Layer 1: Coordinate types + conversions
-- Layer 2: Quaternion math utilities

module TransformModel
  ( -- * Coordinate space tags
    SL
  , Engine

    -- * Phantom-typed wrappers
  , Pos(..)
  , Rot(..)
  , Scale(..)

    -- * Layer 1: Coordinate conversions
  , slToEngine
  , engineToSL

    -- * Layer 2: Quaternion math
  , quatToMatrix
  , hamiltonProduct
  , rotateVector
  , normalizeRot

    -- * Layer 3: Model matrix construction
  , buildModelMatrix

    -- * Layer 4: Parent-child composition
  , childWorldTransform

    -- * Layer 5: Camera pipeline
  , CameraOffset(..)
  , cameraWorldPosEngine
  , cameraRotationEngine
  , cameraForAgentUpdate

    -- * Layer 6: Login state machine
  , AvatarKnowledge(..)
  , AvatarState(..)
  , avatarPos
  , avatarRot
  , confirmAvatar
  , AgentUpdate(..)
  , buildAgentUpdate
  ) where

import Data.Kind (Type)
import Linear

------------------------------------------------------------------------
-- Coordinate space phantom tags
------------------------------------------------------------------------

-- | SL native coordinate space (CFR): X-forward, Y-left, Z-up.
--   Right-handed.
data SL

-- | Engine / Vulkan coordinate space: X-right, Y-up, Z-backward.
--   Right-handed.
data Engine

------------------------------------------------------------------------
-- Layer 1: Coordinate Types + Conversions
------------------------------------------------------------------------

-- | Position tagged with a coordinate space.  The phantom type @space@
--   prevents accidental mixing of SL and Engine positions.
newtype Pos (space :: Type) = Pos { unPos :: V3 Float }
  deriving (Show, Eq)

-- | Rotation (unit quaternion) tagged with a coordinate space.
newtype Rot (space :: Type) = Rot { unRot :: Quaternion Float }
  deriving (Show, Eq)

-- | Non-uniform scale tagged with a coordinate space.
newtype Scale (space :: Type) = Scale { unScale :: V3 Float }
  deriving (Show, Eq)

-- | Convert an SL-native position to Engine/Vulkan space.
--
-- @
-- SL  (CFR):  X-forward  Y-left  Z-up
-- Engine:     X-right    Y-up    Z-backward
--
-- engine = (-sl_y, sl_z, -sl_x)
-- @
slToEngine :: Pos SL -> Pos Engine
slToEngine (Pos (V3 x y z)) = Pos (V3 (-y) z (-x))

-- | Convert an Engine/Vulkan position back to SL-native space.
--
-- @
-- sl = (-eng_z, -eng_x, eng_y)
-- @
engineToSL :: Pos Engine -> Pos SL
engineToSL (Pos (V3 x y z)) = Pos (V3 (-z) (-x) y)

------------------------------------------------------------------------
-- Layer 2: Quaternion Math
------------------------------------------------------------------------

-- | Convert an SL-space unit quaternion to a 3x3 rotation matrix.
--
-- Standard quaternion-to-matrix formula.  The 'Quaternion' type from
-- @linear@ stores the scalar part first: @Quaternion w (V3 x y z)@.
quatToMatrix :: Rot SL -> M33 Float
quatToMatrix (Rot (Quaternion w (V3 x y z))) = V3
  (V3 (1 - 2*(y*y + z*z))  (2*(x*y - w*z))      (2*(x*z + w*y))     )
  (V3 (2*(x*y + w*z))      (1 - 2*(x*x + z*z))  (2*(y*z - w*x))     )
  (V3 (2*(x*z - w*y))      (2*(y*z + w*x))      (1 - 2*(x*x + y*y)) )

-- | Hamilton product -- compose two rotations via quaternion
--   multiplication.  Delegates to @linear@'s 'Num' instance for
--   'Quaternion' which implements the Hamilton product.
hamiltonProduct :: Rot SL -> Rot SL -> Rot SL
hamiltonProduct (Rot q1) (Rot q2) = Rot (q1 * q2)

-- | Rotate a vector by a unit quaternion (Rodrigues form).
--
-- @v' = v + 2w(u x v) + 2(u x (u x v))@  where @q = (w, u)@.
--
-- This is algebraically equivalent to the sandwich product
-- @q * v * q^{-1}@ but avoids the full quaternion multiply.
rotateVector :: Rot SL -> V3 Float -> V3 Float
rotateVector (Rot (Quaternion w u)) v =
  v + (2 * w) *^ (u `cross` v) + 2 *^ (u `cross` (u `cross` v))

-- | Normalize a rotation quaternion to unit length.  Essential after
--   repeated Hamilton products to combat floating-point drift.
normalizeRot :: Rot SL -> Rot SL
normalizeRot (Rot q) = Rot (signorm q)

------------------------------------------------------------------------
-- Layer 3: Model Matrix Construction
------------------------------------------------------------------------

-- | Build a 4x4 model matrix from SL-space position, rotation, and scale.
--
-- Steps:
--   1. Convert quaternion to 3x3 rotation matrix (in SL space)
--   2. Transpose to extract columns (quatToMatrix returns row-major)
--   3. Apply CFR remap to each column: SL (a,b,c) -> Engine (-b, c, -a)
--   4. Scale each remapped column
--   5. Set translation from slToEngine(worldPos)
--   6. Assemble into M44 (row-major in linear's representation)
--
-- The CFR remap @(a,b,c) -> (-b, c, -a)@ is equivalent to applying
-- 'slToEngine' to a direction vector.  Each column of the rotation
-- matrix represents where a local axis ends up in SL world space;
-- the remap converts those directions to Engine space.

buildModelMatrix :: Pos SL -> Rot SL -> Scale SL -> M44 Float
buildModelMatrix pos rot (Scale (V3 sx sy sz)) =
  let -- Step 1-2: quaternion -> rotation matrix, transpose to get columns
      m33T = transpose (quatToMatrix rot)  -- V3 col0_sl col1_sl col2_sl
      V3 c0 c1 c2 = m33T                  -- columns in SL space

      -- Step 3: CFR remap each column: SL (a,b,c) -> Engine (-b, c, -a)
      remap :: V3 Float -> V3 Float
      remap (V3 a b c) = V3 (-b) c (-a)

      -- Step 4: Scale each remapped column
      ec0 = sx *^ remap c0  -- X-axis column, scaled by sx
      ec1 = sy *^ remap c1  -- Y-axis column, scaled by sy
      ec2 = sz *^ remap c2  -- Z-axis column, scaled by sz

      -- Step 5: Translation from slToEngine(pos)
      Pos (V3 tx ty tz) = slToEngine pos

      -- Step 6: Assemble M44 row-major
      -- Column vectors ec0, ec1, ec2 become the first three columns.
      -- Translation (tx, ty, tz) is the fourth column.
      V3 a0 a1 a2 = ec0
      V3 b0 b1 b2 = ec1
      V3 c0' c1' c2' = ec2

  in V4 (V4 a0 b0 c0' tx)
        (V4 a1 b1 c1' ty)
        (V4 a2 b2 c2' tz)
        (V4 0  0  0   1 )

------------------------------------------------------------------------
-- Layer 4: Parent-Child Composition
------------------------------------------------------------------------

-- | Compute a child's world transform given parent and child-relative
--   transforms.
--
-- @
-- worldPos = parentPos + rotate(parentRot, childRelativePos)
-- worldRot = hamiltonProduct parentRot childRot
-- @
--
-- Property: identity parent rotation and zero parent position should
-- leave child's transform unchanged.

childWorldTransform
  :: Rot SL    -- ^ Parent world rotation
  -> Pos SL    -- ^ Parent world position
  -> Pos SL    -- ^ Child position relative to parent
  -> Rot SL    -- ^ Child rotation relative to parent
  -> (Pos SL, Rot SL)
childWorldTransform parentRot parentPos childRelPos childRot =
  let -- Rotate child's relative position by parent's rotation
      rotatedOffset = rotateVector parentRot (unPos childRelPos)
      -- World position = parent pos + rotated offset
      worldPos = Pos (unPos parentPos + rotatedOffset)
      -- World rotation = parent rotation composed with child rotation
      worldRot = hamiltonProduct parentRot childRot
  in (worldPos, worldRot)

------------------------------------------------------------------------
-- Layer 5: Camera Pipeline
------------------------------------------------------------------------

-- | Camera offset in SL avatar-local space.
-- The avatar looks along +X (forward), with +Y left and +Z up.
-- Camera sits behind/above the avatar.
newtype CameraOffset = CameraOffset { unCameraOffset :: V3 Float }
  deriving (Show, Eq)

-- | Compute camera world position in Engine space.
--
-- 1. Rotate avatar-local camera offset by avatar heading (yaw around Z in SL)
-- 2. Add to avatar's SL world position
-- 3. Convert result to Engine space
--
-- Heading is in radians, rotation around SL Z-up axis.
cameraWorldPosEngine
  :: Float        -- ^ Avatar heading (radians, around SL Z-up)
  -> Pos SL       -- ^ Avatar world position
  -> CameraOffset -- ^ Camera offset in avatar-local SL space
  -> Pos Engine
cameraWorldPosEngine heading (Pos avatarPos') (CameraOffset offset) =
  let -- Build heading quaternion: rotation around Z axis
      halfAngle = heading / 2
      headingQuat = Rot (Quaternion (cos halfAngle) (V3 0 0 (sin halfAngle)))
      -- Rotate offset by heading
      rotatedOffset = rotateVector headingQuat offset
      -- Add to avatar world pos (still in SL space)
      slWorldPos = Pos (avatarPos' + rotatedOffset)
  in slToEngine slWorldPos

-- | Build camera yaw/pitch rotation in Engine space.
--
-- In Engine space: X-right, Y-up, Z-backward
-- Yaw rotates around Y-up, Pitch rotates around X-right
cameraRotationEngine :: Float -> Float -> Quaternion Float
cameraRotationEngine yaw pitch =
  let -- Yaw: rotation around Engine Y (up)
      yawHalf = yaw / 2
      qYaw = Quaternion (cos yawHalf) (V3 0 (sin yawHalf) 0)
      -- Pitch: rotation around Engine X (right)
      pitchHalf = pitch / 2
      qPitch = Quaternion (cos pitchHalf) (V3 (sin pitchHalf) 0 0)
  in qYaw * qPitch

-- | Convert an Engine-space position back to SL for AgentUpdate messages.
cameraForAgentUpdate :: Pos Engine -> Pos SL
cameraForAgentUpdate = engineToSL

------------------------------------------------------------------------
-- Layer 6: Login State Machine (type-level)
------------------------------------------------------------------------

-- | Avatar knowledge state at the type level.
data AvatarKnowledge = Unknown | Known

-- | Avatar state parameterized by knowledge level.
-- When 'Unknown', we don't have a real rotation yet.
-- When 'Known', we have confirmed position and rotation from the sim.
data AvatarState (k :: AvatarKnowledge) where
  AvatarUnknown :: AvatarState 'Unknown
  AvatarKnown   :: Pos SL -> Rot SL -> AvatarState 'Known

deriving instance Show (AvatarState k)
deriving instance Eq (AvatarState k)

-- | Extract position from a known avatar state.
avatarPos :: AvatarState 'Known -> Pos SL
avatarPos (AvatarKnown p _) = p

-- | Extract rotation from a known avatar state.
avatarRot :: AvatarState 'Known -> Rot SL
avatarRot (AvatarKnown _ r) = r

-- | Transition from Unknown to Known when sim sends real data.
confirmAvatar :: Pos SL -> Rot SL -> AvatarState 'Known
confirmAvatar = AvatarKnown

-- | AgentUpdate data -- can only be constructed from a Known avatar.
-- The compiler PREVENTS building this from an Unknown state.
data AgentUpdate = AgentUpdate
  { auPosition     :: Pos SL
  , auBodyRotation :: Rot SL
  } deriving (Show, Eq)

-- | Build AgentUpdate -- type signature requires 'Known, so the compiler
-- rejects any attempt to build from an Unknown avatar state.
buildAgentUpdate :: AvatarState 'Known -> AgentUpdate
buildAgentUpdate (AvatarKnown p r) = AgentUpdate p r
