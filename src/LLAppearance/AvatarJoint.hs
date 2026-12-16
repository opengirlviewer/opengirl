-- | Avatar joint types.
-- Replaces llavatarjoint.h, lljointpickname.h.
module LLAppearance.AvatarJoint
  ( LLJointPickName(..)
  , AvatarRenderPass(..)
  , JointComponents(..)
  ) where

-- | Joint pick name enum.
data LLJointPickName
  = PN_DEFAULT
  | PN_0
  | PN_1
  | PN_2
  | PN_3
  | PN_4
  | PN_5
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Avatar render pass.
data AvatarRenderPass
  = AVATAR_RENDER_PASS_SINGLE
  | AVATAR_RENDER_PASS_CLOTHING_INNER
  | AVATAR_RENDER_PASS_CLOTHING_OUTER
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Joint component flags.
data JointComponents
  = SC_BONE
  | SC_JOINT
  | SC_AXES
  deriving (Show, Eq, Ord, Enum, Bounded)
