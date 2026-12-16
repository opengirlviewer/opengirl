-- | Avatar skeleton hierarchy and attachment point positioning.
-- Contains the 159-joint skeleton: 133 bones from avatar_skeleton.xml
-- plus 26 collision volumes (indices 133-158) for volume morphs.
-- Computes rest-pose world matrices, and provides attachment offset lookups.
-- Also computes body size, pelvis-to-foot, and eye offset matching
-- Firestorm's LLVOAvatar::debugBodySize() + updateHeadOffset().
module Viewer.Skeleton
  ( -- * Eye position
    defaultEyeOffset
  , defaultBodySize
  , defaultPelvisToFoot
  , defaultPelvisZ
  , defaultHeadOffset
    -- * HUD + attachment positioning
  , attachmentIDFromState
  , isHUDAttachment
  , attachmentPelvisOffset
  , attachmentPelvisRotation
  , attachmentJointName
  , attachmentJointIndex
  , attachmentJointIndices
  , attachmentJointLocalOffset
  , attachmentPointNames
    -- * Skeleton tree
  , JointDef(..)
  , defaultSkeleton
  , jointNameIndex
  , defaultRestWorldMatrices
  , defaultRestWorldMatricesCvScaled
  , lookupJointIndex
  , lookupJointWorldPos
  , skeletonBoneCount
    -- * Collision-volume base scales (chest-above-head fix arc)
  , cvBaseScales
  , cvBaseStart
    -- * Collision-volume rest rotations (Fix R, 2026-09-15)
  , cvRestRot
  , cvRestRotTable
  , cvRestRotEnabled
  ) where

import Data.Bits (shiftR, shiftL, (.|.))
import Data.Word (Word8)
import Data.Vector (Vector)
import qualified Data.Vector as V
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Linear (V3(..), V4(..), M44, (!*!))
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- ================================================================
-- Eye position computation
-- ================================================================

-- Joint Z positions from avatar_skeleton.xml (default pose, all scales 1.0).
-- Extended spine joints cancel out, so base joint offsets are:

torsoZ, chestZ, neckZ, headZ, skullZ, eyeZ :: Float
torsoZ = 0.084
chestZ = 0.205
neckZ  = 0.251
headZ  = 0.076
skullZ = 0.079
eyeZ   = 0.079

hipZ, kneeZ, ankleZ, footZ :: Float
hipZ   = -0.041
kneeZ  = -0.491
ankleZ = -0.468
footZ  = -0.061

-- | Distance from pelvis to ground (foot sole).
defaultPelvisToFoot :: Float
defaultPelvisToFoot = hipZ - kneeZ - ankleZ - footZ
  -- = 0.979

-- | Pelvis Z position above avatar ground plane (from avatar_skeleton.xml).
-- This is the actual mPelvis pos="0.000 0.000 1.067" from the XML, NOT the
-- computed pelvisToFoot (which is the leg-chain sum, slightly different at 0.979).
-- Used to position system avatar LLM meshes whose vertices are in ground-origin space.
defaultPelvisZ :: Float
defaultPelvisZ = 1.067

-- | Full body height (top of skull to feet).
defaultBodySize :: Float
defaultBodySize = defaultPelvisToFoot
  + sqrt 2 * skullZ + headZ + neckZ + chestZ + torsoZ
  -- = 1.707

-- | Height from pelvis (render root) to eye.
defaultHeadOffset :: Float
defaultHeadOffset = torsoZ + chestZ + neckZ + headZ + eyeZ
  -- = 0.695

-- | Eye height offset above the avatar's server position.
defaultEyeOffset :: Float
defaultEyeOffset = (-0.5) * defaultBodySize + defaultPelvisToFoot + defaultHeadOffset
  -- = 0.821

-- ================================================================
-- HUD detection + attachment point offsets
-- ================================================================

-- | Decode the attachment point ID from the raw State byte in ObjectUpdate.
-- SL encodes attachment points with nibbles swapped for backward compatibility.
-- ATTACHMENT_ID_FROM_STATE: swap upper and lower nibbles.
attachmentIDFromState :: Word8 -> Word8
attachmentIDFromState s = (s `shiftR` 4) .|. (s `shiftL` 4)

-- | Is this attachment point a HUD element (should not render in 3D)?
-- Takes the RAW State byte from ObjectUpdate (nibble-swapped encoding).
isHUDAttachment :: Word8 -> Bool
isHUDAttachment s = let ap = attachmentIDFromState s
                    in ap >= 31 && ap <= 38

-- | Total offset from pelvis (render root) to attachment point in SL CFR
-- coordinates (X-forward, Y-left, Z-up). Computed from default skeleton
-- hierarchy positions + attachment point local offsets (avatar_lad.xml).
attachmentPelvisOffset :: Word8 -> Maybe (Float, Float, Float)
attachmentPelvisOffset  1 = Just ( 0.135,  0.000,  0.189) -- Chest
attachmentPelvisOffset  2 = Just (-0.025,  0.000,  0.766) -- Skull
attachmentPelvisOffset  3 = Just (-0.036,  0.085,  0.534) -- Left Shoulder
attachmentPelvisOffset  4 = Just (-0.036, -0.085,  0.534) -- Right Shoulder
attachmentPelvisOffset  5 = Just (-0.036,  0.697,  0.434) -- Left Hand
attachmentPelvisOffset  6 = Just (-0.036, -0.697,  0.434) -- Right Hand
attachmentPelvisOffset  7 = Just ( 0.116,  0.082, -1.061) -- Left Foot
attachmentPelvisOffset  8 = Just ( 0.116, -0.080, -1.061) -- Right Foot
attachmentPelvisOffset  9 = Just (-0.165,  0.000,  0.189) -- Spine
attachmentPelvisOffset 10 = Just ( 0.000,  0.000, -0.150) -- Pelvis
attachmentPelvisOffset 11 = Just ( 0.095,  0.000,  0.617) -- Mouth
attachmentPelvisOffset 12 = Just ( 0.095,  0.000,  0.576) -- Chin
attachmentPelvisOffset 13 = Just (-0.010,  0.080,  0.633) -- Left Ear
attachmentPelvisOffset 14 = Just (-0.010, -0.080,  0.633) -- Right Ear
attachmentPelvisOffset 15 = Just ( 0.073,  0.036,  0.695) -- Left Eyeball
attachmentPelvisOffset 16 = Just ( 0.073, -0.036,  0.695) -- Right Eyeball
attachmentPelvisOffset 17 = Just ( 0.075,  0.000,  0.666) -- Nose
attachmentPelvisOffset 18 = Just (-0.026, -0.294,  0.464) -- R Upper Arm
attachmentPelvisOffset 19 = Just (-0.036, -0.532,  0.454) -- R Forearm
attachmentPelvisOffset 20 = Just (-0.026,  0.314,  0.444) -- L Upper Arm
attachmentPelvisOffset 21 = Just (-0.036,  0.525,  0.454) -- L Forearm
attachmentPelvisOffset 22 = Just ( 0.034, -0.129, -0.041) -- Right Hip
attachmentPelvisOffset 23 = Just ( 0.017, -0.088, -0.351) -- R Upper Leg
attachmentPelvisOffset 24 = Just (-0.011, -0.087, -0.794) -- R Lower Leg
attachmentPelvisOffset 25 = Just ( 0.034,  0.127, -0.041) -- Left Hip
attachmentPelvisOffset 26 = Just ( 0.015,  0.093, -0.351) -- L Upper Leg
attachmentPelvisOffset 27 = Just (-0.011,  0.074, -0.793) -- L Lower Leg
attachmentPelvisOffset 28 = Just ( 0.092,  0.000,  0.088) -- Stomach
attachmentPelvisOffset 29 = Just ( 0.104,  0.082,  0.331) -- Left Pec
attachmentPelvisOffset 30 = Just ( 0.104, -0.082,  0.331) -- Right Pec
attachmentPelvisOffset 39 = Just (-0.025,  0.000,  0.540) -- Neck
attachmentPelvisOffset 40 = Just ( 0.000,  0.000,  0.000) -- Avatar Center
attachmentPelvisOffset 41 = Just (-0.052,  0.735,  0.461) -- Left Ring Finger
attachmentPelvisOffset 42 = Just (-0.052, -0.735,  0.461) -- Right Ring Finger
attachmentPelvisOffset 43 = Just (-0.116,  0.000,  0.047) -- Tail Base
attachmentPelvisOffset 44 = Just (-0.854,  0.000,  0.047) -- Tail Tip
attachmentPelvisOffset 45 = Just (-0.648,  0.630,  0.537) -- Left Wing
attachmentPelvisOffset 46 = Just (-0.648, -0.630,  0.537) -- Right Wing
attachmentPelvisOffset 47 = Just (-0.001,  0.000,  0.646) -- Jaw
attachmentPelvisOffset 48 = Just ( 0.000,  0.080,  0.663) -- Alt Left Ear
attachmentPelvisOffset 49 = Just ( 0.000, -0.080,  0.663) -- Alt Right Ear
attachmentPelvisOffset 50 = Just ( 0.073,  0.036,  0.695) -- Alt Left Eye
attachmentPelvisOffset 51 = Just ( 0.073, -0.036,  0.695) -- Alt Right Eye
attachmentPelvisOffset 52 = Just ( 0.081,  0.000,  0.619) -- Tongue
attachmentPelvisOffset 53 = Just ( 0.064,  0.000, -0.097) -- Groin
attachmentPelvisOffset 54 = Just (-0.320,  0.080, -1.061) -- Left Hind Foot
attachmentPelvisOffset 55 = Just (-0.320, -0.080, -1.061) -- Right Hind Foot
attachmentPelvisOffset  _ = Nothing

-- | Per-attachment-point base rotation as a quaternion (x, y, z, w).
-- Source: avatar_lad.xml `<attachment_point rotation="X Y Z"/>` Euler degrees
-- (XYZ order, roll/pitch/yaw), parsed by FS at llvoavatar.cpp:8171 via
-- LLQuaternion::setQuat(roll, pitch, yaw) (llquaternion.cpp:295).
-- Only 3 of 55 attachment points have non-identity rotation; all others
-- return Nothing (identity, no composition needed).
attachmentPelvisRotation :: Word8 -> Maybe (Float, Float, Float, Float)
attachmentPelvisRotation  1 = Just ( 0.5,        0.5,        0.5,        0.5)         -- Chest    "0 90 90"
attachmentPelvisRotation  2 = Just ( 0.0,        0.0,        0.70710677, 0.70710677)  -- Skull    "0 0 90"
attachmentPelvisRotation  9 = Just (-0.5,       -0.5,        0.5,        0.5)         -- Spine    "0 -90 90"
attachmentPelvisRotation  _ = Nothing

-- | Per-attachment-point joint name as defined in avatar_lad.xml's
-- `<attachment_point joint="..."/>` attribute. Used by Piece-2 (animated
-- joint matrix tracking) to query the live joint world matrix for the
-- attachment's parent joint. NB: 'Skull' (id=2) attaches to mHead, not
-- mSkull — the attachment-point NAME is "Skull" but the parented bone
-- is mHead. HUD attachment IDs (31-38) target mScreen which BG does
-- not model; they're filtered by isHUDAttachment before reaching here.
attachmentJointName :: Word8 -> Maybe String
attachmentJointName  1 = Just "mChest"
attachmentJointName  2 = Just "mHead"           -- "Skull" name → mHead bone
attachmentJointName  3 = Just "mCollarLeft"
attachmentJointName  4 = Just "mCollarRight"
attachmentJointName  5 = Just "mWristLeft"
attachmentJointName  6 = Just "mWristRight"
attachmentJointName  7 = Just "mFootLeft"
attachmentJointName  8 = Just "mFootRight"
attachmentJointName  9 = Just "mChest"          -- "Spine" attaches to mChest in FS
attachmentJointName 10 = Just "mPelvis"
attachmentJointName 11 = Just "mHead"           -- Mouth
attachmentJointName 12 = Just "mHead"           -- Chin
attachmentJointName 13 = Just "mHead"           -- Left Ear (original)
attachmentJointName 14 = Just "mHead"           -- Right Ear (original)
attachmentJointName 15 = Just "mEyeLeft"
attachmentJointName 16 = Just "mEyeRight"
attachmentJointName 17 = Just "mHead"           -- Nose
attachmentJointName 18 = Just "mShoulderRight"  -- R Upper Arm
attachmentJointName 19 = Just "mElbowRight"
attachmentJointName 20 = Just "mShoulderLeft"   -- L Upper Arm
attachmentJointName 21 = Just "mElbowLeft"
attachmentJointName 22 = Just "mHipRight"
attachmentJointName 23 = Just "mHipRight"       -- R Upper Leg
attachmentJointName 24 = Just "mKneeRight"
attachmentJointName 25 = Just "mHipLeft"
attachmentJointName 26 = Just "mHipLeft"        -- L Upper Leg
attachmentJointName 27 = Just "mKneeLeft"
attachmentJointName 28 = Just "mPelvis"         -- Stomach
attachmentJointName 29 = Just "mTorso"          -- Left Pec
attachmentJointName 30 = Just "mTorso"          -- Right Pec
attachmentJointName 39 = Just "mNeck"
attachmentJointName 40 = Just "mPelvis"         -- Avatar Center (mRoot in FS = mPelvis here)
attachmentJointName 41 = Just "mHandRing1Left"
attachmentJointName 42 = Just "mHandRing1Right"
attachmentJointName 43 = Just "mTail1"
attachmentJointName 44 = Just "mTail6"
attachmentJointName 45 = Just "mWing4Left"
attachmentJointName 46 = Just "mWing4Right"
attachmentJointName 47 = Just "mFaceJaw"
attachmentJointName 48 = Just "mFaceEar1Left"
attachmentJointName 49 = Just "mFaceEar1Right"
attachmentJointName 50 = Just "mFaceEyeAltLeft"
attachmentJointName 51 = Just "mFaceEyeAltRight"
attachmentJointName 52 = Just "mFaceTongueTip"
attachmentJointName 53 = Just "mGroin"
attachmentJointName 54 = Just "mHindLimb4Left"
attachmentJointName 55 = Just "mHindLimb4Right"
attachmentJointName  _ = Nothing

-- | Per-attachment-point joint index in 'defaultSkeleton'. Composes
-- 'attachmentJointName' with 'lookupJointIndex'. Cached as a function;
-- callers in the per-frame draw loop can memoize the result if needed.
attachmentJointIndex :: Word8 -> Maybe Int
attachmentJointIndex aid = attachmentJointName aid >>= flip Map.lookup jointNameIndex

-- | All distinct joint indices referenced by any non-HUD attachment_point
-- in avatar_lad.xml. Used by the draw loop to scope its per-frame
-- snapshot of avatar joint matrices to just the joints actually needed
-- for attachment-rendering (Piece-2). Computed once as a CAF.
attachmentJointIndices :: [Int]
attachmentJointIndices =
  let aids = [1..30] ++ [39..55] :: [Word8]
      uniq = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
  in uniq [ idx | aid <- aids, Just idx <- [attachmentJointIndex aid] ]

-- | Per-attachment-point local offset in JOINT-LOCAL SL space — i.e. the
-- attachment-point\'s `<attachment_point position="...">` value from
-- avatar_lad.xml. Derived as @attachmentPelvisOffset - lookupJointWorldPos@,
-- so a Just result requires both tables to be populated. Consumed by
-- Piece-2 (resolveWorldTransformAnimated) to recompose the attachment
-- point relative to the LIVE animated joint pose; the rest-pose path
-- continues to use 'attachmentPelvisOffset' directly.
attachmentJointLocalOffset :: Word8 -> Maybe (Float, Float, Float)
attachmentJointLocalOffset aid = do
  (px, py, pz) <- attachmentPelvisOffset aid
  jName <- attachmentJointName aid
  V3 rjx rjy rjz <- lookupJointWorldPos jName
  Just (px - rjx, py - rjy, pz - rjz)

-- ================================================================
-- Skeleton tree — 133 bones + 26 collision volumes = 159 joints
-- ================================================================

-- | A joint in the skeleton hierarchy.
data JointDef = JointDef
  { jdName    :: !String       -- ^ Joint name (e.g. "mPelvis")
  , jdParent  :: !Int          -- ^ Parent index (-1 for root)
  , jdRestPos :: !(V3 Float)   -- ^ Rest position relative to parent (SL CFR)
  } deriving (Show)

-- | Number of bones in the default skeleton.
skeletonBoneCount :: Int
skeletonBoneCount = V.length defaultSkeleton

-- | Full default skeleton hierarchy. Indices are depth-first order from
-- avatar_skeleton.xml. Parent indices are always less than child indices.
-- mPelvis (index 0) is the root with parent -1.
defaultSkeleton :: Vector JointDef
defaultSkeleton = V.fromList
  [ JointDef "mPelvis"                  (-1) (V3    0.000    0.000    0.000)
  , JointDef "mSpine1"                    0  (V3    0.000    0.000    0.084)
  , JointDef "mSpine2"                    1  (V3    0.000    0.000  (-0.084))
  , JointDef "mTorso"                     2  (V3    0.000    0.000    0.084)
  , JointDef "mSpine3"                    3  (V3  (-0.015)   0.000    0.205)
  , JointDef "mSpine4"                    4  (V3    0.015    0.000  (-0.205))
  , JointDef "mChest"                     5  (V3  (-0.015)   0.000    0.205)
  , JointDef "mNeck"                      6  (V3  (-0.010)   0.000    0.251)
  , JointDef "mHead"                      7  (V3    0.000    0.000    0.076)
  , JointDef "mSkull"                     8  (V3    0.000    0.000    0.079)
  , JointDef "mEyeRight"                  8  (V3    0.098  (-0.036)   0.079)
  , JointDef "mEyeLeft"                   8  (V3    0.098    0.036    0.079)
  , JointDef "mFaceRoot"                  8  (V3    0.025    0.000    0.045)
  , JointDef "mFaceEyeAltRight"          12  (V3    0.073  (-0.036)   0.034)
  , JointDef "mFaceEyeAltLeft"           12  (V3    0.073    0.036    0.034)
  , JointDef "mFaceForeheadLeft"         12  (V3    0.061    0.035    0.083)
  , JointDef "mFaceForeheadRight"        12  (V3    0.061  (-0.035)   0.083)
  , JointDef "mFaceEyebrowOuterLeft"     12  (V3    0.064    0.051    0.048)
  , JointDef "mFaceEyebrowCenterLeft"    12  (V3    0.070    0.043    0.056)
  , JointDef "mFaceEyebrowInnerLeft"     12  (V3    0.075    0.022    0.051)
  , JointDef "mFaceEyebrowOuterRight"    12  (V3    0.064  (-0.051)   0.048)
  , JointDef "mFaceEyebrowCenterRight"   12  (V3    0.070  (-0.043)   0.056)
  , JointDef "mFaceEyebrowInnerRight"    12  (V3    0.075  (-0.022)   0.051)
  , JointDef "mFaceEyeLidUpperLeft"      12  (V3    0.073    0.036    0.034)
  , JointDef "mFaceEyeLidLowerLeft"      12  (V3    0.073    0.036    0.034)
  , JointDef "mFaceEyeLidUpperRight"     12  (V3    0.073  (-0.036)   0.034)
  , JointDef "mFaceEyeLidLowerRight"     12  (V3    0.073  (-0.036)   0.034)
  , JointDef "mFaceEar1Left"             12  (V3    0.000    0.080    0.002)
  , JointDef "mFaceEar2Left"             27  (V3  (-0.019)   0.018    0.025)
  , JointDef "mFaceEar1Right"            12  (V3    0.000  (-0.080)   0.002)
  , JointDef "mFaceEar2Right"            29  (V3  (-0.019) (-0.018)   0.025)
  , JointDef "mFaceNoseLeft"             12  (V3    0.086    0.015  (-0.004))
  , JointDef "mFaceNoseCenter"           12  (V3    0.102    0.000    0.000)
  , JointDef "mFaceNoseRight"            12  (V3    0.086  (-0.015) (-0.004))
  , JointDef "mFaceCheekLowerLeft"       12  (V3    0.050    0.034  (-0.031))
  , JointDef "mFaceCheekUpperLeft"       12  (V3    0.070    0.034  (-0.005))
  , JointDef "mFaceCheekLowerRight"      12  (V3    0.050  (-0.034) (-0.031))
  , JointDef "mFaceCheekUpperRight"      12  (V3    0.070  (-0.034) (-0.005))
  , JointDef "mFaceJaw"                  12  (V3  (-0.001)   0.000  (-0.015))
  , JointDef "mFaceChin"                 38  (V3    0.074    0.000  (-0.054))
  , JointDef "mFaceTeethLower"           38  (V3    0.021    0.000  (-0.039))
  , JointDef "mFaceLipLowerLeft"         40  (V3    0.045    0.000    0.000)
  , JointDef "mFaceLipLowerRight"        40  (V3    0.045    0.000    0.000)
  , JointDef "mFaceLipLowerCenter"       40  (V3    0.045    0.000    0.000)
  , JointDef "mFaceTongueBase"           40  (V3    0.039    0.000    0.005)
  , JointDef "mFaceTongueTip"            44  (V3    0.022    0.000    0.007)
  , JointDef "mFaceJawShaper"            12  (V3    0.000    0.000    0.000)
  , JointDef "mFaceForeheadCenter"       12  (V3    0.069    0.000    0.065)
  , JointDef "mFaceNoseBase"             12  (V3    0.094    0.000  (-0.016))
  , JointDef "mFaceTeethUpper"           12  (V3    0.020    0.000  (-0.030))
  , JointDef "mFaceLipUpperLeft"         49  (V3    0.045    0.000  (-0.003))
  , JointDef "mFaceLipUpperRight"        49  (V3    0.045    0.000  (-0.003))
  , JointDef "mFaceLipCornerLeft"        49  (V3    0.028  (-0.019) (-0.010))
  , JointDef "mFaceLipCornerRight"       49  (V3    0.028    0.019  (-0.010))
  , JointDef "mFaceLipUpperCenter"       49  (V3    0.045    0.000  (-0.003))
  , JointDef "mFaceEyecornerInnerLeft"   12  (V3    0.075    0.017    0.032)
  , JointDef "mFaceEyecornerInnerRight"  12  (V3    0.075  (-0.017)   0.032)
  , JointDef "mFaceNoseBridge"           12  (V3    0.091    0.000    0.020)
  , JointDef "mCollarLeft"                6  (V3  (-0.021)   0.085    0.165)
  , JointDef "mShoulderLeft"             58  (V3    0.000    0.079    0.000)
  , JointDef "mElbowLeft"                59  (V3    0.000    0.248    0.000)
  , JointDef "mWristLeft"                60  (V3    0.000    0.205    0.000)
  , JointDef "mHandMiddle1Left"          61  (V3    0.013    0.101    0.015)
  , JointDef "mHandMiddle2Left"          62  (V3  (-0.001)   0.040  (-0.006))
  , JointDef "mHandMiddle3Left"          63  (V3  (-0.001)   0.049  (-0.008))
  , JointDef "mHandIndex1Left"           61  (V3    0.038    0.097    0.015)
  , JointDef "mHandIndex2Left"           65  (V3    0.017    0.036  (-0.006))
  , JointDef "mHandIndex3Left"           66  (V3    0.014    0.032  (-0.006))
  , JointDef "mHandRing1Left"            61  (V3  (-0.010)   0.099    0.009)
  , JointDef "mHandRing2Left"            68  (V3  (-0.013)   0.038  (-0.008))
  , JointDef "mHandRing3Left"            69  (V3  (-0.013)   0.040  (-0.009))
  , JointDef "mHandPinky1Left"           61  (V3  (-0.031)   0.095    0.003)
  , JointDef "mHandPinky2Left"           71  (V3  (-0.024)   0.025  (-0.006))
  , JointDef "mHandPinky3Left"           72  (V3  (-0.015)   0.018  (-0.004))
  , JointDef "mHandThumb1Left"           61  (V3    0.031    0.026    0.004)
  , JointDef "mHandThumb2Left"           74  (V3    0.028    0.032  (-0.001))
  , JointDef "mHandThumb3Left"           75  (V3    0.023    0.031  (-0.001))
  , JointDef "mCollarRight"               6  (V3  (-0.021) (-0.085)   0.165)
  , JointDef "mShoulderRight"            77  (V3    0.000  (-0.079)   0.000)
  , JointDef "mElbowRight"               78  (V3    0.000  (-0.248)   0.000)
  , JointDef "mWristRight"               79  (V3    0.000  (-0.205)   0.000)
  , JointDef "mHandMiddle1Right"         80  (V3    0.013  (-0.101)   0.015)
  , JointDef "mHandMiddle2Right"         81  (V3  (-0.001) (-0.040) (-0.006))
  , JointDef "mHandMiddle3Right"         82  (V3  (-0.001) (-0.049) (-0.008))
  , JointDef "mHandIndex1Right"          80  (V3    0.038  (-0.097)   0.015)
  , JointDef "mHandIndex2Right"          84  (V3    0.017  (-0.036) (-0.006))
  , JointDef "mHandIndex3Right"          85  (V3    0.014  (-0.032) (-0.006))
  , JointDef "mHandRing1Right"           80  (V3  (-0.010) (-0.099)   0.009)
  , JointDef "mHandRing2Right"           87  (V3  (-0.013) (-0.038) (-0.008))
  , JointDef "mHandRing3Right"           88  (V3  (-0.013) (-0.040) (-0.009))
  , JointDef "mHandPinky1Right"          80  (V3  (-0.031) (-0.095)   0.003)
  , JointDef "mHandPinky2Right"          90  (V3  (-0.024) (-0.025) (-0.006))
  , JointDef "mHandPinky3Right"          91  (V3  (-0.015) (-0.018) (-0.004))
  , JointDef "mHandThumb1Right"          80  (V3    0.031  (-0.026)   0.004)
  , JointDef "mHandThumb2Right"          93  (V3    0.028  (-0.032) (-0.001))
  , JointDef "mHandThumb3Right"          94  (V3    0.023  (-0.031) (-0.001))
  , JointDef "mWingsRoot"                 6  (V3  (-0.014)   0.000    0.000)
  , JointDef "mWing1Left"                96  (V3  (-0.099)   0.105    0.181)
  , JointDef "mWing2Left"                97  (V3  (-0.168)   0.169    0.067)
  , JointDef "mWing3Left"                98  (V3  (-0.181)   0.183    0.000)
  , JointDef "mWing4Left"                99  (V3  (-0.171)   0.173    0.000)
  , JointDef "mWing4FanLeft"             99  (V3  (-0.171)   0.173    0.000)
  , JointDef "mWing1Right"               96  (V3  (-0.099) (-0.105)   0.181)
  , JointDef "mWing2Right"              102  (V3  (-0.168) (-0.169)   0.067)
  , JointDef "mWing3Right"              103  (V3  (-0.181) (-0.183)   0.000)
  , JointDef "mWing4Right"              104  (V3  (-0.171) (-0.173)   0.000)
  , JointDef "mWing4FanRight"           104  (V3  (-0.171) (-0.173)   0.000)
  , JointDef "mHipRight"                  0  (V3    0.034  (-0.129) (-0.041))
  , JointDef "mKneeRight"              107  (V3  (-0.001)   0.049  (-0.491))
  , JointDef "mAnkleRight"             108  (V3  (-0.029)   0.000  (-0.468))
  , JointDef "mFootRight"              109  (V3    0.112    0.000  (-0.061))
  , JointDef "mToeRight"               110  (V3    0.109    0.000    0.000)
  , JointDef "mHipLeft"                   0  (V3    0.034    0.127  (-0.041))
  , JointDef "mKneeLeft"               112  (V3  (-0.001) (-0.046) (-0.491))
  , JointDef "mAnkleLeft"              113  (V3  (-0.029)   0.001  (-0.468))
  , JointDef "mFootLeft"               114  (V3    0.112    0.000  (-0.061))
  , JointDef "mToeLeft"                115  (V3    0.109    0.000    0.000)
  , JointDef "mTail1"                    0  (V3  (-0.116)   0.000    0.047)
  , JointDef "mTail2"                  117  (V3  (-0.197)   0.000    0.000)
  , JointDef "mTail3"                  118  (V3  (-0.168)   0.000    0.000)
  , JointDef "mTail4"                  119  (V3  (-0.142)   0.000    0.000)
  , JointDef "mTail5"                  120  (V3  (-0.112)   0.000    0.000)
  , JointDef "mTail6"                  121  (V3  (-0.094)   0.000    0.000)
  , JointDef "mGroin"                    0  (V3    0.064    0.000  (-0.097))
  , JointDef "mHindLimbsRoot"            0  (V3  (-0.200)   0.000    0.084)
  , JointDef "mHindLimb1Left"          124  (V3  (-0.204)   0.129  (-0.125))
  , JointDef "mHindLimb2Left"          125  (V3    0.002  (-0.046) (-0.491))
  , JointDef "mHindLimb3Left"          126  (V3  (-0.030) (-0.003) (-0.468))
  , JointDef "mHindLimb4Left"          127  (V3    0.112    0.000  (-0.061))
  , JointDef "mHindLimb1Right"         124  (V3  (-0.204) (-0.129) (-0.125))
  , JointDef "mHindLimb2Right"         129  (V3    0.002    0.046  (-0.491))
  , JointDef "mHindLimb3Right"         130  (V3  (-0.030)   0.003  (-0.468))
  , JointDef "mHindLimb4Right"         131  (V3    0.112    0.000  (-0.061))
  -- Collision volumes (indices 133-158) for volume morphs
  , JointDef "PELVIS"                    0  (V3  (-0.010)   0.000  (-0.020))
  , JointDef "BUTT"                      0  (V3  (-0.060)   0.000  (-0.100))
  , JointDef "BELLY"                     3  (V3    0.028    0.000    0.040)
  , JointDef "LEFT_HANDLE"               3  (V3    0.000    0.100    0.058)
  , JointDef "RIGHT_HANDLE"              3  (V3    0.000  (-0.100)   0.058)
  , JointDef "LOWER_BACK"                3  (V3    0.000    0.000    0.023)
  , JointDef "CHEST"                     6  (V3    0.028    0.000    0.070)
  , JointDef "LEFT_PEC"                  6  (V3    0.119    0.082    0.042)
  , JointDef "RIGHT_PEC"                 6  (V3    0.119  (-0.082)   0.042)
  , JointDef "UPPER_BACK"                6  (V3    0.000    0.000    0.017)
  , JointDef "NECK"                      7  (V3    0.000    0.000    0.020)
  , JointDef "HEAD"                      8  (V3    0.020    0.000    0.070)
  , JointDef "L_CLAVICLE"               58  (V3    0.020    0.000    0.020)
  , JointDef "L_UPPER_ARM"              59  (V3    0.000    0.120    0.010)
  , JointDef "L_LOWER_ARM"              60  (V3    0.000    0.100    0.000)
  , JointDef "L_HAND"                   61  (V3    0.010    0.050    0.000)
  , JointDef "R_CLAVICLE"               77  (V3    0.020    0.000    0.020)
  , JointDef "R_UPPER_ARM"              78  (V3    0.000  (-0.120)   0.010)
  , JointDef "R_LOWER_ARM"              79  (V3    0.000  (-0.100)   0.000)
  , JointDef "R_HAND"                   80  (V3    0.010  (-0.050)   0.000)
  , JointDef "L_UPPER_LEG"             112  (V3  (-0.020) (-0.050) (-0.220))
  , JointDef "L_LOWER_LEG"             113  (V3  (-0.020)   0.000  (-0.200))
  , JointDef "L_FOOT"                  114  (V3    0.077    0.000  (-0.041))
  , JointDef "R_UPPER_LEG"             107  (V3  (-0.020)   0.050  (-0.220))
  , JointDef "R_LOWER_LEG"             108  (V3  (-0.020)   0.000  (-0.200))
  , JointDef "R_FOOT"                  109  (V3    0.077    0.000  (-0.041))
  ]

-- ================================================================
-- Skeleton computation
-- ================================================================

-- | Joint name → index lookup table.
-- FS legacy-ALIAS support (2026-07-01, the sim-scale exploding-avatar fix): meshes
-- in the wild carry avatar_skeleton.xml alias joint names — "Chest"/"Skull"/… =
-- the standard bone name minus the "m" prefix ([JointRemap] UNMAPPED caught them
-- live at TestVenue). Without the alias, buildJointRemap's vertex remap falls back to
-- global slot 0 (mPelvis) while the palette pair-builder DROPS the joint — so for
-- a mesh with no mPelvis pair, invBind[0] stays identity and the GPU multiplies a
-- raw pelvis WORLD matrix into those vertices = sim-sized explosion. Alias every
-- "mXxx" bone as "Xxx" so decode remap + palette pairs + overrides all resolve
-- consistently. Map.union is left-biased: real skeleton names always win; CV
-- names (all-caps "CHEST" etc.) are case-distinct so no collision.
jointNameIndex :: Map String Int
jointNameIndex = base `Map.union` aliases `Map.union` attachAliases
  where
    base = Map.fromList
      [(jdName j, i) | (i, j) <- zip [0..] (V.toList defaultSkeleton)]
    aliases = Map.fromList
      [ (drop 1 nm, i)
      | (i, j) <- zip [0..] (V.toList defaultSkeleton)
      , let nm = jdName j
      , take 1 nm == "m"
      ]
    -- Attachment-point NAME aliases (2026-07-01 #2 — the "Alt Left Ear"
    -- sim-scale exploding-EARS class caught live at TestVenue [JointRemap]
    -- UNMAPPED av=37b411b4, + the jc=109 legacy "L Forearm"/"Avatar Center"
    -- class): meshes in the wild rig to avatar_lad.xml attachment-POINT
    -- names, which are neither bone names nor de-m aliases. Resolve each to
    -- its parented BONE via the same table the attachment renderer uses
    -- (attachmentJointName). Approximation: the 159-slot palette has no
    -- attachment-point joints, so the parent bone's world matrix stands in
    -- for the point's — error bounded by the point's local offset (~cm),
    -- vs the pre-fix slot-0 identity-invBind sim-sized explosion.
    -- LOWEST precedence (rightmost union): "Skull" the BONE (de-m alias of
    -- mSkull) must keep winning over "Skull" the attachment point (mHead).
    attachAliases = Map.fromList
      [ (attName, idx)
      | (aid, attName) <- attachmentPointNames
      , Just boneName <- [attachmentJointName aid]
      , Just idx <- [Map.lookup boneName base]
      ]

-- | Canonical avatar_lad.xml attachment-point NAMES by id (non-HUD; HUD ids
-- 31-38 target mScreen which BG does not model). These are the strings mesh
-- creators' rigs carry when bound to attachment points ("Alt Left Ear",
-- "L Forearm", "Avatar Center", …). Names match the attachmentPelvisOffset /
-- attachmentJointName comments; parenting comes from attachmentJointName so
-- the skinning alias and the attachment renderer can never disagree.
attachmentPointNames :: [(Word8, String)]
attachmentPointNames =
  [ (1,"Chest"), (2,"Skull"), (3,"Left Shoulder"), (4,"Right Shoulder")
  , (5,"Left Hand"), (6,"Right Hand"), (7,"Left Foot"), (8,"Right Foot")
  , (9,"Spine"), (10,"Pelvis"), (11,"Mouth"), (12,"Chin")
  , (13,"Left Ear"), (14,"Right Ear"), (15,"Left Eyeball"), (16,"Right Eyeball")
  , (17,"Nose"), (18,"R Upper Arm"), (19,"R Forearm"), (20,"L Upper Arm")
  , (21,"L Forearm"), (22,"Right Hip"), (23,"R Upper Leg"), (24,"R Lower Leg")
  , (25,"Left Hip"), (26,"L Upper Leg"), (27,"L Lower Leg"), (28,"Stomach")
  , (29,"Left Pec"), (30,"Right Pec"), (39,"Neck"), (40,"Avatar Center")
  , (41,"Left Ring Finger"), (42,"Right Ring Finger"), (43,"Tail Base")
  , (44,"Tail Tip"), (45,"Left Wing"), (46,"Right Wing"), (47,"Jaw")
  , (48,"Alt Left Ear"), (49,"Alt Right Ear"), (50,"Alt Left Eye")
  , (51,"Alt Right Eye"), (52,"Tongue"), (53,"Groin")
  , (54,"Left Hind Foot"), (55,"Right Hind Foot")
  ]

-- | Look up a joint index by name.
lookupJointIndex :: String -> Maybe Int
lookupJointIndex = flip Map.lookup jointNameIndex

-- | Rest-pose world matrices for all 159 joints (133 bones + 26 CVs).
-- Uses lazy self-reference: each entry references its parent's computed
-- world matrix. Since parents always have lower indices (DFS order),
-- evaluation terminates correctly.
-- Root (mPelvis) gets identity; all others get parent_world * translate(restPos).
defaultRestWorldMatrices :: Vector (M44 Float)
defaultRestWorldMatrices = result
  where
    result = V.generate (V.length defaultSkeleton) $ \i ->
      let j = defaultSkeleton V.! i
      in if jdParent j < 0
         then identity4
         else (result V.! jdParent j) !*! mkTranslation (jdRestPos j)

-- | First skeleton index of a collision volume joint (133-158 = 26 CVs).
-- Standard bones occupy indices 0..132; collision volumes occupy 133..158.
cvBaseStart :: Int
cvBaseStart = 133

-- | Per-axis CV base scales sourced from Firestorm's avatar_skeleton.xml
-- collision_volume "scale" attribute (chest-above-head fix arc 2026-05-25).
-- Index i maps to skeleton index (cvBaseStart + i), and corresponds 1:1 to
-- the CV ordering in 'defaultSkeleton' (PELVIS at 133, BUTT at 134, ...).
--
-- The SL fitted-mesh convention bakes ~(1 / cv_scale) into invBind matrix
-- columns at upload time. To recover unit net scale we apply the inverse
-- (per-axis cv_scale) to the CV's defaultRestWorld scale component:
--   palette[CV] = T(worldPos) * S(cv_scale) ; palette × invBind ≈ identity
-- This replaces the uniform 0.1 approximation used in e434f889.
cvBaseScales :: Vector (V3 Float)
cvBaseScales = V.fromList
  [ V3 0.12 0.16 0.17   -- 133: PELVIS
  , V3 0.10 0.10 0.10   -- 134: BUTT
  , V3 0.09 0.13 0.15   -- 135: BELLY
  , V3 0.05 0.05 0.05   -- 136: LEFT_HANDLE
  , V3 0.05 0.05 0.05   -- 137: RIGHT_HANDLE
  , V3 0.09 0.13 0.15   -- 138: LOWER_BACK
  , V3 0.11 0.15 0.20   -- 139: CHEST
  , V3 0.05 0.05 0.05   -- 140: LEFT_PEC
  , V3 0.05 0.05 0.05   -- 141: RIGHT_PEC
  , V3 0.09 0.13 0.15   -- 142: UPPER_BACK
  , V3 0.05 0.06 0.08   -- 143: NECK
  , V3 0.11 0.09 0.12   -- 144: HEAD
  , V3 0.07 0.14 0.05   -- 145: L_CLAVICLE
  , V3 0.05 0.17 0.05   -- 146: L_UPPER_ARM
  , V3 0.04 0.14 0.04   -- 147: L_LOWER_ARM
  , V3 0.05 0.08 0.03   -- 148: L_HAND
  , V3 0.07 0.14 0.05   -- 149: R_CLAVICLE
  , V3 0.05 0.17 0.05   -- 150: R_UPPER_ARM
  , V3 0.04 0.14 0.04   -- 151: R_LOWER_ARM
  , V3 0.05 0.08 0.03   -- 152: R_HAND
  , V3 0.09 0.09 0.32   -- 153: L_UPPER_LEG
  , V3 0.06 0.06 0.25   -- 154: L_LOWER_LEG
  , V3 0.13 0.05 0.05   -- 155: L_FOOT
  , V3 0.09 0.09 0.32   -- 156: R_UPPER_LEG
  , V3 0.06 0.06 0.25   -- 157: R_LOWER_LEG
  , V3 0.13 0.05 0.05   -- 158: R_FOOT
  ]

-- ================================================================
-- Collision-volume REST ROTATIONS (Fix R, 2026-09-15)
-- ================================================================
--
-- 'JointDef' is @(name, parent, restPos)@ and carries no rotation, so until
-- this table landed our neutral skeleton chained PURE TRANSLATIONS. Thirteen
-- of the twenty-six collision volumes have a non-zero canonical rest rotation,
-- so for those thirteen the rest transform we handed the shader was incomplete
-- and every CV-weighted vertex was rotated about its own volume by exactly the
-- angle we dropped.
--
-- WHERE THESE NUMBERS COME FROM. Two independent in-repo sources, which agree:
--
--   (1) MEASURED FROM THE ASSETS THEMSELVES (primary, and the authority).
--       A rigged asset's @inverse_bind_matrix@ is the inverse of that joint's
--       world matrix in the neutral skeleton its creator authored against, so
--           restW_neutral[j] * invBind[j] == IDENTITY
--       is the specification, with no tolerance and no oracle needed. The
--       @[FITMESH-RES]@ instrument (PaletteEngine.hs) measures that product per
--       joint per asset. Over the 242 meshes in the owner's 2026-09-13 Velvet
--       capture whose own standard-BONE control is exact (<0.5 deg over >=5
--       bones), 2,541 collision-volume measurements give a residual of
--       @T * R^-1 * T^-1@ -- a pure rotation about the volume's own origin --
--       with these medians (angle, and the residual's axis; R = the negation):
--         PELVIS 8.002 (0,-1,0)    BELLY 8.433 (0,-1,0)   CHEST 10.173 (0,1,0)
--         L/R_PEC 4.290 (0,-1,0)   L_UPPER_ARM 5.201 (1,0,0)
--         L_LOWER_ARM 3.050 (1,0,0)   L_HAND 10.439 (0.287,-0.013,0.958)
--         R_UPPER_ARM 5.201 (-1,0,0)  R_LOWER_ARM 3.050 (-1,0,0)
--         R_HAND 10.439 (-0.287,-0.025,-0.958)  L/R_FOOT 10.000 (0,-1,0)
--       and EXACTLY 0.000 on the other thirteen: BUTT, both HANDLEs, both
--       BACKs, NECK, HEAD, both CLAVICLEs, both UPPER_LEGs, both LOWER_LEGs.
--       Full evidence: @memory/project-fitted-mesh-clothing-intersection-report-2026-09-14.md@
--       and @memory/_FIX_R_CV_REST_ROTATIONS_2026-09-15.md@ (the fix + its gate).
--
--   (2) The canonical degree triples tabulated in our own
--       @docs/HAND-DROOP-DIRECTIVE.md:33-47@ since 2026-03-08, unused until now.
--
--   The two agree on the PARTITION (which thirteen are non-zero), on every SIGN
--   and every AXIS, and on nine of thirteen magnitudes to three decimals. The
--   other four read slightly HIGH in the measurement -- BELLY 8.433, CHEST
--   10.173, UPPER_ARM 5.201, LOWER_ARM 3.050 -- and the 09-15 acceptance leg
--   showed WHY, so the in-repo triples are what ship: those same four volumes
--   are the ones whose 's=' column norms depart most from 1.0 (BELLY
--   0.754/0.814/0.949, CHEST 0.759/0.782/0.863, UPPER_ARM 0.833/0.682/0.832),
--   i.e. 'cvBaseScales' disagrees with the assets there, and a diagonal scale
--   error D turns the residual into D*R^-1, whose COLUMN-NORMALIZED angle is
--   inflated above the true one. The volumes with 's' exactly 1.0 -- both FEET
--   and R_HAND -- measured EXACTLY their in-repo value and collapse to exactly
--   0.000 after the fix, which is the control that settles it.
--
--   The composition convention is also recovered from our own measurement, not
--   assumed: only @R = Rz(rz) * Ry(ry) * Rx(rx)@ reproduces R_HAND's measured
--   residual axis @(-0.287,-0.025,-0.958)@ to three decimals INCLUDING the small
--   y cross-term that a single-axis rotation cannot produce. (L_HAND's measured
--   y of -0.013 is the one number we do not take at face value: L and R must be
--   mirror images, the mirror maps a rotation axis (ax,ay,az) to (-ax,ay,-az),
--   and R_HAND has n=95 against L_HAND's n=50. We use the symmetric value.)
--
-- The 26 quaternions below are @(w,x,y,z)@, PRE-COMPOSED from those triples so
-- that no tier does per-frame trigonometry and so that the Haskell, C++ and GPU
-- tiers can hold BIT-IDENTICAL literals (they cannot share a computation).
-- The identical table lives at @engine/anim_solve.cpp@ (@kCvRestRot@), whence
-- the S2G skeleton upload hands it to the compute tier.
--
-- APPLICATION. The rotation is composed into the joint's world rotation on the
-- RIGHT and BEFORE scale: @T(worldPos) * R(chain) * R(rest) * S(scale)@. This is
-- safe to do as a leaf-local edit because NO joint is parented to a collision
-- volume (CV parents are 0,3,6,7,8,58..114 -- all standard bones), so a CV's
-- rest rotation never propagates down a chain and the scratch rotation buffer
-- keeps the UNcomposed chain quaternion.
--
-- PIN CLASS: FREE. Pure table lookup + one quaternion multiply on 26 of 159
-- joints inside solves that already run a full quaternion chain on all 159;
-- no allocation, no ordering requirement, no thread affinity.

-- | Opt-OUT gate (@OPENGIRL_CV_REST_ROT=0@ restores the pre-Fix-R behaviour
-- exactly, for a one-binary A\/B). Ships ON, per CLAUDE.md.
{-# NOINLINE cvRestRotEnabled #-}
cvRestRotEnabled :: Bool
cvRestRotEnabled =
  unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_CV_REST_ROT")

-- | The canonical collision-volume rest rotations as unit quaternions
-- @(w,x,y,z)@, index @i@ = skeleton index @cvBaseStart + i@. Thirteen entries
-- are identity. This is the RAW table, ungated -- consumers want 'cvRestRot'.
cvRestRotTable :: Vector (V4 Float)
cvRestRotTable = V.fromList
  [ V4 0.9975640502598242   0.0                     0.0697564737441253     0.0                     -- 133: PELVIS       (0, 8, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 134: BUTT         (0, 0, 0)
  , V4 0.9975640502598242   0.0                     0.0697564737441253     0.0                     -- 135: BELLY        (0, 8, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 136: LEFT_HANDLE  (0, 0, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 137: RIGHT_HANDLE (0, 0, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 138: LOWER_BACK   (0, 0, 0)
  , V4 0.99619469809174555  0.0                   (-0.087155742747658166)  0.0                     -- 139: CHEST        (0, -10, 0)
  , V4 0.99929930566211544  0.0                     0.037428568009129359   0.0                     -- 140: LEFT_PEC     (0, 4.290, 0)
  , V4 0.99929930566211544  0.0                     0.037428568009129359   0.0                     -- 141: RIGHT_PEC    (0, 4.290, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 142: UPPER_BACK   (0, 0, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 143: NECK         (0, 0, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 144: HEAD         (0, 0, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 145: L_CLAVICLE   (0, 0, 0)
  , V4 0.9990482215818578 (-0.043619387365336)      0.0                    0.0                     -- 146: L_UPPER_ARM  (-5, 0, 0)
  , V4 0.99965732497555726 (-0.026176948307873153)  0.0                    0.0                     -- 147: L_LOWER_ARM  (-3, 0, 0)
  , V4 0.99585332704922724 (-0.026077337116524924)  0.0022814713726397383 (-0.087125876651381787)  -- 148: L_HAND       (-3, 0, -10)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 149: R_CLAVICLE   (0, 0, 0)
  , V4 0.9990482215818578   0.043619387365336       0.0                    0.0                     -- 150: R_UPPER_ARM  (5, 0, 0)
  , V4 0.99965732497555726  0.026176948307873153    0.0                    0.0                     -- 151: R_LOWER_ARM  (3, 0, 0)
  , V4 0.99585332704922724  0.026077337116524924    0.0022814713726397383  0.087125876651381787    -- 152: R_HAND       (3, 0, 10)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 153: L_UPPER_LEG  (0, 0, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 154: L_LOWER_LEG  (0, 0, 0)
  , V4 0.99619469809174555  0.0                     0.087155742747658166   0.0                     -- 155: L_FOOT       (0, 10.000, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 156: R_UPPER_LEG  (0, 0, 0)
  , V4 1.0                  0.0                     0.0                    0.0                     -- 157: R_LOWER_LEG  (0, 0, 0)
  , V4 0.99619469809174555  0.0                     0.087155742747658166   0.0                     -- 158: R_FOOT       (0, 10.000, 0)
  ]

-- | 'cvRestRotTable', or 26 identity quaternions when
-- @OPENGIRL_CV_REST_ROT=0@. Every Haskell consumer reads THIS, so the OFF arm
-- is bit-identical to the pre-Fix-R build (a quaternion multiply by identity
-- and a 3x3 expansion of identity both reproduce the old bytes exactly).
{-# NOINLINE cvRestRot #-}
cvRestRot :: Vector (V4 Float)
cvRestRot
  | cvRestRotEnabled = cvRestRotTable
  | otherwise        = V.replicate (V.length cvRestRotTable) (V4 1 0 0 0)

-- | Rest-pose world matrices WITH the fitted-mesh CV base scales on the
-- CV entries' diagonals (bones 0..132 identical to
-- 'defaultRestWorldMatrices'). Bit-identical to what
-- 'computeDistortedRestDirect' produces for empty distortions and no
-- overrides: rest world positions are pure translation chains, and with
-- identity rest rotation the per-axis scale lands on the diagonal.
--
-- Every palette-feeding fill of an avatar's world-mats buffer MUST use
-- THIS vector, never plain 'defaultRestWorldMatrices': fitted-mesh
-- invBind bakes ~(1/cv_scale) into CV columns, so an unscaled (or
-- identity) CV world matrix renders CV-rigged vertices at 1/cv_scale
-- ≈ 3-30x — the giant-avatar explosion class (2026-07-02 fix).
-- Fix R (2026-09-15): the CV 3x3 is now @R(rest) * S(cv_scale)@, not @S@ alone
-- (see 'cvRestRot'). With an identity rest quaternion this reproduces the old
-- diagonal byte-for-byte, so the @OPENGIRL_CV_REST_ROT=0@ arm is unchanged.
defaultRestWorldMatricesCvScaled :: Vector (M44 Float)
defaultRestWorldMatricesCvScaled = V.imap scaleCv defaultRestWorldMatrices
  where
    scaleCv i (V4 (V4 _ _ _ px) (V4 _ _ _ py) (V4 _ _ _ pz) w)
      | i >= cvBaseStart
      , V3 sx sy sz <- cvBaseScales V.! (i - cvBaseStart)
      , V4 rw rx ry rz <- cvRestRot V.! (i - cvBaseStart)
      = let x2 = rx+rx; y2 = ry+ry; z2 = rz+rz
            xx = rx*x2; xy = rx*y2; xz = rx*z2
            yy = ry*y2; yz = ry*z2; zz = rz*z2
            wx = rw*x2; wy = rw*y2; wz = rw*z2
        in V4 (V4 ((1-yy-zz)*sx) ((xy-wz)*sy)    ((xz+wy)*sz)    px)
              (V4 ((xy+wz)*sx)   ((1-xx-zz)*sy)  ((yz-wx)*sz)    py)
              (V4 ((xz-wy)*sx)   ((yz+wx)*sy)    ((1-xx-yy)*sz)  pz)
              w
    scaleCv _ m = m

-- | Look up a joint's rest-pose world position by name.
lookupJointWorldPos :: String -> Maybe (V3 Float)
lookupJointWorldPos name = do
  idx <- Map.lookup name jointNameIndex
  let mat = defaultRestWorldMatrices V.! idx
  Just (matrixTranslation mat)

-- ================================================================
-- Matrix utilities
-- ================================================================

identity4 :: M44 Float
identity4 = V4 (V4 1 0 0 0) (V4 0 1 0 0) (V4 0 0 1 0) (V4 0 0 0 1)

mkTranslation :: V3 Float -> M44 Float
mkTranslation (V3 x y z) = V4
  (V4 1 0 0 x)
  (V4 0 1 0 y)
  (V4 0 0 1 z)
  (V4 0 0 0 1)

matrixTranslation :: M44 Float -> V3 Float
matrixTranslation (V4 (V4 _ _ _ tx) (V4 _ _ _ ty) (V4 _ _ _ tz) _) = V3 tx ty tz
