{-# LANGUAGE BangPatterns #-}
-- | S1c blob serialization for the engine-side anim-asset registry.
--
-- Serializes a decoded 'AnimAsset' (Viewer.AnimDecode) into the flat,
-- little-endian keyframe blob the engine (anim_solve.cpp) stores once per anim.
-- The engine treats the blob opaquely except for header[0] (numJoints); the
-- round-trip oracle byte-compares register-then-echo, so this layout is the
-- single source of truth for both sides.
--
-- LAYOUT (all fields 4 bytes, little-endian):
--   Header:
--     numJoints  : Int32   (count AFTER dropping unknown-name joints)
--     aaPriority : Int32
--     aaLoop     : Int32   (0/1)
--     aaLoopIn   : Float32
--     aaLoopOut  : Float32
--     aaDuration : Float32
--     aaEaseIn   : Float32
--     aaEaseOut  : Float32
--   Per joint, in aaJoints PARSE ORDER (design #7), unknown names dropped:
--     jointIdx   : Int32   (pre-resolved via lookupJointIndex, 0 <= idx < 159)
--     jaPriority : Int32
--     numRotKeys : Int32
--     rot keys x numRotKeys : [time,f32][qw,f32][qx,f32][qy,f32][qz,f32]  (20 B)
--     numPosKeys : Int32
--     pos keys x numPosKeys : [time,f32][px,f32][py,f32][pz,f32]          (16 B)
--
-- hasPos is IMPLICIT: numPosKeys == 0 means the joint has no position channel
-- (jpPosition = Nothing downstream); numPosKeys > 0 means it has one. This
-- preserves AnimDecode's null-jaPosKeys distinction exactly (no zero-vec collapse).
--
-- HARD MODULE RULE: {-# INLINE #-} on every exported function (GHC binary-layout
-- sensitivity breaks TP without it).
module Viewer.Skinning.AnimBlob
  ( serializeAnimAsset
  , uuidToWord64Pair
  , syntheticTestAsset
  , syntheticTestBlob
  ) where

import Data.Int (Int32)
import Data.Word (Word64)
import Data.Bits (shiftL, (.|.))
import Data.List (foldl')
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.ByteString.Builder
  ( Builder, toLazyByteString, word32LE, int32LE )
import GHC.Float (castFloatToWord32)
import Linear (Quaternion(..), V3(..))

import LLCommon.UUID (LLUUID, uuidBytes)
import Viewer.AnimDecode (AnimAsset(..), JointAnim(..), RotKey(..), PosKey(..))
import Viewer.Skeleton (lookupJointIndex, skeletonBoneCount)

-- | Little-endian Float32 (bit-cast to Word32; no dependency on newer
-- bytestring 'floatLE').
{-# INLINE f32 #-}
f32 :: Float -> Builder
f32 = word32LE . castFloatToWord32

-- | Little-endian Int32.
{-# INLINE i32 #-}
i32 :: Int32 -> Builder
i32 = int32LE

-- | Resolve each joint's name to a skeleton index, dropping unknown names and
-- out-of-range indices EXACTLY as resolveJointPoses does (AnimationState.hs
-- :174-175 unknown-skip + :204 idx<skeletonBoneCount bound). Preserves parse
-- order.
{-# INLINE resolvedJoints #-}
resolvedJoints :: [JointAnim] -> [(Int, JointAnim)]
resolvedJoints js =
  [ (idx, ja)
  | ja <- js
  , Just idx <- [lookupJointIndex (jaJointName ja)]
  , idx >= 0 && idx < skeletonBoneCount
  ]

-- | Serialize a decoded 'AnimAsset' to the flat little-endian registry blob.
-- Pure ByteString build — safe to run on the forkIO fetch worker (no engine call).
{-# INLINE serializeAnimAsset #-}
serializeAnimAsset :: AnimAsset -> ByteString
serializeAnimAsset asset =
  let kept    = resolvedJoints (aaJoints asset)
      nJoints = length kept
      header = mconcat
        [ i32 (fromIntegral nJoints)
        , i32 (aaPriority asset)
        , i32 (if aaLoop asset then 1 else 0)
        , f32 (aaLoopIn asset)
        , f32 (aaLoopOut asset)
        , f32 (aaDuration asset)
        , f32 (aaEaseIn asset)
        , f32 (aaEaseOut asset)
        ]
      rotKeyB (RotKey t (Quaternion w (V3 x y z))) =
        mconcat [ f32 t, f32 w, f32 x, f32 y, f32 z ]
      posKeyB (PosKey t (V3 x y z)) =
        mconcat [ f32 t, f32 x, f32 y, f32 z ]
      jointB (idx, ja) = mconcat
        [ i32 (fromIntegral idx)
        , i32 (jaPriority ja)
        , i32 (fromIntegral (length (jaRotKeys ja)))
        , mconcat (map rotKeyB (jaRotKeys ja))
        , i32 (fromIntegral (length (jaPosKeys ja)))
        , mconcat (map posKeyB (jaPosKeys ja))
        ]
  in LBS.toStrict (toLazyByteString (header <> mconcat (map jointB kept)))

-- | Split a 16-byte 'LLUUID' into a big-endian (hi, lo) 'Word64' pair for the
-- engine registry key. Big-endian matches the UUID's stored byte order.
{-# INLINE uuidToWord64Pair #-}
uuidToWord64Pair :: LLUUID -> (Word64, Word64)
uuidToWord64Pair u =
  let bs = uuidBytes u
      be !off = foldl' (\ !acc i -> (acc `shiftL` 8) .|. fromIntegral (BS.index bs (off + i)))
                       (0 :: Word64) [0 .. 7]
  in (be 0, be 8)

-- | Synthetic 2-joint asset for the boot round-trip oracle: joint 1 has a
-- position channel (1 pos key) + 3 rot keys; joint 2 has NO position channel
-- (0 pos keys) + 2 rot keys. Both names resolve (mPelvis / mHead), so neither is
-- dropped. Exercises the implicit-hasPos distinction end-to-end.
{-# INLINE syntheticTestAsset #-}
syntheticTestAsset :: AnimAsset
syntheticTestAsset = AnimAsset
  { aaPriority = 3
  , aaDuration = 2.5
  , aaLoopIn   = 0.25
  , aaLoopOut  = 2.0
  , aaLoop     = True
  , aaEaseIn   = 0.5
  , aaEaseOut  = 0.75
  , aaHandPose = 0
  , aaJoints   =
      [ JointAnim "mPelvis" 4
          [ RotKey 0.0  (Quaternion 1.0       (V3 0.0       0.0 0.0))
          , RotKey 1.25 (Quaternion 0.9238795 (V3 0.3826834 0.0 0.0))
          , RotKey 2.5  (Quaternion 0.7071068 (V3 0.0 0.7071068 0.0))
          ]
          [ PosKey 0.0 (V3 0.1 0.2 0.3) ]          -- has position channel
      , JointAnim "mHead" 5
          [ RotKey 0.0 (Quaternion 1.0 (V3 0.0 0.0 0.0))
          , RotKey 2.5 (Quaternion 0.0 (V3 1.0 0.0 0.0))
          ]
          []                                         -- NO position channel
      ]
  }

-- | Pre-serialized synthetic blob for the boot oracle.
{-# INLINE syntheticTestBlob #-}
syntheticTestBlob :: ByteString
syntheticTestBlob = serializeAnimAsset syntheticTestAsset
