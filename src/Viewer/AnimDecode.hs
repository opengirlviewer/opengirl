{-# LANGUAGE BangPatterns #-}
-- | Binary .anim asset decoder for Second Life animations.
-- Parses the LL keyframe motion format (version 1.0):
-- per-joint rotation/position keyframes with U16 quantization.
module Viewer.AnimDecode
  ( AnimAsset(..)
  , JointAnim(..)
  , RotKey(..)
  , PosKey(..)
  , decodeAnim
  , evalRotation
  , evalPosition
  ) where

import Data.Word (Word16, Word32)
import Data.Int (Int32)
import Data.Bits ((.&.), shiftR, shiftL, (.|.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Linear (Quaternion(..), V3(..))
import GHC.Float (castWord32ToFloat)

-- | Decoded animation asset.
data AnimAsset = AnimAsset
  { aaPriority :: !Int32
  , aaDuration :: !Float
  , aaLoopIn   :: !Float
  , aaLoopOut  :: !Float
  , aaLoop     :: !Bool
  , aaEaseIn   :: !Float
  , aaEaseOut  :: !Float
  , aaHandPose :: !Int32
  , aaJoints   :: ![JointAnim]
  } deriving (Show)

-- | Per-joint animation data: rotation and position keyframes.
data JointAnim = JointAnim
  { jaJointName :: !String
  , jaPriority  :: !Int32
  , jaRotKeys   :: ![RotKey]   -- time-sorted
  , jaPosKeys   :: ![PosKey]   -- time-sorted
  } deriving (Show)

-- | Rotation keyframe: time + quaternion.
data RotKey = RotKey !Float !(Quaternion Float)
  deriving (Show)

-- | Position keyframe: time + offset.
data PosKey = PosKey !Float !(V3 Float)
  deriving (Show)

-- ================================================================
-- Binary helpers
-- ================================================================

getU16LE :: ByteString -> Int -> Word16
getU16LE bs off =
  let b0 = fromIntegral (BS.index bs off) :: Word16
      b1 = fromIntegral (BS.index bs (off + 1)) :: Word16
  in b0 .|. (b1 `shiftL` 8)

getS32LE :: ByteString -> Int -> Int32
getS32LE bs off =
  let b0 = fromIntegral (BS.index bs off) :: Word32
      b1 = fromIntegral (BS.index bs (off + 1)) :: Word32
      b2 = fromIntegral (BS.index bs (off + 2)) :: Word32
      b3 = fromIntegral (BS.index bs (off + 3)) :: Word32
      w = b0 .|. (b1 `shiftL` 8) .|. (b2 `shiftL` 16) .|. (b3 `shiftL` 24)
  in fromIntegral w :: Int32

getF32LE :: ByteString -> Int -> Float
getF32LE bs off =
  let b0 = fromIntegral (BS.index bs off) :: Word32
      b1 = fromIntegral (BS.index bs (off + 1)) :: Word32
      b2 = fromIntegral (BS.index bs (off + 2)) :: Word32
      b3 = fromIntegral (BS.index bs (off + 3)) :: Word32
      w = b0 .|. (b1 `shiftL` 8) .|. (b2 `shiftL` 16) .|. (b3 `shiftL` 24)
  in castWord32ToFloat w

-- | Read null-terminated string, return (string, bytesConsumed including null).
getNullStr :: ByteString -> Int -> (String, Int)
getNullStr bs off =
  let bytes = BS.drop off bs
      nullIdx = case BS.elemIndex 0 bytes of
                  Just i  -> i
                  Nothing -> BS.length bytes
      str = map (toEnum . fromIntegral) $ BS.unpack (BS.take nullIdx bytes)
  in (str, nullIdx + 1)

-- ================================================================
-- Dequantization
-- ================================================================

-- | Dequantize U16 to float in range [lo, hi].
dequantU16 :: Float -> Float -> Word16 -> Float
dequantU16 lo hi v = lo + (fromIntegral v / 65535.0) * (hi - lo)

-- | Dequantize rotation component: range [-1, 1].
dequantRot :: Word16 -> Float
dequantRot = dequantU16 (-1.0) 1.0

-- | Dequantize position component: range [-5, 5] (LL_MAX_PELVIS_OFFSET).
dequantPos :: Word16 -> Float
dequantPos = dequantU16 (-5.0) 5.0

-- | Dequantize time: range [0, duration].
dequantTime :: Float -> Word16 -> Float
dequantTime dur = dequantU16 0.0 dur

-- ================================================================
-- Keyframe evaluation
-- ================================================================

-- | Evaluate rotation at time t by interpolating between keyframes.
-- Returns identity quaternion if no keys.
evalRotation :: Float -> [RotKey] -> Quaternion Float
evalRotation _ [] = Quaternion 1 (V3 0 0 0)
evalRotation _ [RotKey _ q] = q
evalRotation t keys = go keys
  where
    go [RotKey _ q] = q  -- past last key
    go (RotKey t0 q0 : rest@(RotKey t1 q1 : _))
      | t <= t0   = q0
      | t >= t1   = go rest
      | otherwise =
          let u = (t - t0) / (t1 - t0)
          in nlerp u q0 q1
    go _ = Quaternion 1 (V3 0 0 0)

-- | Evaluate position at time t by interpolating between keyframes.
-- Returns zero if no keys.
evalPosition :: Float -> [PosKey] -> V3 Float
evalPosition _ [] = V3 0 0 0
evalPosition _ [PosKey _ p] = p
evalPosition t keys = go keys
  where
    go [PosKey _ p] = p
    go (PosKey t0 p0 : rest@(PosKey t1 p1 : _))
      | t <= t0   = p0
      | t >= t1   = go rest
      | otherwise =
          let u = (t - t0) / (t1 - t0)
          in lerp3 u p0 p1
    go _ = V3 0 0 0

-- | Normalized linear interpolation for quaternions.
nlerp :: Float -> Quaternion Float -> Quaternion Float -> Quaternion Float
nlerp u (Quaternion w0 (V3 x0 y0 z0)) (Quaternion w1 (V3 x1 y1 z1)) =
  let -- Ensure shortest path (dot product check)
      dot = w0*w1 + x0*x1 + y0*y1 + z0*z1
      (w1', x1', y1', z1') = if dot < 0
        then (-w1, -x1, -y1, -z1)
        else (w1, x1, y1, z1)
      w = w0 + u * (w1' - w0)
      x = x0 + u * (x1' - x0)
      y = y0 + u * (y1' - y0)
      z = z0 + u * (z1' - z0)
      mag = sqrt (w*w + x*x + y*y + z*z)
  in if mag > 0.0001
     then Quaternion (w/mag) (V3 (x/mag) (y/mag) (z/mag))
     else Quaternion 1 (V3 0 0 0)

-- | Linear interpolation for V3.
lerp3 :: Float -> V3 Float -> V3 Float -> V3 Float
lerp3 u (V3 x0 y0 z0) (V3 x1 y1 z1) =
  V3 (x0 + u * (x1 - x0)) (y0 + u * (y1 - y0)) (z0 + u * (z1 - z0))

-- ================================================================
-- Main decoder
-- ================================================================

-- | Decode a binary .anim asset. Returns Left on parse error.
decodeAnim :: ByteString -> Either String AnimAsset
decodeAnim bs
  | BS.length bs < 24 = Left "Too short for header"
  | otherwise = do
      let version    = getU16LE bs 0
          subVersion = getU16LE bs 2
      if version /= 1 || subVersion /= 0
        then Left $ "Unsupported version: " ++ show version ++ "." ++ show subVersion
        else parseV1 bs

parseV1 :: ByteString -> Either String AnimAsset
parseV1 bs = do
  let priority = getS32LE bs 4
      duration = getF32LE bs 8
  -- emote_name is a null-terminated string at offset 12
  let (_, emoteLen) = getNullStr bs 12
      off1 = 12 + emoteLen
  if BS.length bs < off1 + 28
    then Left "Too short after emote"
    else do
      let loopIn   = getF32LE bs off1
          loopOut  = getF32LE bs (off1 + 4)
          loop     = getS32LE bs (off1 + 8) /= 0
          easeIn   = getF32LE bs (off1 + 12)
          easeOut  = getF32LE bs (off1 + 16)
          handPose = getS32LE bs (off1 + 20)
          numJoints = fromIntegral (getS32LE bs (off1 + 24)) :: Int
          off2 = off1 + 28
      -- [ANIM-COUNTS]: the count must not be negative. Every
      -- non-negative count is bounded by the asset
      -- length (each joint consumes >= 13 bytes, so the loop ends Truncated).
      if numJoints < 0
        then Left $ "Bad joint count " ++ show numJoints
        else do
          -- Parse joints
          joints <- parseJointsLoop bs off2 numJoints duration []
          Right AnimAsset
            { aaPriority = priority
            , aaDuration = duration
            , aaLoopIn   = loopIn
            , aaLoopOut  = loopOut
            , aaLoop     = loop
            , aaEaseIn   = easeIn
            , aaEaseOut  = easeOut
            , aaHandPose = handPose
            , aaJoints   = joints
            }

parseJointsLoop :: ByteString -> Int -> Int -> Float -> [JointAnim] -> Either String [JointAnim]
parseJointsLoop _ _ 0 _ acc = Right (reverse acc)
parseJointsLoop bs off remaining dur acc = do
  if BS.length bs < off + 1
    then Left $ "Truncated at joint " ++ show (length acc)
    else do
      -- Joint name (null-terminated string)
      let (name, nameLen) = getNullStr bs off
          off1 = off + nameLen
      if BS.length bs < off1 + 8
        then Left $ "Truncated at joint header for " ++ name
        else do
          let jointPri = getS32LE bs off1
              numRotKeys = fromIntegral (getS32LE bs (off1 + 4)) :: Int
              off2 = off1 + 8
          -- Rotation keys: U16 time + U16 x + U16 y + U16 z = 8 bytes each
          let rotKeySize = 8
          -- [ANIM-COUNTS]: the counts are signed on the wire and must not be negative.
          if numRotKeys < 0
            then Left $ "Bad rot key count for " ++ name
          else if BS.length bs < off2 + numRotKeys * rotKeySize
            then Left $ "Truncated at rot keys for " ++ name
            else do
              let rotKeys = map (\i ->
                    let ko = off2 + i * rotKeySize
                        t  = dequantTime dur (getU16LE bs ko)
                        rx = dequantRot (getU16LE bs (ko + 2))
                        ry = dequantRot (getU16LE bs (ko + 4))
                        rz = dequantRot (getU16LE bs (ko + 6))
                        w2 = 1.0 - rx*rx - ry*ry - rz*rz
                        rw = if w2 > 0 then sqrt w2 else 0
                    in RotKey t (Quaternion rw (V3 rx ry rz))
                    ) [0 .. numRotKeys - 1]
                  off3 = off2 + numRotKeys * rotKeySize
              -- Position keys
              if BS.length bs < off3 + 4
                then Left $ "Truncated at pos key count for " ++ name
                else do
                  let numPosKeys = fromIntegral (getS32LE bs off3) :: Int
                      off4 = off3 + 4
                      posKeySize = 8
                  if numPosKeys < 0
                    then Left $ "Bad pos key count for " ++ name
                  else if BS.length bs < off4 + numPosKeys * posKeySize
                    then Left $ "Truncated at pos keys for " ++ name
                    else do
                      let posKeys = map (\i ->
                            let ko = off4 + i * posKeySize
                                t  = dequantTime dur (getU16LE bs ko)
                                px = dequantPos (getU16LE bs (ko + 2))
                                py = dequantPos (getU16LE bs (ko + 4))
                                pz = dequantPos (getU16LE bs (ko + 6))
                            in PosKey t (V3 px py pz)
                            ) [0 .. numPosKeys - 1]
                          off5 = off4 + numPosKeys * posKeySize
                          joint = JointAnim name jointPri rotKeys posKeys
                      parseJointsLoop bs off5 (remaining - 1) dur (joint : acc)
