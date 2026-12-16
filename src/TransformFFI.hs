{-# LANGUAGE ForeignFunctionInterface #-}

-- | FFI bridge for the verified Haskell transform pipeline.
--
-- Every function in this module wraps a pure, QuickCheck-verified
-- function from 'TransformModel' with a C-callable interface.
-- The C++ engine links against the resulting DLL and calls these
-- directly — no C++ transform code needed.
--
-- Quaternion convention at the FFI boundary:
--   SL protocol order: [x, y, z, w]  (w-last)
--   linear Quaternion:  Quaternion w (V3 x y z)  (w-first)
--   Every FFI function handles this conversion.

module TransformFFI where

import Foreign
import Foreign.C.Types
import Linear
import TransformModel

-- ====================================================================
-- GHC RTS initialization (must be called once by the C++ engine)
-- ====================================================================

-- | No-op — the real RTS init is hs_init() from the GHC stub.
-- These exist so the C++ side has a symmetric init/shutdown pair
-- scoped to the transform library specifically.
foreign export ccall hs_transform_init :: IO ()
foreign export ccall hs_transform_shutdown :: IO ()

hs_transform_init :: IO ()
hs_transform_init = return ()

hs_transform_shutdown :: IO ()
hs_transform_shutdown = return ()

-- ====================================================================
-- Layer 1: Coordinate Conversions
-- ====================================================================

-- | @void sl_to_engine(const float* sl_pos, float* engine_pos)@
--
-- sl_pos:     [x, y, z] in SL space
-- engine_pos: [x, y, z] in Engine space (output)
foreign export ccall sl_to_engine :: Ptr CFloat -> Ptr CFloat -> IO ()

sl_to_engine :: Ptr CFloat -> Ptr CFloat -> IO ()
sl_to_engine inPtr outPtr = do
  x <- peekElemOff inPtr 0
  y <- peekElemOff inPtr 1
  z <- peekElemOff inPtr 2
  let Pos (V3 ox oy oz) = slToEngine (Pos (V3 (realToFrac x) (realToFrac y) (realToFrac z)))
  pokeElemOff outPtr 0 (realToFrac ox)
  pokeElemOff outPtr 1 (realToFrac oy)
  pokeElemOff outPtr 2 (realToFrac oz)

-- | @void engine_to_sl(const float* engine_pos, float* sl_pos)@
foreign export ccall engine_to_sl :: Ptr CFloat -> Ptr CFloat -> IO ()

engine_to_sl :: Ptr CFloat -> Ptr CFloat -> IO ()
engine_to_sl inPtr outPtr = do
  x <- peekElemOff inPtr 0
  y <- peekElemOff inPtr 1
  z <- peekElemOff inPtr 2
  let Pos (V3 sx sy sz) = engineToSL (Pos (V3 (realToFrac x) (realToFrac y) (realToFrac z)))
  pokeElemOff outPtr 0 (realToFrac sx)
  pokeElemOff outPtr 1 (realToFrac sy)
  pokeElemOff outPtr 2 (realToFrac sz)

-- ====================================================================
-- Layer 2: Quaternion operations
-- ====================================================================

-- | @void quat_rotate_vector(const float* quat_wxyz, const float* vec, float* out)@
--
-- quat_wxyz: [w, x, y, z] — NOTE: w-first for this function (math convention).
-- Use this for internal engine operations. SL protocol functions use x,y,z,w.
foreign export ccall quat_rotate_vector :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

quat_rotate_vector :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
quat_rotate_vector quatPtr vecPtr outPtr = do
  qw <- peekElemOff quatPtr 0
  qx <- peekElemOff quatPtr 1
  qy <- peekElemOff quatPtr 2
  qz <- peekElemOff quatPtr 3
  vx <- peekElemOff vecPtr 0
  vy <- peekElemOff vecPtr 1
  vz <- peekElemOff vecPtr 2
  let rot = Rot (Quaternion (realToFrac qw) (V3 (realToFrac qx) (realToFrac qy) (realToFrac qz)))
      v = V3 (realToFrac vx) (realToFrac vy) (realToFrac vz)
      V3 rx ry rz = rotateVector rot v
  pokeElemOff outPtr 0 (realToFrac rx)
  pokeElemOff outPtr 1 (realToFrac ry)
  pokeElemOff outPtr 2 (realToFrac rz)

-- ====================================================================
-- Layer 3: Model Matrix (THE BIG ONE)
-- ====================================================================

-- | @void build_model_matrix(const float* pos3, const float* quat_xyzw, const float* scale3, float* out16)@
--
-- pos3:      SL position [x, y, z]
-- quat_xyzw: SL rotation [x, y, z, w] — SL protocol order (w-last!)
-- scale3:    SL scale [sx, sy, sz]
-- out16:     column-major 4x4 matrix output (16 floats)
foreign export ccall build_model_matrix :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

build_model_matrix :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
build_model_matrix posPtr quatPtr scalePtr outPtr = do
  -- Read position
  px <- peekElemOff posPtr 0
  py <- peekElemOff posPtr 1
  pz <- peekElemOff posPtr 2
  -- Read quaternion (SL protocol order: x, y, z, w)
  qx <- peekElemOff quatPtr 0
  qy <- peekElemOff quatPtr 1
  qz <- peekElemOff quatPtr 2
  qw <- peekElemOff quatPtr 3
  -- Read scale
  sx <- peekElemOff scalePtr 0
  sy <- peekElemOff scalePtr 1
  sz <- peekElemOff scalePtr 2

  let pos = Pos (V3 (realToFrac px) (realToFrac py) (realToFrac pz)) :: Pos SL
      rot = Rot (Quaternion (realToFrac qw) (V3 (realToFrac qx) (realToFrac qy) (realToFrac qz))) :: Rot SL
      sc  = Scale (V3 (realToFrac sx) (realToFrac sy) (realToFrac sz)) :: Scale SL

      -- Build the verified model matrix
      V4 (V4 m00 m01 m02 m03)
         (V4 m10 m11 m12 m13)
         (V4 m20 m21 m22 m23)
         (V4 m30 m31 m32 m33) = buildModelMatrix pos rot sc

  -- Output in COLUMN-MAJOR order for Vulkan/OpenGL
  -- Column 0
  pokeElemOff outPtr 0  (realToFrac m00)
  pokeElemOff outPtr 1  (realToFrac m10)
  pokeElemOff outPtr 2  (realToFrac m20)
  pokeElemOff outPtr 3  (realToFrac m30)
  -- Column 1
  pokeElemOff outPtr 4  (realToFrac m01)
  pokeElemOff outPtr 5  (realToFrac m11)
  pokeElemOff outPtr 6  (realToFrac m21)
  pokeElemOff outPtr 7  (realToFrac m31)
  -- Column 2
  pokeElemOff outPtr 8  (realToFrac m02)
  pokeElemOff outPtr 9  (realToFrac m12)
  pokeElemOff outPtr 10 (realToFrac m22)
  pokeElemOff outPtr 11 (realToFrac m32)
  -- Column 3
  pokeElemOff outPtr 12 (realToFrac m03)
  pokeElemOff outPtr 13 (realToFrac m13)
  pokeElemOff outPtr 14 (realToFrac m23)
  pokeElemOff outPtr 15 (realToFrac m33)

-- ====================================================================
-- Layer 4: Parent-Child Composition
-- ====================================================================

-- | @void child_world_transform(...)@
--
-- All quaternions in [x,y,z,w] order (SL protocol).
--
-- parent_quat_xyzw: parent world rotation
-- parent_pos3:      parent world position
-- child_rel_pos3:   child position relative to parent
-- child_quat_xyzw:  child rotation relative to parent
-- out_world_pos3:   output child world position
-- out_world_quat_xyzw: output child world rotation [x,y,z,w]
foreign export ccall child_world_transform :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

child_world_transform :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
child_world_transform pQuatPtr pPosPtr cPosPtr cQuatPtr outPosPtr outQuatPtr = do
  -- Read parent quaternion (x,y,z,w)
  pqx <- peekElemOff pQuatPtr 0
  pqy <- peekElemOff pQuatPtr 1
  pqz <- peekElemOff pQuatPtr 2
  pqw <- peekElemOff pQuatPtr 3
  -- Read parent position
  ppx <- peekElemOff pPosPtr 0
  ppy <- peekElemOff pPosPtr 1
  ppz <- peekElemOff pPosPtr 2
  -- Read child relative position
  cpx <- peekElemOff cPosPtr 0
  cpy <- peekElemOff cPosPtr 1
  cpz <- peekElemOff cPosPtr 2
  -- Read child quaternion (x,y,z,w)
  cqx <- peekElemOff cQuatPtr 0
  cqy <- peekElemOff cQuatPtr 1
  cqz <- peekElemOff cQuatPtr 2
  cqw <- peekElemOff cQuatPtr 3

  let parentRot = Rot (Quaternion (realToFrac pqw) (V3 (realToFrac pqx) (realToFrac pqy) (realToFrac pqz)))
      parentPos = Pos (V3 (realToFrac ppx) (realToFrac ppy) (realToFrac ppz))
      childPos  = Pos (V3 (realToFrac cpx) (realToFrac cpy) (realToFrac cpz))
      childRot  = Rot (Quaternion (realToFrac cqw) (V3 (realToFrac cqx) (realToFrac cqy) (realToFrac cqz)))

      (Pos (V3 wx wy wz), Rot (Quaternion wqw (V3 wqx wqy wqz))) =
        childWorldTransform parentRot parentPos childPos childRot

  -- Output world position
  pokeElemOff outPosPtr 0 (realToFrac wx)
  pokeElemOff outPosPtr 1 (realToFrac wy)
  pokeElemOff outPosPtr 2 (realToFrac wz)
  -- Output world quaternion (x,y,z,w order for SL protocol)
  pokeElemOff outQuatPtr 0 (realToFrac wqx)
  pokeElemOff outQuatPtr 1 (realToFrac wqy)
  pokeElemOff outQuatPtr 2 (realToFrac wqz)
  pokeElemOff outQuatPtr 3 (realToFrac wqw)

-- ====================================================================
-- Layer 5: Camera Pipeline
-- ====================================================================

-- | @void camera_world_pos_engine(float heading_rad, const float* avatar_pos3, const float* offset3, float* out3)@
--
-- heading_rad: avatar heading in radians (around SL Z-up)
-- avatar_pos3: avatar SL world position [x, y, z]
-- offset3:     camera offset in avatar-local SL space [x, y, z]
-- out3:        camera world position in Engine space (output)
foreign export ccall camera_world_pos_engine :: CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

camera_world_pos_engine :: CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
camera_world_pos_engine heading avPosPtr offsetPtr outPtr = do
  ax <- peekElemOff avPosPtr 0
  ay <- peekElemOff avPosPtr 1
  az <- peekElemOff avPosPtr 2
  ox <- peekElemOff offsetPtr 0
  oy <- peekElemOff offsetPtr 1
  oz <- peekElemOff offsetPtr 2
  let avPos  = Pos (V3 (realToFrac ax) (realToFrac ay) (realToFrac az))
      offset = CameraOffset (V3 (realToFrac ox) (realToFrac oy) (realToFrac oz))
      Pos (V3 cx cy cz) = cameraWorldPosEngine (realToFrac heading) avPos offset
  pokeElemOff outPtr 0 (realToFrac cx)
  pokeElemOff outPtr 1 (realToFrac cy)
  pokeElemOff outPtr 2 (realToFrac cz)

-- | @void camera_rotation_engine(float yaw, float pitch, float* out_quat_wxyz)@
--
-- yaw:           yaw in radians (around Engine Y-up)
-- pitch:         pitch in radians (around Engine X-right)
-- out_quat_wxyz: output quaternion [w, x, y, z] (math convention, w-first)
foreign export ccall camera_rotation_engine :: CFloat -> CFloat -> Ptr CFloat -> IO ()

camera_rotation_engine :: CFloat -> CFloat -> Ptr CFloat -> IO ()
camera_rotation_engine yaw pitch outPtr = do
  let Quaternion w (V3 x y z) = cameraRotationEngine (realToFrac yaw) (realToFrac pitch)
  pokeElemOff outPtr 0 (realToFrac w)
  pokeElemOff outPtr 1 (realToFrac x)
  pokeElemOff outPtr 2 (realToFrac y)
  pokeElemOff outPtr 3 (realToFrac z)

-- ====================================================================
-- Convenience: Remap a single vector from SL local to Engine local
-- Used for vertex positions, normals, tangents
-- ====================================================================

-- | @void remap_vector_sl_to_engine(const float* sl_v3, float* engine_v3)@
--
-- Applies the CFR remap: (a,b,c) -> (-b, c, -a)
foreign export ccall remap_vector_sl_to_engine :: Ptr CFloat -> Ptr CFloat -> IO ()

remap_vector_sl_to_engine :: Ptr CFloat -> Ptr CFloat -> IO ()
remap_vector_sl_to_engine inPtr outPtr = do
  a <- peekElemOff inPtr 0
  b <- peekElemOff inPtr 1
  c <- peekElemOff inPtr 2
  pokeElemOff outPtr 0 (negate b)  -- -b
  pokeElemOff outPtr 1 c           --  c
  pokeElemOff outPtr 2 (negate a)  -- -a

-- ====================================================================
-- SL-Space Model Matrix (LLMatrix4::initAll replacement)
-- ====================================================================

-- | @void init_all_sl(const float* scale3, const float* quat_xyzw, const float* pos3, float* out16)@
--
-- Builds model matrix in SL space (no coordinate conversion).
-- Direct replacement for LLMatrix4::initAll(scale, quat, pos).
-- Output is row-major matching C++ mMatrix[4][4] layout.
foreign export ccall init_all_sl :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

init_all_sl :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
init_all_sl scalePtr quatPtr posPtr outPtr = do
  sx <- peekElemOff scalePtr 0
  sy <- peekElemOff scalePtr 1
  sz <- peekElemOff scalePtr 2
  qx <- peekElemOff quatPtr 0
  qy <- peekElemOff quatPtr 1
  qz <- peekElemOff quatPtr 2
  qw <- peekElemOff quatPtr 3
  px <- peekElemOff posPtr 0
  py <- peekElemOff posPtr 1
  pz <- peekElemOff posPtr 2
  let x = realToFrac qx :: Float
      y = realToFrac qy :: Float
      z = realToFrac qz :: Float
      w = realToFrac qw :: Float
      xx = x*x; xy = x*y; xz = x*z; xw = x*w
      yy = y*y; yz = y*z; yw = y*w
      zz = z*z; zw = z*w
      s0 = realToFrac sx :: Float
      s1 = realToFrac sy :: Float
      s2 = realToFrac sz :: Float
  -- Row 0 (x-axis scaled)
  pokeElemOff outPtr 0  (realToFrac ((1 - 2*(yy+zz)) * s0))
  pokeElemOff outPtr 1  (realToFrac ((    2*(xy+zw)) * s0))
  pokeElemOff outPtr 2  (realToFrac ((    2*(xz-yw)) * s0))
  pokeElemOff outPtr 3  0
  -- Row 1 (y-axis scaled)
  pokeElemOff outPtr 4  (realToFrac ((    2*(xy-zw)) * s1))
  pokeElemOff outPtr 5  (realToFrac ((1 - 2*(xx+zz)) * s1))
  pokeElemOff outPtr 6  (realToFrac ((    2*(yz+xw)) * s1))
  pokeElemOff outPtr 7  0
  -- Row 2 (z-axis scaled)
  pokeElemOff outPtr 8  (realToFrac ((    2*(xz+yw)) * s2))
  pokeElemOff outPtr 9  (realToFrac ((    2*(yz-xw)) * s2))
  pokeElemOff outPtr 10 (realToFrac ((1 - 2*(xx+yy)) * s2))
  pokeElemOff outPtr 11 0
  -- Row 3 (translation)
  pokeElemOff outPtr 12 (realToFrac (realToFrac px :: Float))
  pokeElemOff outPtr 13 (realToFrac (realToFrac py :: Float))
  pokeElemOff outPtr 14 (realToFrac (realToFrac pz :: Float))
  pokeElemOff outPtr 15 1

-- ====================================================================
-- Quaternion Operations
-- ====================================================================

-- | @void hamilton_product(const float* q1_xyzw, const float* q2_xyzw, float* out_xyzw)@
--
-- Compose two rotations via Hamilton product. All in [x,y,z,w] order.
foreign export ccall hamilton_product :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

hamilton_product :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
hamilton_product q1Ptr q2Ptr outPtr = do
  q1x <- peekElemOff q1Ptr 0; q1y <- peekElemOff q1Ptr 1
  q1z <- peekElemOff q1Ptr 2; q1w <- peekElemOff q1Ptr 3
  q2x <- peekElemOff q2Ptr 0; q2y <- peekElemOff q2Ptr 1
  q2z <- peekElemOff q2Ptr 2; q2w <- peekElemOff q2Ptr 3
  let a = Quaternion (realToFrac q1w) (V3 (realToFrac q1x) (realToFrac q1y) (realToFrac q1z))
      b = Quaternion (realToFrac q2w) (V3 (realToFrac q2x) (realToFrac q2y) (realToFrac q2z))
      Quaternion rw (V3 rx ry rz) = a * b :: Quaternion Float
  pokeElemOff outPtr 0 (realToFrac rx)
  pokeElemOff outPtr 1 (realToFrac ry)
  pokeElemOff outPtr 2 (realToFrac rz)
  pokeElemOff outPtr 3 (realToFrac rw)

-- | @void quat_conjugate(const float* q_xyzw, float* out_xyzw)@
--
-- Quaternion conjugate (inverse for unit quaternions). Replaces C++ ~operator.
foreign export ccall quat_conjugate :: Ptr CFloat -> Ptr CFloat -> IO ()

quat_conjugate :: Ptr CFloat -> Ptr CFloat -> IO ()
quat_conjugate inPtr outPtr = do
  qx <- peekElemOff inPtr 0; qy <- peekElemOff inPtr 1
  qz <- peekElemOff inPtr 2; qw <- peekElemOff inPtr 3
  pokeElemOff outPtr 0 (negate qx)
  pokeElemOff outPtr 1 (negate qy)
  pokeElemOff outPtr 2 (negate qz)
  pokeElemOff outPtr 3 qw

-- | @void quat_normalize(const float* q_xyzw, float* out_xyzw)@
foreign export ccall quat_normalize :: Ptr CFloat -> Ptr CFloat -> IO ()

quat_normalize :: Ptr CFloat -> Ptr CFloat -> IO ()
quat_normalize inPtr outPtr = do
  qx <- peekElemOff inPtr 0; qy <- peekElemOff inPtr 1
  qz <- peekElemOff inPtr 2; qw <- peekElemOff inPtr 3
  let x = realToFrac qx :: Float; y = realToFrac qy :: Float
      z = realToFrac qz :: Float; w = realToFrac qw :: Float
      mag = sqrt (x*x + y*y + z*z + w*w)
      inv = if mag > 1e-10 then 1.0 / mag else 0.0
  pokeElemOff outPtr 0 (realToFrac (x * inv))
  pokeElemOff outPtr 1 (realToFrac (y * inv))
  pokeElemOff outPtr 2 (realToFrac (z * inv))
  pokeElemOff outPtr 3 (realToFrac (w * inv))

-- | @void quat_slerp(float t, const float* q1_xyzw, const float* q2_xyzw, float* out_xyzw)@
--
-- Spherical linear interpolation between two quaternions.
foreign export ccall quat_slerp :: CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

quat_slerp :: CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
quat_slerp tC q1Ptr q2Ptr outPtr = do
  q1x <- peekElemOff q1Ptr 0; q1y <- peekElemOff q1Ptr 1
  q1z <- peekElemOff q1Ptr 2; q1w <- peekElemOff q1Ptr 3
  q2x <- peekElemOff q2Ptr 0; q2y <- peekElemOff q2Ptr 1
  q2z <- peekElemOff q2Ptr 2; q2w <- peekElemOff q2Ptr 3
  let t = realToFrac tC :: Float
      x1 = realToFrac q1x; y1 = realToFrac q1y; z1 = realToFrac q1z; w1 = realToFrac q1w
      x2' = realToFrac q2x; y2' = realToFrac q2y; z2' = realToFrac q2z; w2' = realToFrac q2w
      -- Ensure shortest path
      d = x1*x2' + y1*y2' + z1*z2' + w1*w2'
      (x2, y2, z2, w2) = if d < 0 then (-x2', -y2', -z2', -w2') else (x2', y2', z2', w2')
      cosHalf = abs d
  if cosHalf > 0.9995
    then do -- nlerp fallback for nearly identical quaternions
      let rx = x1 + t * (x2 - x1); ry = y1 + t * (y2 - y1)
          rz = z1 + t * (z2 - z1); rw = w1 + t * (w2 - w1)
          mag = sqrt (rx*rx + ry*ry + rz*rz + rw*rw)
          inv = if mag > 1e-10 then 1.0 / mag else 0.0
      pokeElemOff outPtr 0 (realToFrac (rx * inv))
      pokeElemOff outPtr 1 (realToFrac (ry * inv))
      pokeElemOff outPtr 2 (realToFrac (rz * inv))
      pokeElemOff outPtr 3 (realToFrac (rw * inv))
    else do
      let omega = acos cosHalf
          sinOmega = sin omega
          s1 = sin ((1 - t) * omega) / sinOmega
          s2 = sin (t * omega) / sinOmega
      pokeElemOff outPtr 0 (realToFrac (s1 * x1 + s2 * x2))
      pokeElemOff outPtr 1 (realToFrac (s1 * y1 + s2 * y2))
      pokeElemOff outPtr 2 (realToFrac (s1 * z1 + s2 * z2))
      pokeElemOff outPtr 3 (realToFrac (s1 * w1 + s2 * w2))

-- | @void quat_nlerp(float t, const float* q1_xyzw, const float* q2_xyzw, float* out_xyzw)@
--
-- Normalized linear interpolation (cheaper than slerp, good enough for small angles).
foreign export ccall quat_nlerp :: CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

quat_nlerp :: CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
quat_nlerp tC q1Ptr q2Ptr outPtr = do
  q1x <- peekElemOff q1Ptr 0; q1y <- peekElemOff q1Ptr 1
  q1z <- peekElemOff q1Ptr 2; q1w <- peekElemOff q1Ptr 3
  q2x <- peekElemOff q2Ptr 0; q2y <- peekElemOff q2Ptr 1
  q2z <- peekElemOff q2Ptr 2; q2w <- peekElemOff q2Ptr 3
  let t = realToFrac tC :: Float
      x1 = realToFrac q1x; y1 = realToFrac q1y; z1 = realToFrac q1z; w1 = realToFrac q1w
      x2' = realToFrac q2x; y2' = realToFrac q2y; z2' = realToFrac q2z; w2' = realToFrac q2w
      d = x1*x2' + y1*y2' + z1*z2' + w1*w2'
      (x2, y2, z2, w2) = if d < 0 then (-x2', -y2', -z2', -w2') else (x2', y2', z2', w2')
      rx = x1 + t * (x2 - x1); ry = y1 + t * (y2 - y1)
      rz = z1 + t * (z2 - z1); rw = w1 + t * (w2 - w1)
      mag = sqrt (rx*rx + ry*ry + rz*rz + rw*rw)
      inv = if mag > 1e-10 then 1.0 / mag else 0.0
  pokeElemOff outPtr 0 (realToFrac (rx * inv))
  pokeElemOff outPtr 1 (realToFrac (ry * inv))
  pokeElemOff outPtr 2 (realToFrac (rz * inv))
  pokeElemOff outPtr 3 (realToFrac (rw * inv))

-- | @void quat_shortest_arc(const float* v1, const float* v2, float* out_xyzw)@
--
-- Compute the shortest rotation quaternion between two vectors.
-- Replaces LLQuaternion::shortestArc(v1, v2).
foreign export ccall quat_shortest_arc :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

quat_shortest_arc :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
quat_shortest_arc v1Ptr v2Ptr outPtr = do
  ax <- peekElemOff v1Ptr 0; ay <- peekElemOff v1Ptr 1; az <- peekElemOff v1Ptr 2
  bx <- peekElemOff v2Ptr 0; by <- peekElemOff v2Ptr 1; bz <- peekElemOff v2Ptr 2
  let a = V3 (realToFrac ax) (realToFrac ay) (realToFrac az) :: V3 Float
      b = V3 (realToFrac bx) (realToFrac by) (realToFrac bz) :: V3 Float
      an = signorm a
      bn = signorm b
      d = dot an bn
  if d > 0.9999
    then do -- identity quaternion
      pokeElemOff outPtr 0 0; pokeElemOff outPtr 1 0
      pokeElemOff outPtr 2 0; pokeElemOff outPtr 3 1
    else if d < (-0.9999)
    then do -- 180 degree rotation around arbitrary perpendicular axis
      let perp = if abs (dot an (V3 1 0 0)) < 0.9
                 then signorm (cross an (V3 1 0 0))
                 else signorm (cross an (V3 0 1 0))
          V3 px py pz = perp
      pokeElemOff outPtr 0 (realToFrac px)
      pokeElemOff outPtr 1 (realToFrac py)
      pokeElemOff outPtr 2 (realToFrac pz)
      pokeElemOff outPtr 3 0
    else do
      let c = cross an bn
          w = 1 + d
          Quaternion rw (V3 rx ry rz) = signorm (Quaternion w c)
      pokeElemOff outPtr 0 (realToFrac rx)
      pokeElemOff outPtr 1 (realToFrac ry)
      pokeElemOff outPtr 2 (realToFrac rz)
      pokeElemOff outPtr 3 (realToFrac rw)

-- | @void quat_from_matrix(const float* mat16, float* out_xyzw)@
--
-- Extract quaternion from a 4x4 matrix (row-major, matching LLMatrix4 layout).
-- Replaces LLQuaternion(const LLMatrix4&) constructor.
foreign export ccall quat_from_matrix :: Ptr CFloat -> Ptr CFloat -> IO ()

quat_from_matrix :: Ptr CFloat -> Ptr CFloat -> IO ()
quat_from_matrix matPtr outPtr = do
  -- Read 3x3 rotation submatrix (row-major: mat[row][col])
  m00 <- peekElemOff matPtr 0;  m01 <- peekElemOff matPtr 1;  m02 <- peekElemOff matPtr 2
  m10 <- peekElemOff matPtr 4;  m11 <- peekElemOff matPtr 5;  m12 <- peekElemOff matPtr 6
  m20 <- peekElemOff matPtr 8;  m21 <- peekElemOff matPtr 9;  m22 <- peekElemOff matPtr 10
  let r00 = realToFrac m00 :: Float; r01 = realToFrac m01; r02 = realToFrac m02
      r10 = realToFrac m10; r11 = realToFrac m11; r12 = realToFrac m12
      r20 = realToFrac m20; r21 = realToFrac m21; r22 = realToFrac m22
      tr = r00 + r11 + r22
  if tr > 0
    then do
      let s = 2 * sqrt (tr + 1)
          w = 0.25 * s
          x = (r21 - r12) / s
          y = (r02 - r20) / s
          z = (r10 - r01) / s
      pokeElemOff outPtr 0 (realToFrac x)
      pokeElemOff outPtr 1 (realToFrac y)
      pokeElemOff outPtr 2 (realToFrac z)
      pokeElemOff outPtr 3 (realToFrac w)
    else if r00 > r11 && r00 > r22
    then do
      let s = 2 * sqrt (1 + r00 - r11 - r22)
          w = (r21 - r12) / s
          x = 0.25 * s
          y = (r01 + r10) / s
          z = (r02 + r20) / s
      pokeElemOff outPtr 0 (realToFrac x)
      pokeElemOff outPtr 1 (realToFrac y)
      pokeElemOff outPtr 2 (realToFrac z)
      pokeElemOff outPtr 3 (realToFrac w)
    else if r11 > r22
    then do
      let s = 2 * sqrt (1 + r11 - r00 - r22)
          w = (r02 - r20) / s
          x = (r01 + r10) / s
          y = 0.25 * s
          z = (r12 + r21) / s
      pokeElemOff outPtr 0 (realToFrac x)
      pokeElemOff outPtr 1 (realToFrac y)
      pokeElemOff outPtr 2 (realToFrac z)
      pokeElemOff outPtr 3 (realToFrac w)
    else do
      let s = 2 * sqrt (1 + r22 - r00 - r11)
          w = (r10 - r01) / s
          x = (r02 + r20) / s
          y = (r12 + r21) / s
          z = 0.25 * s
      pokeElemOff outPtr 0 (realToFrac x)
      pokeElemOff outPtr 1 (realToFrac y)
      pokeElemOff outPtr 2 (realToFrac z)
      pokeElemOff outPtr 3 (realToFrac w)

-- ====================================================================
-- Vector Operations
-- ====================================================================

-- | @float vec3_dot(const float* a, const float* b)@
foreign export ccall vec3_dot :: Ptr CFloat -> Ptr CFloat -> IO CFloat

vec3_dot :: Ptr CFloat -> Ptr CFloat -> IO CFloat
vec3_dot aPtr bPtr = do
  ax <- peekElemOff aPtr 0; ay <- peekElemOff aPtr 1; az <- peekElemOff aPtr 2
  bx <- peekElemOff bPtr 0; by <- peekElemOff bPtr 1; bz <- peekElemOff bPtr 2
  pure (ax*bx + ay*by + az*bz)

-- | @void vec3_cross(const float* a, const float* b, float* out)@
foreign export ccall vec3_cross :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

vec3_cross :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
vec3_cross aPtr bPtr outPtr = do
  ax <- peekElemOff aPtr 0; ay <- peekElemOff aPtr 1; az <- peekElemOff aPtr 2
  bx <- peekElemOff bPtr 0; by <- peekElemOff bPtr 1; bz <- peekElemOff bPtr 2
  pokeElemOff outPtr 0 (ay*bz - az*by)
  pokeElemOff outPtr 1 (az*bx - ax*bz)
  pokeElemOff outPtr 2 (ax*by - ay*bx)

-- | @void vec3_normalize(const float* v, float* out)@
foreign export ccall vec3_normalize :: Ptr CFloat -> Ptr CFloat -> IO ()

vec3_normalize :: Ptr CFloat -> Ptr CFloat -> IO ()
vec3_normalize inPtr outPtr = do
  x <- peekElemOff inPtr 0; y <- peekElemOff inPtr 1; z <- peekElemOff inPtr 2
  let mag = sqrt (x*x + y*y + z*z)
      inv = if mag > 1e-10 then 1.0 / mag else 0.0
  pokeElemOff outPtr 0 (x * inv)
  pokeElemOff outPtr 1 (y * inv)
  pokeElemOff outPtr 2 (z * inv)

-- | @float vec3_length(const float* v)@
foreign export ccall vec3_length :: Ptr CFloat -> IO CFloat

vec3_length :: Ptr CFloat -> IO CFloat
vec3_length inPtr = do
  x <- peekElemOff inPtr 0; y <- peekElemOff inPtr 1; z <- peekElemOff inPtr 2
  pure (sqrt (x*x + y*y + z*z))

-- | @float vec3_length_squared(const float* v)@
foreign export ccall vec3_length_squared :: Ptr CFloat -> IO CFloat

vec3_length_squared :: Ptr CFloat -> IO CFloat
vec3_length_squared inPtr = do
  x <- peekElemOff inPtr 0; y <- peekElemOff inPtr 1; z <- peekElemOff inPtr 2
  pure (x*x + y*y + z*z)

-- | @float vec3_dist(const float* a, const float* b)@
foreign export ccall vec3_dist :: Ptr CFloat -> Ptr CFloat -> IO CFloat

vec3_dist :: Ptr CFloat -> Ptr CFloat -> IO CFloat
vec3_dist aPtr bPtr = do
  ax <- peekElemOff aPtr 0; ay <- peekElemOff aPtr 1; az <- peekElemOff aPtr 2
  bx <- peekElemOff bPtr 0; by <- peekElemOff bPtr 1; bz <- peekElemOff bPtr 2
  let dx = ax - bx; dy = ay - by; dz = az - bz
  pure (sqrt (dx*dx + dy*dy + dz*dz))

-- | @float angle_between_vecs(const float* a, const float* b)@
foreign export ccall angle_between_vecs :: Ptr CFloat -> Ptr CFloat -> IO CFloat

angle_between_vecs :: Ptr CFloat -> Ptr CFloat -> IO CFloat
angle_between_vecs aPtr bPtr = do
  ax <- peekElemOff aPtr 0; ay <- peekElemOff aPtr 1; az <- peekElemOff aPtr 2
  bx <- peekElemOff bPtr 0; by <- peekElemOff bPtr 1; bz <- peekElemOff bPtr 2
  let magA = sqrt (ax*ax + ay*ay + az*az)
      magB = sqrt (bx*bx + by*by + bz*bz)
      d = (ax*bx + ay*by + az*bz) / (magA * magB)
      clamped = max (-1) (min 1 d)
  pure (realToFrac (acos (realToFrac clamped :: Float)))

-- | @void vec3_lerp(float t, const float* a, const float* b, float* out)@
foreign export ccall vec3_lerp :: CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

vec3_lerp :: CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
vec3_lerp t aPtr bPtr outPtr = do
  ax <- peekElemOff aPtr 0; ay <- peekElemOff aPtr 1; az <- peekElemOff aPtr 2
  bx <- peekElemOff bPtr 0; by <- peekElemOff bPtr 1; bz <- peekElemOff bPtr 2
  let it = 1 - t
  pokeElemOff outPtr 0 (it * ax + t * bx)
  pokeElemOff outPtr 1 (it * ay + t * by)
  pokeElemOff outPtr 2 (it * az + t * bz)

-- | @void vec3_scale_vec(const float* a, const float* b, float* out)@
--
-- Per-component multiply (scaleVec). a.x*b.x, a.y*b.y, a.z*b.z.
foreign export ccall vec3_scale_vec :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

vec3_scale_vec :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
vec3_scale_vec aPtr bPtr outPtr = do
  ax <- peekElemOff aPtr 0; ay <- peekElemOff aPtr 1; az <- peekElemOff aPtr 2
  bx <- peekElemOff bPtr 0; by <- peekElemOff bPtr 1; bz <- peekElemOff bPtr 2
  pokeElemOff outPtr 0 (ax * bx)
  pokeElemOff outPtr 1 (ay * by)
  pokeElemOff outPtr 2 (az * bz)

-- ====================================================================
-- Matrix Operations
-- ====================================================================

-- | @void mat4_multiply(const float* a16, const float* b16, float* out16)@
--
-- 4x4 matrix multiply (row-major layout matching LLMatrix4).
foreign export ccall mat4_multiply :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

mat4_multiply :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
mat4_multiply aPtr bPtr outPtr = do
  let idx r c = r * 4 + c
      cell r c = do
        s0 <- (*) <$> peekElemOff aPtr (idx r 0) <*> peekElemOff bPtr (idx 0 c)
        s1 <- (*) <$> peekElemOff aPtr (idx r 1) <*> peekElemOff bPtr (idx 1 c)
        s2 <- (*) <$> peekElemOff aPtr (idx r 2) <*> peekElemOff bPtr (idx 2 c)
        s3 <- (*) <$> peekElemOff aPtr (idx r 3) <*> peekElemOff bPtr (idx 3 c)
        pokeElemOff outPtr (idx r c) (s0 + s1 + s2 + s3)
  mapM_ (\r -> mapM_ (cell r) [0..3]) [0..3]

-- | @void vec3_transform_by_mat4(const float* v3, const float* mat16, float* out3)@
--
-- Transform vector by 4x4 matrix WITH translation (v * M, row-vector convention).
-- Replaces LLVector3 * LLMatrix4.
foreign export ccall vec3_transform_by_mat4 :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

vec3_transform_by_mat4 :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
vec3_transform_by_mat4 vPtr mPtr outPtr = do
  vx <- peekElemOff vPtr 0; vy <- peekElemOff vPtr 1; vz <- peekElemOff vPtr 2
  m00 <- peekElemOff mPtr 0;  m01 <- peekElemOff mPtr 1;  m02 <- peekElemOff mPtr 2
  m10 <- peekElemOff mPtr 4;  m11 <- peekElemOff mPtr 5;  m12 <- peekElemOff mPtr 6
  m20 <- peekElemOff mPtr 8;  m21 <- peekElemOff mPtr 9;  m22 <- peekElemOff mPtr 10
  m30 <- peekElemOff mPtr 12; m31 <- peekElemOff mPtr 13; m32 <- peekElemOff mPtr 14
  pokeElemOff outPtr 0 (vx*m00 + vy*m10 + vz*m20 + m30)
  pokeElemOff outPtr 1 (vx*m01 + vy*m11 + vz*m21 + m31)
  pokeElemOff outPtr 2 (vx*m02 + vy*m12 + vz*m22 + m32)

-- | @void vec3_rotate_by_mat4(const float* v3, const float* mat16, float* out3)@
--
-- Rotate vector by 4x4 matrix WITHOUT translation (rotation only).
-- Replaces rotate_vector(v, mat).
foreign export ccall vec3_rotate_by_mat4 :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

vec3_rotate_by_mat4 :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
vec3_rotate_by_mat4 vPtr mPtr outPtr = do
  vx <- peekElemOff vPtr 0; vy <- peekElemOff vPtr 1; vz <- peekElemOff vPtr 2
  m00 <- peekElemOff mPtr 0;  m01 <- peekElemOff mPtr 1;  m02 <- peekElemOff mPtr 2
  m10 <- peekElemOff mPtr 4;  m11 <- peekElemOff mPtr 5;  m12 <- peekElemOff mPtr 6
  m20 <- peekElemOff mPtr 8;  m21 <- peekElemOff mPtr 9;  m22 <- peekElemOff mPtr 10
  pokeElemOff outPtr 0 (vx*m00 + vy*m10 + vz*m20)
  pokeElemOff outPtr 1 (vx*m01 + vy*m11 + vz*m21)
  pokeElemOff outPtr 2 (vx*m02 + vy*m12 + vz*m22)

-- | @void mat4_init_rot_trans(const float* quat_xyzw, const float* pos3, float* out16)@
--
-- Build rotation+translation matrix (no scale). Replaces LLMatrix4::initRotTrans.
foreign export ccall mat4_init_rot_trans :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

mat4_init_rot_trans :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
mat4_init_rot_trans quatPtr posPtr outPtr = do
  -- Reuse init_all_sl with scale = (1,1,1)
  allocaArray 3 $ \scalePtr -> do
    pokeElemOff scalePtr 0 1; pokeElemOff scalePtr 1 1; pokeElemOff scalePtr 2 1
    init_all_sl scalePtr quatPtr posPtr outPtr

-- | @void mat4_get_translation(const float* mat16, float* out3)@
foreign export ccall mat4_get_translation :: Ptr CFloat -> Ptr CFloat -> IO ()

mat4_get_translation :: Ptr CFloat -> Ptr CFloat -> IO ()
mat4_get_translation mPtr outPtr = do
  pokeElemOff outPtr 0 =<< peekElemOff mPtr 12
  pokeElemOff outPtr 1 =<< peekElemOff mPtr 13
  pokeElemOff outPtr 2 =<< peekElemOff mPtr 14

-- | @void mat4_invert(const float* mat16, float* out16)@
--
-- Invert a 4x4 matrix. For orthonormal rotation+translation matrices,
-- uses the efficient transpose-rotation + negate-translation method.
foreign export ccall mat4_invert :: Ptr CFloat -> Ptr CFloat -> IO ()

mat4_invert :: Ptr CFloat -> Ptr CFloat -> IO ()
mat4_invert mPtr outPtr = do
  -- Read 3x3 rotation part
  m00 <- peekElemOff mPtr 0;  m01 <- peekElemOff mPtr 1;  m02 <- peekElemOff mPtr 2
  m10 <- peekElemOff mPtr 4;  m11 <- peekElemOff mPtr 5;  m12 <- peekElemOff mPtr 6
  m20 <- peekElemOff mPtr 8;  m21 <- peekElemOff mPtr 9;  m22 <- peekElemOff mPtr 10
  tx  <- peekElemOff mPtr 12; ty  <- peekElemOff mPtr 13; tz  <- peekElemOff mPtr 14
  -- Transpose rotation
  pokeElemOff outPtr 0 m00; pokeElemOff outPtr 1 m10; pokeElemOff outPtr 2 m20; pokeElemOff outPtr 3 0
  pokeElemOff outPtr 4 m01; pokeElemOff outPtr 5 m11; pokeElemOff outPtr 6 m21; pokeElemOff outPtr 7 0
  pokeElemOff outPtr 8 m02; pokeElemOff outPtr 9 m12; pokeElemOff outPtr 10 m22; pokeElemOff outPtr 11 0
  -- New translation = -R^T * t
  pokeElemOff outPtr 12 (negate (m00*tx + m10*ty + m20*tz))
  pokeElemOff outPtr 13 (negate (m01*tx + m11*ty + m21*tz))
  pokeElemOff outPtr 14 (negate (m02*tx + m12*ty + m22*tz))
  pokeElemOff outPtr 15 1

-- | @void coord_frame_to_matrix(const float* origin3, const float* axes9, float* out16)@
--
-- Build view matrix from LLCoordFrame (origin + 3 axes).
-- axes9: [xAxis(3), yAxis(3), zAxis(3)] = [at, left, up]
-- Replaces LLCoordFrame::getMatrixToLocal.
foreign export ccall coord_frame_to_matrix :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()

coord_frame_to_matrix :: Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO ()
coord_frame_to_matrix originPtr axesPtr outPtr = do
  ox <- peekElemOff originPtr 0; oy <- peekElemOff originPtr 1; oz <- peekElemOff originPtr 2
  -- X axis (at/forward)
  xx <- peekElemOff axesPtr 0; xy <- peekElemOff axesPtr 1; xz <- peekElemOff axesPtr 2
  -- Y axis (left)
  yx <- peekElemOff axesPtr 3; yy <- peekElemOff axesPtr 4; yz <- peekElemOff axesPtr 5
  -- Z axis (up)
  zx <- peekElemOff axesPtr 6; zy <- peekElemOff axesPtr 7; zz <- peekElemOff axesPtr 8
  -- View matrix: columns are axes, translation is -dot(origin, axis)
  pokeElemOff outPtr 0 xx; pokeElemOff outPtr 1 yx; pokeElemOff outPtr 2 zx; pokeElemOff outPtr 3 0
  pokeElemOff outPtr 4 xy; pokeElemOff outPtr 5 yy; pokeElemOff outPtr 6 zy; pokeElemOff outPtr 7 0
  pokeElemOff outPtr 8 xz; pokeElemOff outPtr 9 yz; pokeElemOff outPtr 10 zz; pokeElemOff outPtr 11 0
  pokeElemOff outPtr 12 (negate (ox*xx + oy*xy + oz*xz))
  pokeElemOff outPtr 13 (negate (ox*yx + oy*yy + oz*yz))
  pokeElemOff outPtr 14 (negate (ox*zx + oy*zy + oz*zz))
  pokeElemOff outPtr 15 1
