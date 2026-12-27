{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Camera math, input state, and coordinate conversion utilities.
module Viewer.Camera
  ( -- * Vec3 math
    Vec3
  , vSub, vAdd, vScale, vDot, vCross, vNormalize
    -- * Matrix construction
  , mat4LookAt, mat4Perspective, setProjLensShiftX, setProjLensShift, LensShift(..), noLensShift, mat4Identity, mat4Mul, radians
    -- * M44 conversion
  , m44ToColumnMajor, columnMajorToM44, diagOfM44, showM44Short
  , worldToScreen
  , worldToScreenNDC
  , ndcDepthOfViewDepth
  , nameTagOccludeEpsM
  , nameTagVisibleVsHiZ
    -- * Coordinate conversion
  , slToEnginePos, engineToSLPos
    -- * Input / Camera state
  , InputState(..), defaultInput
  , CameraState(..), defaultThirdPersonPitch, cameraFramingLine, orbitWallCam
  , updateCamera, inputToControlFlags, computeCameraParams
  , JumpTap(..), jumpTapStart, jumpTapHold, jumpTapStep
  , orbitIdealCam, applyCollisionSlide
    -- * Orbit follow (alt-click focus tracks its target)
  , QuatSL, OrbitFollow(..), quatRotateSL, orbitFollowOffset, orbitFollowPointSL
    -- * Self-motion prediction
  , selfServerVelEps, selfPredStaleCap, selfCorrSnapThresh2, selfCorrTau
  , selfMeasVelMinDt, selfMeasVelMaxDt, selfMeasVelBlend
  , selfPredVelocity, applyServerCorrection, decayCorrection
  , selfMeasuredVel, blendMeasuredVel
  , SelfPredSource(..)
    -- * Self-motion control arm (input-driven integration between echoes)
  , selfCtlStartGrace, selfCtlGraceDist, selfCtlGraceFor, selfCtlMeasFloor
  , selfCtlHardCap, selfCtlWalkSeed, selfCtlRunSeed
  , selfCtlMovementBits, selfCtlHorizDir, selfCtlModeKey, selfCtlSeedSpeed
  , selfCtlSpeed, selfCtlVertical, selfCtlVelocity, selfPredVelocityCtl
  ) where

import Data.Bits ((.|.), (.&.))
import Data.Int (Int32)
import Data.Word (Word8, Word32)
import Linear (V4(..), M44, (!*!))
import Numeric (showFFloat)
import LLCommon.UUID (LLUUID)
import Renderer.Types (CameraParams(..), defaultVfov)
import Viewer.UdpCircuit (agentControlAtPos, agentControlAtNeg,
  agentControlLeftPos, agentControlLeftNeg,
  agentControlUpPos, agentControlUpNeg,
  agentControlYawPos, agentControlYawNeg,
  agentControlFly, agentControlFastAt, agentControlFastLeft)

-- ================================================================
-- Camera Math
-- ================================================================

type Vec3 = (Float, Float, Float)

{-# INLINE vSub #-}
vSub :: Vec3 -> Vec3 -> Vec3
vSub (a,b,c) (x,y,z) = (a-x, b-y, c-z)

{-# INLINE vAdd #-}
vAdd :: Vec3 -> Vec3 -> Vec3
vAdd (a,b,c) (x,y,z) = (a+x, b+y, c+z)

{-# INLINE vScale #-}
vScale :: Float -> Vec3 -> Vec3
vScale k (x,y,z) = (k*x, k*y, k*z)

{-# INLINE vDot #-}
vDot :: Vec3 -> Vec3 -> Float
vDot (a,b,c) (x,y,z) = a*x + b*y + c*z

{-# INLINE vCross #-}
vCross :: Vec3 -> Vec3 -> Vec3
vCross (a,b,c) (x,y,z) = (b*z - c*y, c*x - a*z, a*y - b*x)

{-# INLINE vNormalize #-}
vNormalize :: Vec3 -> Vec3
vNormalize (x,y,z) =
  let l = sqrt (x*x + y*y + z*z)
  in if l < 1e-12 then (0,0,0) else (x/l, y/l, z/l)

{-# INLINE mat4LookAt #-}
mat4LookAt :: Vec3 -> Vec3 -> Vec3 -> [Float]
mat4LookAt eye center up =
  let f = vNormalize (center `vSub` eye)
      s = vNormalize (f `vCross` up)
      u = s `vCross` f
      (sx,sy,sz) = s
      (ux,uy,uz) = u
      (fx,fy,fz) = f
  in [ sx, ux, -fx, 0
     , sy, uy, -fy, 0
     , sz, uz, -fz, 0
     , -(vDot s eye), -(vDot u eye), vDot f eye, 1
     ]

{-# INLINE mat4Perspective #-}
mat4Perspective :: Float -> Float -> Float -> Float -> [Float]
mat4Perspective fovRad aspect zNear zFar =
  let f = 1.0 / tan (fovRad * 0.5)
  in [ f / aspect, 0, 0, 0
     , 0, -f, 0, 0
     , 0, 0, zNear / (zFar - zNear), -1
     , 0, 0, (zFar * zNear) / (zFar - zNear), 0
     ]

{-# INLINE setProjLensShiftX #-}
-- | Set the horizontal lens-shift element (index 8 = M[0][2], column-major) of a
-- perspective projection list, shifting the image so the optical center lands at
-- the visible-region center (docked-panel-aware). 0 = no shift. Must be applied
-- identically to the render projection AND the click-pick projection. (yeuph 2026-06-20)
setProjLensShiftX :: Float -> [Float] -> [Float]
setProjLensShiftX s proj
  | length proj >= 16 = take 8 proj ++ [s] ++ drop 9 proj
  | otherwise         = proj

{-# INLINE setProjLensShift #-}
-- | G2 (lane-GUI 2026-12-13): both lens-shift elements, X at index 8 (M[0][2]) and Y at index 9
-- (M[1][2]), column-major. With proj[1][1] = -f (Vulkan y down) the view axis lands at
-- NDC (-sx, -sy), so @s = 1 - (2c + size)/full@ on each axis puts the optical centre on the world
-- rect's centre (Viewer.GUI.ViewRect). The click ray matches it with @nx = ndcX + sx@ and
-- @ny = (1 - 2my/h) - sy@. Apply identically to the render projection, the frustum planes and picking.
setProjLensShift :: LensShift -> [Float] -> [Float]
setProjLensShift (LensShift sx sy) proj
  | length proj >= 16 = take 8 proj ++ [sx, sy] ++ drop 10 proj
  | otherwise         = proj

-- | G2: the pair of lens shifts (X = proj[8], Y = proj[9]). Two STRICT fields: it is captured on the
-- render thread and read by the cull workers (SDB.wiLensShift), so it can never carry a thunk.
data LensShift = LensShift !Float !Float
  deriving (Eq, Show)

noLensShift :: LensShift
noLensShift = LensShift 0 0

{-# INLINE mat4Identity #-}
mat4Identity :: M44 Float
mat4Identity = V4 (V4 1 0 0 0) (V4 0 1 0 0) (V4 0 0 1 0) (V4 0 0 0 1)

{-# INLINE mat4Mul #-}
-- | Multiply two 4x4 matrices in column-major layout: result = A * B
mat4Mul :: [Float] -> [Float] -> [Float]
mat4Mul a b =
  let -- a column-major: a[col*4+row]
      -- result[col][row] = sum over k: a[k*4+row] * b[col*4+k]
      r col row = sum [ (a !! (k*4+row)) * (b !! (col*4+k)) | k <- [0..3] ]
  in [ r c rv | c <- [0..3], rv <- [0..3] ]

{-# INLINE radians #-}
radians :: Float -> Float
radians d = d * pi / 180

-- ================================================================
-- M44 conversion
-- ================================================================

{-# INLINE m44ToColumnMajor #-}
-- | Convert linear's row-major M44 to column-major [Float] for the renderer.
m44ToColumnMajor :: V4 (V4 Float) -> [Float]
m44ToColumnMajor m =
  let V4 (V4 a b c d) (V4 e f g h) (V4 i j k l) (V4 m0 n o p) = m
  -- Column-major: col0, col1, col2, col3
  in [a, e, i, m0,   b, f, j, n,   c, g, k, o,   d, h, l, p]

{-# INLINE columnMajorToM44 #-}
-- | Convert 16-element column-major float list back to M44.
columnMajorToM44 :: [Float] -> V4 (V4 Float)
columnMajorToM44 [c0r0,c0r1,c0r2,c0r3, c1r0,c1r1,c1r2,c1r3, c2r0,c2r1,c2r2,c2r3, c3r0,c3r1,c3r2,c3r3] =
  V4 (V4 c0r0 c1r0 c2r0 c3r0)
     (V4 c0r1 c1r1 c2r1 c3r1)
     (V4 c0r2 c1r2 c2r2 c3r2)
     (V4 c0r3 c1r3 c2r3 c3r3)
columnMajorToM44 _ = V4 (V4 1 0 0 0) (V4 0 1 0 0) (V4 0 0 1 0) (V4 0 0 0 1)

{-# INLINE worldToScreen #-}
-- | #8: project an ENGINE-space world point to screen pixels using the exact
-- column-major view + projection matrices the engine renders with (CameraParams
-- cpViewMatrix / cpProjMatrix). Returns Nothing when the point is behind the
-- camera or well off-screen (cheap NDC reject). Vulkan NDC has the top-left
-- origin, so screen y = (ndcY+1)/2*h with NO flip — same convention as the
-- ObjectPicking unproject recipe. Used for in-world avatar name tags.
worldToScreen :: [Float] -> [Float] -> Float -> Float -> (Float, Float, Float) -> Maybe (Float, Float)
worldToScreen view proj w h p3 =
  (\(sx, sy, _, _, _) -> (sx, sy)) <$> worldToScreenNDC view proj w h p3

{-# INLINE worldToScreenNDC #-}
-- | #8 + name-tag occlusion (2026-09-13): 'worldToScreen' that ALSO hands back what the
-- caller needs to ask the depth buffer about this point — @(screenX, screenY, ndcX, ndcY,
-- viewDepth)@. @viewDepth@ is the clip @w@, which under this projection is exactly the
-- distance along the view axis in metres (proj[11] = -1, proj[15] = 0, so w = -z_view).
--
-- The NDC pair is returned rather than re-derived from the pixel position because the
-- Hi-Z readback query is addressed in NDC and must not inherit a rounding difference
-- from the pixel round-trip.
worldToScreenNDC :: [Float] -> [Float] -> Float -> Float -> (Float, Float, Float)
                 -> Maybe (Float, Float, Float, Float, Float)
worldToScreenNDC view proj w h (wx, wy, wz) =
  let vp = columnMajorToM44 proj !*! columnMajorToM44 view
      V4 (V4 a b c d) (V4 e f g hh) _ (V4 m n o p) = vp
      cx = a*wx + b*wy + c*wz + d
      cy = e*wx + f*wy + g*wz + hh
      cw = m*wx + n*wy + o*wz + p
  in if cw <= 1.0e-4
       then Nothing                       -- behind the camera / degenerate
       else let ndcX = cx / cw
                ndcY = cy / cw
            in if ndcX < -1.2 || ndcX > 1.2 || ndcY < -1.2 || ndcY > 1.2
                 then Nothing              -- comfortably off-screen
                 else Just ( (ndcX + 1) * 0.5 * w, (ndcY + 1) * 0.5 * h
                           , ndcX, ndcY, cw )

{-# INLINE ndcDepthOfViewDepth #-}
-- | Reversed-Z NDC depth of a point @d@ metres in front of the eye, DERIVED FROM THE
-- LIVE PROJECTION rather than from hardcoded near/far constants.
--
-- For 'mat4Perspective' (column-major) the third row is @(0, 0, proj[10], proj[14])@ and
-- the fourth is @(0, 0, -1, 0)@, so with @z_view = -d@:
--
-- > ndcZ = (proj[10] * (-d) + proj[14]) / d = proj[14]/d - proj[10]
--
-- which is 1 at the near plane and ~0 at the far plane (reversed-Z, matching the
-- engine's depth buffer and the Hi-Z pyramid). Hardcoding this as a constant is exactly
-- the mistake that left the engine's near-occluder guard inert for months
-- (hi_z_system.cpp, "THE CONSTANT WAS WRONG BY ~50x"), hence the derivation.
--
-- Returns 1.0 (the near plane = "nothing can be in front of this") for a non-positive
-- or degenerate distance, which is the conservative answer for an occlusion compare.
ndcDepthOfViewDepth :: [Float] -> Float -> Float
ndcDepthOfViewDepth proj d
  | d <= 1.0e-4 = 1.0
  | length proj < 16 = 1.0
  | otherwise = (proj !! 14) / d - (proj !! 10)

-- | How much NEARER than a name tag's anchor an occluder must be before the tag is
-- hidden, in METRES of view depth. The owner's 2026-09-13 figure.
--
-- It is not slop: the anchor sits ~0.25 m above the avatar's eyes, and the Hi-Z tile
-- sampled there is 8x8 render pixels, so at conversational range part of that tile can
-- land on the avatar's own skull or hair. The epsilon is what stops an avatar occluding
-- its OWN label. Widen it (not the tile) if tall hair is ever seen eating tags.
nameTagOccludeEpsM :: Float
nameTagOccludeEpsM = 0.15

{-# INLINE nameTagVisibleVsHiZ #-}
-- | NAME-TAG OCCLUSION verdict (2026-09-13). Given the live projection, the tag anchor's
-- view depth (the clip @w@ from 'worldToScreenNDC') and the Hi-Z tile depth returned by
-- @rendererHiZDepthAtNDC@, decide whether the tag may draw.
--
-- Reversed-Z throughout: LARGER depth = NEARER. The engine hands back the tile MIN, i.e.
-- the FARTHEST sample in the tile, so a tile containing any gap, any sky, or the room
-- behind the avatar reads far and the tag survives. A tag is dropped only when
-- EVERYTHING in its tile is at least 'nameTagOccludeEpsM' metres in front of it.
--
-- Every failure mode resolves to VISIBLE, deliberately: a missing readback (-1), a
-- background tile (~0), a degenerate anchor. A label that lingers one frame too long is
-- a non-event; a label that blinks out because the query had no data is the bug the
-- owner would see.
nameTagVisibleVsHiZ :: [Float] -> Float -> Float -> Bool
nameTagVisibleVsHiZ proj anchorViewDepth pyrDepth
  | pyrDepth < 0.0     = True    -- no readback data / off-screen -> never hide
  | pyrDepth <= 0.001  = True    -- sky / cleared tile -> no reliable occluder
  | otherwise          = pyrDepth <= ndcDepthOfViewDepth proj (anchorViewDepth - nameTagOccludeEpsM)

{-# INLINE diagOfM44 #-}
-- | Extract diagonal elements of an M44.
diagOfM44 :: V4 (V4 Float) -> (Float, Float, Float, Float)
diagOfM44 (V4 (V4 a _ _ _) (V4 _ b _ _) (V4 _ _ c _) (V4 _ _ _ d)) = (a, b, c, d)

{-# INLINE showM44Short #-}
-- | Compact string representation of an M44 (one line per row, 3 decimal places).
showM44Short :: V4 (V4 Float) -> String
showM44Short (V4 r0 r1 r2 r3) = "[" ++ sr r0 ++ " | " ++ sr r1 ++ " | " ++ sr r2 ++ " | " ++ sr r3 ++ "]"
  where sr (V4 a b c d) = showFFloat (Just 3) a "" ++ " " ++ showFFloat (Just 3) b ""
                         ++ " " ++ showFFloat (Just 3) c "" ++ " " ++ showFFloat (Just 3) d ""

-- ================================================================
-- SL position <-> Engine camera position
-- ================================================================

{-# INLINE slToEnginePos #-}
-- | Convert SL position (X-fwd, Y-left, Z-up) to engine (X-right, Y-up, Z-back)
slToEnginePos :: (Float, Float, Float) -> Vec3
slToEnginePos (x, y, z) = (-y, z, -x)

{-# INLINE engineToSLPos #-}
-- | Convert engine position (X-right, Y-up, Z-back) to SL (X-fwd, Y-left, Z-up)
engineToSLPos :: Vec3 -> (Float, Float, Float)
engineToSLPos (x, y, z) = (-z, -x, y)

-- ================================================================
-- Input / Camera State
-- ================================================================

data InputState = InputState
  { isForward, isBack, isLeft, isRight :: !Bool
  , isUp, isDown :: !Bool
  , isRightMouse :: !Bool
  , isMouseDX, isMouseDY :: !Float
  , isScrollDelta :: !Float
  , isLastMouseX, isLastMouseY :: !Int32
  , isMouseTracking :: !Bool
  , isCtrlDown :: !Bool
  , isStrafeLeft, isStrafeRight :: !Bool
  , isMiddleMouse :: !Bool
  , isMiddleDX, isMiddleDY :: !Float
  , isMiddleLastX, isMiddleLastY :: !Int32
  , isMouseLook :: !Bool  -- ^ FPS mouselook capture (F4): mouse turns view, no button held
    -- Prior 3rd-person framing saved on F4-enter, restored on exit. Mouselook
    -- forces first-person (camera at eye height); these stash what to put back.
  , isSavedFirstPerson :: !Bool   -- ^ camFirstPerson before mouselook entry
  , isSavedCamDist     :: !Float  -- ^ camDist before mouselook entry
  }

{-# INLINE defaultInput #-}
defaultInput :: InputState
defaultInput = InputState False False False False False False
                          False 0 0 0 0 0 False False False False
                          False 0 0 0 0 False
                          False 3.2

-- | Positive orbit pitch tilts the view downward. 0: the owner's default view
-- (2026-09-28; was 15), which the up-bias turns into a 14.04 deg view tilt --
-- CameraDefaults.defaultViewAngle, whose followPitchForViewAngle is this 0.
{-# INLINE defaultThirdPersonPitch #-}
defaultThirdPersonPitch :: Float
defaultThirdPersonPitch = 0

-- | One log line of the follow camera's framing as orbitIdealCam builds it: the
-- true view tilt below level, the horizontal boom, and the pitch/boom behind them.
{-# INLINE cameraFramingLine #-}
cameraFramingLine :: CameraState -> String
cameraFramingLine cam =
  let ((fx, fy, fz), (ex, ey, ez)) = orbitIdealCam cam
      horizontal = sqrt ((ex - fx) * (ex - fx) + (ez - fz) * (ez - fz))
      tilt = atan2 (ey - fy) horizontal * 180 / pi
      f3 x = showFFloat (Just 3) x ""
  in "viewTilt=" ++ f3 tilt ++ " hBoom=" ++ f3 horizontal ++ " eyeAbove=" ++ f3 (ey - fy)
       ++ " pitch=" ++ f3 (camPitch cam) ++ " dist=" ++ f3 (camDist cam)
       ++ " focus=(" ++ f3 fx ++ "," ++ f3 fy ++ "," ++ f3 fz ++ ")"
       ++ " eye=(" ++ f3 ex ++ "," ++ f3 ey ++ "," ++ f3 ez ++ ")"

data CameraState = CameraState
  { camPos   :: !Vec3    -- ^ Engine-space avatar eye position
  , camYaw   :: !Float   -- ^ Yaw in engine space (degrees)
  , camPitch :: !Float   -- ^ Pitch in engine space (degrees)
  , camDist  :: !Float   -- ^ Orbit distance (meters, default 3.2)
  , camDistEff :: !Float -- ^ Collision-adjusted BOOM LENGTH, including the vertical bias
  , camLocked :: !Bool   -- ^ When True, camera doesn't follow avatar (for FLIP)
  , camFocus :: !(Maybe Vec3) -- ^ Alt-click orbit focus (Nothing = orbit avatar)
  , camPanX  :: !Float   -- ^ Pan offset X (world-space, meters)
  , camPanY  :: !Float   -- ^ Pan offset Y (world-space, vertical, meters)
  , camPanZ  :: !Float   -- ^ Pan offset Z (world-space, meters)
  , camFirstPerson :: !Bool -- ^ First-person mode: camera AT focus, looks in yaw/pitch dir
  , camPitchRelief :: !Float -- ^ Collision pitch relief (degrees, >= 0): lowers the boom's
                             --   elevation to slide under a low ceiling. The user's camPitch is
                             --   retained; this decays to 0 as soon as the plain boom is clear.
  }

{-# INLINE updateCamera #-}
-- | Mouselook camera: follows avatar, mouse rotates heading.
-- WASD doesn't move the camera — it sets control flags (handled separately).
updateCamera :: Float -> InputState -> CameraState -> CameraState
updateCamera dt inp cam
  | camLocked cam = cam  -- locked for FLIP capture
  | otherwise =
  let turnRate = 90.0   -- degrees per second (75% of Firestorm default)
      turnDelta = (if isRight inp then turnRate * dt else 0)
                - (if isLeft inp then turnRate * dt else 0)
      yaw'   = camYaw cam + isMouseDX inp * 0.15 + turnDelta
      pitch' = clamp (-89) 89 (camPitch cam - isMouseDY inp * 0.15)
      -- Exponential scroll zoom: each notch multiplies distance.
      -- 10x speed boost over Firestorm's ROOT_ROOT_TWO base.
      -- Firestorm range: ~0.5m to ~62m (cameraDistanceMax default).
      scroll = isScrollDelta inp
      zoomFactor = 1.1892 ** (-scroll * 50.0 / 120.0)
      dist'  = clamp 0.1 62.0 (camDist cam * zoomFactor)
  in cam { camYaw = yaw', camPitch = pitch', camDist = dist' }
  where
    clamp lo hi x = max lo (min hi x)

{-# INLINE inputToControlFlags #-}
-- | Build control flags from WASD/QE input for AgentUpdate
inputToControlFlags :: InputState -> Bool -> Bool -> Word32
inputToControlFlags inp flying running =
  let f b v = if b then v else 0
  in  f (isForward inp)      agentControlAtPos
  .|. f (isBack inp)         agentControlAtNeg
  .|. f (isLeft inp)         agentControlYawPos
  .|. f (isRight inp)        agentControlYawNeg
  .|. f (isStrafeLeft inp)   agentControlLeftPos
  .|. f (isStrafeRight inp)  agentControlLeftNeg
  .|. f (isUp inp)           agentControlUpPos
  .|. f (isDown inp)         agentControlUpNeg
  .|. f flying               agentControlFly
  .|. f (running && (isForward inp || isBack inp))       agentControlFastAt
  .|. f (running && (isStrafeLeft inp || isStrafeRight inp)) agentControlFastLeft

-- ================================================================
-- JUMP TAP (2026-12-22): a quick press of the jump key is not lost
-- ================================================================
-- The control flags go to the sim ten times a second ('Viewer.UdpCircuit.agentUpdateHeartbeat'), so a tap of Space that
-- begins and ends between two of them was never sent and she did not jump: with a tap of 60 ms four times in ten.
-- (Second Life's viewer sends at once when a flag changes.) A press now counts for 'jumpTapHold' seconds from the
-- key-down on, which is at least two of the ten. While flying the key is taken as it is: there it lifts her for as long
-- as it counts. PIN_RENDER: stepped from the frame loop.

-- | Seconds for which a press of the jump key counts at least.
jumpTapHold :: Float
jumpTapHold = 0.25

data JumpTap = JumpTap
  { jtDown :: !Bool   -- ^ was the key down in the last frame?
  , jtLeft :: !Float  -- ^ seconds for which the last press still counts
  } deriving (Eq, Show)

jumpTapStart :: JumpTap
jumpTapStart = JumpTap False 0

-- | One frame: is the key down, is she flying, the frame time. True = the up flag goes out.
{-# INLINE jumpTapStep #-}
jumpTapStep :: Bool -> Bool -> Float -> JumpTap -> (JumpTap, Bool)
jumpTapStep key flying dt (JumpTap was left) = (JumpTap key left', key || left' > 0)
  where
    left' | flying         = 0
          | key && not was = jumpTapHold
          | otherwise      = max 0 (left - max 0 dt)

-- ================================================================
-- Self-motion prediction (LL-style dead reckoning)
-- ================================================================
-- The sim is authoritative for the controlling agent's motion: our own
-- velocity rides every ImprovedTerseObjectUpdate (see @parseTerseBlob@ in
-- "Viewer.UdpCircuit") and lands in @soVelX\/Y\/Z@. Prediction exists only to
-- bridge the gap between those updates (the sim sends at ~10-20 Hz, we draw
-- faster), so server velocity owns extrapolation whenever it is meaningful.

-- | Below this speed (m\/s) the server velocity carries no usable direction,
-- so the control-flag fallback predicts instead.
selfServerVelEps :: Float
selfServerVelEps = 0.1

-- | Extrapolation cap (seconds). Once the sim has been quiet this long we
-- hold position instead of advancing: extrapolating indefinitely off the last
-- known velocity is how a predictor walks the avatar through a wall during a
-- packet stall. Cap and hold, never drift.
selfPredStaleCap :: Float
selfPredStaleCap = 0.5

-- | Squared distance (m^2) above which a server correction is a
-- discontinuity — teleport, sit, region cross — rather than accumulated
-- prediction error. Discontinuities snap; prediction error decays.
selfCorrSnapThresh2 :: Float
selfCorrSnapThresh2 = 4.0

-- | Time constant (seconds) for easing out accumulated prediction error.
selfCorrTau :: Float
selfCorrTau = 0.15

-- | Shortest interval (seconds) between two distinct server positions that we
-- will divide by. Below this the quotient is dominated by the frame clock's
-- own quantisation, not by real motion.
selfMeasVelMinDt :: Float
selfMeasVelMinDt = 0.01

-- | Longest gap (seconds) across which a position delta still describes
-- *current* velocity. Past this the avatar may have started, stopped or turned
-- inside the gap, so the quotient is a lie about now.
selfMeasVelMaxDt :: Float
selfMeasVelMaxDt = 0.60

-- | Low-pass weight applied to each new measured-velocity sample. Server
-- position arrives at ~10-20 Hz, so a single sample carries the jitter of one
-- packet interval; blending trades a little lag for a velocity that does not
-- flap frame to frame.
selfMeasVelBlend :: Float
selfMeasVelBlend = 0.45

-- | Which input actually drove this frame's self extrapolation. Diagnostic
-- only — 'selfPredVelocity' returns the velocity, this names its provenance so
-- the @[SELFMOTION]@ line can say *why* a movement state behaved as it did.
data SelfPredSource
  = SPSFrozen     -- ^ stale cap hit: hold position rather than drift
  | SPSServer     -- ^ sim-reported velocity (@soVelX\/Y\/Z@)
  | SPSMeasured   -- ^ differentiated server position (sim velocity unusable)
  | SPSControl    -- ^ control-input integration (the ctl arm — see 'selfPredVelocityCtl')
  | SPSCtlHold    -- ^ ctl arm active but the sim says we are not moving: hold
  | SPSIdle       -- ^ nothing to extrapolate: no velocity, no keys
  deriving (Eq, Show)

{-# INLINE selfMeasuredVel #-}
-- | Velocity differentiated from two successive authoritative positions.
--
-- This is the load-bearing correction to the 2026-08-02 predictor. That build
-- had exactly two velocity sources: @soVelX\/Y\/Z@, and a control-flag guess
-- pinned at a hardcoded 3.2 m\/s WALK speed. Whenever the sim-reported
-- velocity is unusable the guess takes over, and the guess is wrong in a
-- DIRECTION-DEPENDENT way: it predicts 3.2 m\/s backwards for a backward walk
-- (the sim moves you back at roughly half of forward speed), and only 3.2 m\/s
-- forward for a RUN. Over-prediction fights the correction every packet
-- (backward = no visible smoothing at all); under-prediction falls behind and
-- is yanked forward every packet (running = periodic catch-up hitches).
--
-- Differentiating the server position needs no per-mode speed table and no
-- assumption about what the sim does with a control bit: it is correct for
-- walk, backward walk, run, crouch-walk, fly, being pushed, and anything a
-- script does to the avatar, because it measures the motion that actually
-- happened. Returns 'Nothing' when the sample cannot be trusted — too short an
-- interval, too long a gap, or a jump big enough to be a discontinuity
-- (teleport \/ sit \/ region cross) rather than locomotion.
selfMeasuredVel :: Vec3 -> Vec3 -> Float -> Maybe Vec3
selfMeasuredVel lastPos newPos dt
  | dt < selfMeasVelMinDt = Nothing
  | dt > selfMeasVelMaxDt = Nothing
  | vDot d d > selfCorrSnapThresh2 = Nothing   -- discontinuity, not locomotion
  | otherwise = Just (vScale (1 / dt) d)
  where d = vSub newPos lastPos

{-# INLINE blendMeasuredVel #-}
-- | Fold a fresh 'selfMeasuredVel' sample into the running estimate. The first
-- sample after an idle period is ADOPTED rather than blended: blending from
-- zero would spend three packet intervals climbing to the true speed, and
-- those are exactly the intervals the control-flag guess is covering badly.
blendMeasuredVel :: Vec3 -> Vec3 -> Vec3
blendMeasuredVel prev sample
  | vDot prev prev <= selfServerVelEps * selfServerVelEps = sample
  | otherwise = vAdd (vScale (1 - selfMeasVelBlend) prev) (vScale selfMeasVelBlend sample)

{-# INLINE selfPredVelocity #-}
-- | Velocity used to extrapolate self position for one frame, and the name of
-- the source it came from.
--
-- Priority: sim-reported velocity, then velocity differentiated from server
-- positions, then the control-flag guess. The first two are measurements of
-- what the avatar is really doing; the guess exists only to keep a key-press
-- feeling instant in the handful of frames before either measurement exists.
--
-- @stale@ (no fresh server position within 'selfPredStaleCap') freezes
-- extrapolation on EVERY branch. Pre-fix it was tested only on the
-- server-velocity branch, so a packet stall with a key held kept walking the
-- avatar through the world at the guessed speed — the exact drift the cap was
-- written to prevent, reachable through the branch it did not guard.
-- The measured branch is deliberately gated on the control-flag guess being
-- non-zero, i.e. on the user actually holding a movement key. It SUBSTITUTES
-- for the guess and never invents motion of its own: release the key and the
-- result is 'SPSIdle', so the avatar stops dead on the last authoritative
-- position instead of coasting on a stale differentiated sample.
selfPredVelocity :: Vec3 -> Vec3 -> Vec3 -> Bool -> (Vec3, SelfPredSource)
selfPredVelocity serverVel measVel fallbackVel stale
  | stale = ((0, 0, 0), SPSFrozen)
  | vDot serverVel serverVel > selfServerVelEps * selfServerVelEps =
      (serverVel, SPSServer)
  | vDot fallbackVel fallbackVel > 0 =
      if vDot measVel measVel > selfServerVelEps * selfServerVelEps
        then (measVel, SPSMeasured)
        else (fallbackVel, SPSControl)
  | otherwise = ((0, 0, 0), SPSIdle)

{-# INLINE applyServerCorrection #-}
-- | Fold a fresh authoritative position in without a visible jump. The
-- prediction base re-anchors on @serverPos@ and the leftover error is carried
-- as a residual, so @base + residual@ still equals @displayed@ at this instant
-- and eases to the truth over 'selfCorrTau'. A residual beyond
-- 'selfCorrSnapThresh2' is a discontinuity and snaps (residual zeroed).
-- Returns @(base, residual)@.
applyServerCorrection :: Vec3 -> Vec3 -> (Vec3, Vec3)
applyServerCorrection displayed serverPos =
  let r = vSub displayed serverPos
  in if vDot r r > selfCorrSnapThresh2
       then (serverPos, (0, 0, 0))
       else (serverPos, r)

{-# INLINE decayCorrection #-}
-- | Exponential ease-out of the residual over 'selfCorrTau' for a @dt@-second
-- step. Frame-rate independent: composing two steps equals one step of the
-- summed duration.
decayCorrection :: Float -> Vec3 -> Vec3
decayCorrection dt r = vScale (exp (negate dt / selfCorrTau)) r

-- ================================================================
-- The CONTROL ARM (2026-08-06) — input-driven self integration
-- ================================================================
-- WHY THIS EXISTS. The 2026-08-06 instrumented live session measured the sim
-- echoing self position at only ~1-2 Hz during steady movement (rxSelf=0-2/s,
-- rxStale == stale identically, lost=0: the data is stale AT ARRIVAL, and that
-- is NORMAL — an SL sim's self echoes are CORRECTIONS, not the motion source).
-- The old predictor had no motion source of its own: it rode the last echoed
-- velocity, hit 'selfPredStaleCap' at 0.5 s, froze (~1 frame in 5 while
-- moving), then lurched to the next echo (sampled residual up to 1.42 m).
--
-- 'SPSControl' was supposed to cover exactly this. Tallied over the 159
-- @[SELFMOTION]@ windows of that session it took 35 of 11243 frames — 0.31%,
-- in 4 windows, ZERO in every moving window the war table scored — while
-- 'SPSFrozen' took 5253 (46.7%). It is not dead wiring and not a stub: it is a
-- fourth-priority fallback behind three conditions the normal case never
-- satisfies together. All three are visible in 'selfPredVelocity':
--
--   1. @stale@ is the FIRST guard. A stationary avatar gets no echoes (the sim
--      is silent by design), so @stale@ is already True at the instant a key
--      goes down — the freeze pre-empts the guess before it can run.
--   2. @serverVel@ is the LAST RECEIVED velocity off the scene object and it
--      PERSISTS between echoes. Once moving it reads 3.20 / 5.13 on every
--      frame, so the server branch wins every non-stale frame.
--   3. @measVel@ outranks the guess INSIDE the same clause. Once you have moved
--      at all the differentiated position is non-zero, so 'SPSMeasured' takes
--      the frame first (16 frames in that session — same branch, one level up).
--
-- So the arm's live window was "an echo arrived just now, AND that echo reports
-- zero velocity, AND we have not moved recently, AND a key is held". An echo
-- arriving while a movement key is held reports real motion on 98.5% of moving
-- updates. 0.31% is exactly what that conjunction predicts.
--
-- THE MODEL. Standard game client: while a movement key is held, INPUT owns
-- locomotion between echoes and echoes blend back as corrections through the
-- existing 'applyServerCorrection' / 'decayCorrection' machinery.
--
--   direction — from the control bits and the body heading we are SENDING the
--               sim as BodyRotation, so it is by construction the heading the
--               sim moves us along, and it is correct the same frame the user
--               turns or reverses (the old path slid along a stale echoed
--               velocity vector through a reversal).
--   speed     — DERIVED, never assumed: the horizontal magnitude of the last
--               echoed velocity, else the differentiated one, else (only until
--               the first echo of this movement) a per-mode learned/seed speed.
--
-- THE ANTI-WALL PROPERTY falls out of deriving the speed. Walk into a wall and
-- the sim's next echo reports ~0 velocity; the arm's speed collapses to 0 and
-- the avatar holds ('SPSCtlHold'). Turn in place (YAW bits only, no AT/LEFT/UP)
-- and the arm never arms at all. The only unconfirmed integration is the start
-- grace after a fresh key-press, and that is bounded by DISTANCE
-- ('selfCtlGraceFor' / 'selfCtlGraceDist' = 1.5 m in every mode), so worst-case
-- penetration stays inside the 2 m snap threshold whether you walk or run.

-- | Ceiling on the seconds of input integration allowed on a per-mode SEED
-- speed after a fresh movement-key press, before the sim has echoed any motion.
-- Covers one round trip plus one echo interval at the observed dense-traffic
-- gap (rxGap 0.07-0.2 s). Once any echo reports motion the seed is irrelevant —
-- the measured speed takes over — so this only bounds the pressed-into-a-wall
-- case. Use 'selfCtlGraceFor', not this constant, at the call site.
selfCtlStartGrace :: Float
selfCtlStartGrace = 0.45

-- | Ceiling on the METRES of unconfirmed input integration. This is the bound
-- that actually matters: wall penetration and the 'selfCorrSnapThresh2' (2 m)
-- snap are distances, not durations, and a fixed time grace turns into a
-- different distance in every mode (0.45 s is 1.44 m walking but 2.31 m
-- running — the second of which would SNAP on release, the exact artefact we
-- are removing).
selfCtlGraceDist :: Float
selfCtlGraceDist = 1.5

-- | Start grace for a mode whose seed speed is @seed@: whichever of the time
-- and distance ceilings binds first. Walking (3.2) gets 0.45 s; running (5.13)
-- gets 0.29 s; both travel at most 'selfCtlGraceDist' unconfirmed, safely
-- inside the snap threshold.
{-# INLINE selfCtlGraceFor #-}
selfCtlGraceFor :: Float -> Float
selfCtlGraceFor seed = min selfCtlStartGrace (selfCtlGraceDist / max 0.5 seed)

-- | Floor on the DIFFERENTIATED speed before the ctl arm will integrate on it.
--
-- Measured from his own 2026-08-06 session: across the windows where the sim
-- reported |sv| = 0.00 (a stationary self), |mv| still ranged up to 1.13 m/s,
-- with a cluster of ten windows at 0.78 — position jitter and correction
-- easing differentiate into a real-looking speed. Without this floor the arm
-- would creep at up to 1.1 m/s against a wall for as long as the key is held,
-- which is a slow lean into geometry rather than the clean stop we want. 1.5
-- sits above that whole distribution and below every walk speed (3.2).
--
-- The cost is that a genuinely slow locomotion (below 1.5 m/s) whose echo also
-- carries a dead velocity field will hold instead of integrating. That is the
-- ~1.5%-of-echoes case inside an already-rare mode, and holding is what the
-- pre-fix predictor did there anyway.
selfCtlMeasFloor :: Float
selfCtlMeasFloor = 1.5

-- | Total sim silence (seconds) past which even held input stops integrating.
-- This is NOT 'selfPredStaleCap' — the 0.5 s cap is what froze his walk, and
-- the whole fix is that held input outlives it. This is the far outer bound: a
-- 1.5 s self-echo gap is a network event, not locomotion, and at that point
-- holding position beats drifting. Worst-case drift before it engages is
-- 1.5 s * mode speed (4.8 m walking, 7.7 m running); the largest self-echo gap
-- in the 2026-08-06 corpus was 1.15 s, so movement should never reach it.
selfCtlHardCap :: Float
selfCtlHardCap = 1.5

-- | Seed horizontal speed for an unmeasured walk mode. His own session:
-- |sv| = 3.20 on every AT_POS and AT_NEG walk window.
selfCtlWalkSeed :: Float
selfCtlWalkSeed = 3.2

-- | Seed horizontal speed for an unmeasured run mode (his session: 5.13).
selfCtlRunSeed :: Float
selfCtlRunSeed = 5.13

-- | Does this control word ask for TRANSLATION? YAW_POS\/YAW_NEG are
-- deliberately excluded: turning in place is not motion, and his turn-only
-- windows correctly read |sv| = 0.00 with the avatar stationary. Arming the
-- ctl arm on a turn would walk the avatar for free.
{-# INLINE selfCtlMovementBits #-}
selfCtlMovementBits :: Word32 -> Bool
selfCtlMovementBits f = f .&. moveMask /= 0
  where moveMask = agentControlAtPos .|. agentControlAtNeg
              .|. agentControlLeftPos .|. agentControlLeftNeg
              .|. agentControlUpPos .|. agentControlUpNeg

-- | Unit horizontal direction implied by the control bits at body heading
-- @yaw@ (SL radians, +X at yaw 0). Same basis as the pre-fix control guess —
-- forward is (cos, sin), strafe-left is (-sin, cos) — but NORMALISED, so a
-- diagonal (forward + strafe) is not sqrt 2 too fast, which the old guess was.
--
-- Returns zero for a NaN heading. @ucBodyYaw@ is NaN-initialised until the
-- first avatar rotation arrives, and a NaN leaking into the predicted position
-- poisons the camera, the self draw and the joint palette for the rest of the
-- session. The old guess had the same hole and got away with it because it
-- almost never ran.
{-# INLINE selfCtlHorizDir #-}
selfCtlHorizDir :: Word32 -> Float -> Vec3
selfCtlHorizDir flags yaw
  | isNaN yaw = (0, 0, 0)
  | n <= 0 = (0, 0, 0)
  | otherwise = (dx / n, dy / n, 0)
  where
    fwdSign = (if flags .&. agentControlAtPos /= 0 then 1 else 0)
            - (if flags .&. agentControlAtNeg /= 0 then 1 else 0) :: Float
    strSign = (if flags .&. agentControlLeftPos /= 0 then 1 else 0)
            - (if flags .&. agentControlLeftNeg /= 0 then 1 else 0) :: Float
    dx = fwdSign * cos yaw - strSign * sin yaw
    dy = fwdSign * sin yaw + strSign * cos yaw
    n  = sqrt (dx * dx + dy * dy)

-- | Compact key naming the movement mode a speed sample belongs to:
-- bit0 = backward, bit1 = fast (run), bit2 = flying. Eight slots, so a mode's
-- learned speed is never contaminated by another mode's.
{-# INLINE selfCtlModeKey #-}
selfCtlModeKey :: Word32 -> Bool -> Word8
selfCtlModeKey flags flying =
      (if flags .&. agentControlAtNeg /= 0 && flags .&. agentControlAtPos == 0 then 1 else 0)
  .|. (if flags .&. (agentControlFastAt .|. agentControlFastLeft) /= 0 then 2 else 0)
  .|. (if flying then 4 else 0)

-- | Constant seed for a mode with no measurement yet.
--
-- FLY IS DELIBERATELY SEEDED AT THE GROUND SPEED. Prediction error is not
-- symmetric here: under-prediction shows up as a fraction of a second of lag
-- that the next echo eases out over 'selfCorrTau', while over-prediction past
-- 'selfCorrSnapThresh2' (2 m) SNAPS, which is the visible teleport-y artefact
-- we are trying to remove. I do not have an in-repo authority for SL's fly
-- speed, so I refuse to guess high: the first fly echo (~0.1-0.3 s) learns the
-- real value and it persists for the session.
{-# INLINE selfCtlSeedSpeed #-}
selfCtlSeedSpeed :: Word8 -> Float
selfCtlSeedSpeed k
  | k .&. 2 /= 0 = selfCtlRunSeed
  | otherwise    = selfCtlWalkSeed

-- | Horizontal speed the ctl arm should integrate at.
--
-- The sim's own word first (its magnitude already accounts for terrain, load,
-- attachments, RLV speed limits and collision), then the differentiated
-- position for the ~1.5% of moving echoes that carry a zero velocity, then —
-- only while the start grace lasts — the mode seed. Zero means "the sim says
-- we are not moving": pressed against a wall, seated, or a mode the sim does
-- not honour. Holding is then correct, and it is what stops this arm from
-- rubber-banding.
--
-- The grace clause sits ABOVE the measured clause on purpose. A standing
-- avatar's differentiated velocity is not exactly zero — his own session logs
-- read |mv| = 0.11 while stationary — so a measured-before-seed ordering would
-- start every walk at 0.11 m/s instead of the seed, and the grace window would
-- do nothing. During grace the seed is a FLOOR, not a replacement: a genuinely
-- larger measurement (already moving when the key went down) still wins.
{-# INLINE selfCtlSpeed #-}
selfCtlSpeed :: Vec3 -> Vec3 -> Float -> Float -> Float
selfCtlSpeed (svx, svy, _) (mvx, mvy, _) seedSpd grace
  | hsv > selfServerVelEps = hsv
  | grace > 0              = max seedSpd hmv
  | hmv > selfCtlMeasFloor = hmv
  | otherwise              = 0
  where
    hsv = sqrt (svx * svx + svy * svy)
    hmv = sqrt (mvx * mvx + mvy * mvy)

-- | Vertical rate for the ctl arm.
--
-- SCOPE, stated rather than implied: gravity, jump arcs, terrain slope and
-- level flight are server-side physics we cannot derive from a control bit
-- without a local physics sim, so Z rides the sim's last echoed vertical
-- velocity — the same source the server arm used, no better and no worse.
-- The ONE input-driven vertical is fly ascend\/descend, where the control bit
-- names the sign unambiguously; even there the magnitude is measured, and the
-- seed only covers the grace window.
{-# INLINE selfCtlVertical #-}
-- The @otherwise@ branch applies the same eps the rest of this module uses:
-- below 0.1 m/s the sim's vertical carries no usable rate, and integrating it
-- for as long as a key is held is a slow sink or float rather than a stand.
selfCtlVertical :: Word32 -> Bool -> Vec3 -> Float -> Float -> Float
selfCtlVertical flags flying (_, _, svz) seedSpd grace
  | flying && upSign /= 0 =
      if abs svz > selfServerVelEps
        then upSign * abs svz
        else if grace > 0 then upSign * seedSpd else 0
  | abs svz > selfServerVelEps = svz
  | otherwise = 0
  where
    upSign = (if flags .&. agentControlUpPos /= 0 then 1 else 0)
           - (if flags .&. agentControlUpNeg /= 0 then 1 else 0) :: Float

-- | Assemble the ctl arm's velocity from its parts.
{-# INLINE selfCtlVelocity #-}
selfCtlVelocity :: Vec3 -> Float -> Float -> Vec3
selfCtlVelocity (dx, dy, _) spd vz = (dx * spd, dy * spd, vz)

-- | 'selfPredVelocity' with the control arm ENGAGED (default; opt out with
-- @OPENGIRL_CTLARM=0@, which restores 'selfPredVelocity' verbatim).
--
-- The ordering is the fix. Held input is tried FIRST and is not subject to
-- 'selfPredStaleCap' — echo silence during movement is the normal case, not a
-- fault, so freezing on it is what produced the half-second stalls. Everything
-- below is unchanged from 'selfPredVelocity' and covers NON-input motion:
-- pushes, vehicles, falls, autopilot, scripted moves.
--
--   * @ctlActive@ — a translation key is held AND the arm is allowed to run
--     (not seated, not ground-sitting: there the keys drive a vehicle or a
--     stand-up, not a walk).
--   * @hardStale@ — 'selfCtlHardCap' exceeded; even held input stops.
--   * 'SPSCtlHold' — arm active, derived velocity ~0. The sim says we are not
--     moving and we believe it. This is the wall\/blocked case and it is a
--     SUCCESS, not a failure: distinguish it from 'SPSFrozen' in the log,
--     because frozen means "we do not know" and hold means "we know we are
--     stopped".
{-# INLINE selfPredVelocityCtl #-}
selfPredVelocityCtl :: Vec3 -> Vec3 -> Bool -> Bool -> Bool -> (Vec3, SelfPredSource)
selfPredVelocityCtl serverVel ctlVel ctlActive stale hardStale
  | ctlActive && not hardStale =
      if vDot ctlVel ctlVel > selfServerVelEps * selfServerVelEps
        then (ctlVel, SPSControl)
        else ((0, 0, 0), SPSCtlHold)
  | stale = ((0, 0, 0), SPSFrozen)
  | vDot serverVel serverVel > selfServerVelEps * selfServerVelEps =
      (serverVel, SPSServer)
  | otherwise = ((0, 0, 0), SPSIdle)

-- | Exact orbit geometry, even in FP/locked mode (for clean collision bypass).
{-# INLINE orbitIdealCam #-}
orbitIdealCam :: CameraState -> (Vec3, Vec3)
orbitIdealCam cam =
  let yr = radians (camYaw cam)
      pr = radians (camPitch cam)
      (bfx,bfy,bfz) = maybe (camPos cam) id (camFocus cam)
      focus@(fx,fy,fz) = (bfx+camPanX cam,bfy+camPanY cam,bfz+camPanZ cam)
      orbitDist = camDist cam
      -- 2026-09-13 (owner: "the zoom curves into the avatar and away"): the 0.75 m
      -- rear-view height used to be a CONSTANT added after the boom was scaled, so
      -- the eye moved on a line PARALLEL to the boom while the look-at stayed at
      -- the focus -- the view direction changed with distance and the avatar slid
      -- on screen as you zoomed. Scale the bias with the distance instead: the eye
      -- now moves on the straight line through the focus and the default 3 m eye,
      -- the view direction is constant while zooming, and 3 m is byte-identical.
      upBias = case camFocus cam of { Just _ -> 0.0; Nothing -> 0.75 * orbitDist / 3.0 }
      cx = fx - cos pr * cos yr * orbitDist
      cy = fy + sin pr * orbitDist + upBias
      cz = fz - cos pr * sin yr * orbitDist
  in (focus,(cx,cy,cz))

-- | The boom with the collision pitch relief applied: same yaw and length as the
-- ideal boom, elevation lowered by 'camPitchRelief' degrees. Exact old geometry
-- when the relief is 0, so the clear case is unchanged. Every rendered / probed /
-- culled eye uses this same endpoint.
{-# INLINE orbitWallCam #-}
orbitWallCam :: CameraState -> (Vec3, Vec3)
orbitWallCam cam
  | camPitchRelief cam <= 0 = orbitIdealCam cam
  | otherwise =
      let (focus, ideal) = orbitIdealCam cam
          (x, y, z) = ideal `vSub` focus
          horizontal = sqrt (x*x + z*z)
          len = sqrt (horizontal*horizontal + y*y)
          elevation = max (radians (-89)) (atan2 y horizontal - radians (camPitchRelief cam))
          yr = radians (camYaw cam)
          dx = if horizontal > 1e-6 then x / horizontal else negate (cos yr)
          dz = if horizontal > 1e-6 then z / horizontal else negate (sin yr)
      in (focus, focus `vAdd` (len * cos elevation * dx, len * sin elevation, len * cos elevation * dz))

-- Scale the entire segment, including upBias, so render/probe/cull agree.
{-# INLINE applyCollisionSlide #-}
applyCollisionSlide :: Vec3 -> Vec3 -> Float -> Vec3
applyCollisionSlide focus ideal eff =
  let off = ideal `vSub` focus
      len = sqrt (vDot off off)
      s = if len < 1e-4 then 1 else max 0 (min 1 (eff/len))
  in if s >= 1 then ideal else focus `vAdd` vScale s off

{-# INLINE computeCameraParams #-}
-- | 3rd person camera: orbits behind the avatar's eye position (focus point).
-- Matches Firestorm CameraOffsetRearView = (-3, 0, 0.75).
-- When camFirstPerson = True, camera sits AT the avatar eye and looks in the
-- yaw/pitch direction directly (no orbit offset, no upBias).
--
-- @offLR@ / @offUp@ are the persisted third-person-camera-default framing
-- offsets (Viewer.CameraDefaults): a sideways and a vertical shift of the whole
-- rig, in metres. They are applied ONLY in the ordinary avatar-follow case
-- (@camFocus == Nothing@ and not first-person), so mouselook, first-person, and
-- the alt-click / F6 / F7 / F10 locked framing modes are never disturbed. Both
-- zero (the default) is a byte-for-byte no-op. The shift is rigid — eye AND
-- look-at move together — so the avatar sits off-centre rather than the camera
-- pivoting to re-centre it. Left/right rides the camera's horizontal-right
-- vector; height rides world-up.
computeCameraParams :: CameraState -> Float -> Float -> Word32 -> Word32 -> CameraParams
computeCameraParams cam offLR offUp w h =
  let aspect = fromIntegral w / fromIntegral h
      yr = radians (camYaw cam)
      pr = radians (camPitch cam)
      (focus, idealP) = orbitWallCam cam   -- relieved boom (== ideal when relief is 0)
      (fx, fy, fz) = focus
      proj = mat4Perspective defaultVfov aspect 0.1 1000
  in if camFirstPerson cam
       then
         -- First-person: camera AT focus (avatar eye), looking along yaw/pitch.
         -- Forward vector matches the orbit convention: yaw=0,pitch=0 → +X.
         let fwdX = cos pr * cos yr
             fwdY = sin pr
             fwdZ = cos pr * sin yr
             eye  = (fx, fy, fz)
             centerFP = (fx + fwdX, fy + fwdY, fz + fwdZ)
             viewFP = mat4LookAt eye centerFP (0, 1, 0)
         in CameraParams viewFP proj eye
       else
         let -- Third-person-default framing offset (avatar-follow only; a no-op
             -- at 0). Rigid rig translation: shift eye AND look-at together so
             -- the avatar goes off-centre rather than the camera pivoting. The
             -- shift rides the UNCOLLIDED boom so the collision slide below
             -- still runs along the final boom line.
             (idealAim, focusAim) = case camFocus cam of
               Just _  -> (idealP, focus)   -- locked / alt-click framing: never shifted
               Nothing ->
                 let fwd    = vNormalize (focus `vSub` idealP)
                     rightV = vNormalize (fwd `vCross` (0, 1, 0))  -- horizontal right
                     offV   = vAdd (vScale offLR rightV) (vScale offUp (0, 1, 0))
                 in (vAdd idealP offV, vAdd focus offV)
             camP = applyCollisionSlide focusAim idealAim (camDistEff cam)
             view = mat4LookAt camP focusAim (0, 1, 0)
         in CameraParams view proj camP

-- ================================================================
-- Orbit follow (alt-click focus tracks its target)
-- ================================================================

-- | SL rotation quaternion, (x, y, z, w) as the scene store carries it.
type QuatSL = (Float, Float, Float, Float)

-- | An alt-click orbit focus pinned to what was clicked (owner bug 2026-09-28
-- 20:34: orbiting an avatar or object did not follow it when it moved, because
-- 'camFocus' held a static depth-unprojected point).
--
-- The target is the ROOT of the clicked object: a worn attachment resolves to
-- its avatar, a child prim to its linkset root, a seated avatar to the vehicle
-- it sits on. The focus is that root's rendered position plus a fixed offset,
-- so it rides grid movement the way the self-follow camera does and never sees
-- animation: a dance moves bones, not the root.
data OrbitFollow = OrbitFollow
  { ofRootLid    :: !Word32        -- ^ root localID, looked up in each frame's scene map
  , ofRootId     :: !LLUUID        -- ^ root fullID: a reused localID is someone else
  , ofLocalFrame :: !Bool          -- ^ the offset turns with the root (objects, vehicles);
                                   --   avatars keep a world-frame offset, so turning on
                                   --   the spot does not swing the camera
  , ofClickSL    :: !Vec3          -- ^ the clicked surface point, SL region coords
  , ofOffset     :: !(Maybe Vec3)  -- ^ offset from the root; Nothing until the first tick
                                   --   seeds it from the same position source it follows
  , ofFocus      :: !Vec3          -- ^ the engine-space camFocus this follow last wrote.
                                   --   Any other camFocus means something else took the
                                   --   camera (WASD, F3, Esc, a new alt-click): the follow ends.
  , ofSeedRootSL :: !(Maybe Vec3)  -- ^ root position when the offset was seeded (witness only)
  } deriving (Show)

{-# INLINE quatNormSL #-}
quatNormSL :: QuatSL -> QuatSL
quatNormSL q@(x, y, z, w) =
  let n = sqrt (x*x + y*y + z*z + w*w)
  in if n < 1e-6 then (0, 0, 0, 1)
     else if abs (n - 1) < 1e-6 then q
     else (x/n, y/n, z/n, w/n)

-- | Rotate a vector by a quaternion (normalised first; a degenerate one is identity).
{-# INLINE quatRotateSL #-}
quatRotateSL :: QuatSL -> Vec3 -> Vec3
quatRotateSL q v =
  let (qx, qy, qz, qw) = quatNormSL q
      u = (qx, qy, qz)
      t = vScale 2 (u `vCross` v)
  in v `vAdd` vScale qw t `vAdd` (u `vCross` t)

-- | The clicked point's offset from the root pose, in the frame the follow keeps.
{-# INLINE orbitFollowOffset #-}
orbitFollowOffset :: Bool -> Vec3 -> QuatSL -> Vec3 -> Vec3
orbitFollowOffset localFrame rootSL (x, y, z, w) clickSL =
  let d = clickSL `vSub` rootSL
  in if localFrame then quatRotateSL (-x, -y, -z, w) d else d

-- | The followed focus, SL coords, for a root pose and a seeded offset.
{-# INLINE orbitFollowPointSL #-}
orbitFollowPointSL :: Bool -> Vec3 -> QuatSL -> Vec3 -> Vec3
orbitFollowPointSL localFrame rootSL rootRot off =
  rootSL `vAdd` (if localFrame then quatRotateSL rootRot off else off)
