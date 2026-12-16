{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | COLLISION CAMERA.  A normal third-person-game spring arm: the eye is never
-- left inside, or behind, whatever stands between it and the avatar.
--
-- FREE (pin taxonomy): one render-thread FFI read over engine-owned POD plus a
-- pure fold.  No spring velocity, no off-render-thread SceneObject evaluation,
-- no Haskell scene forcing.
--
-- == 2026-09-13 REWORK (owner, voice) ==
--
-- The 2026-09-12 first cut exposed eleven knobs in a collapsible sub-panel and
-- added a low-ceiling pitch-relief search.  The owner's verdict was that "the
-- menu and the sliders don't make any sense ... it just has to WORK, like a
-- normal game handles a collision camera".  So:
--
--   * the pitch relief is GONE.  It cost up to eight probes a frame, it fought
--     the user's own pitch input, and an SL room with a 3-4 m ceiling does not
--     need it -- pulling the boom in already clears the ceiling.  One probe a
--     frame now, always.
--   * knobs with exactly one correct answer became constants: occlusion pull is
--     always on (that IS the feature), and the obstacle size metric is always
--     the LARGEST extent, so "ignored" means every extent is below the
--     threshold.
--   * what is left is five controls plus three Advanced ones and a reset.
--   * NEW: a wheel break-through.  Deliberately scrolling OUT while pinned
--     releases the constraint so the camera can pass through the wall.
--
-- == The behaviour model ==
--
-- Per frame, with @len@ the boom the user asked for (orbit distance including
-- the avatar's upward bias) and @allowed@ the sphere-cast answer:
--
--   1. @target = clamp minDistance len allowed@ -- never a first-person flip.
--   2. Moving IN is honoured immediately: a correction larger than
--      'snapInDistance' is applied in one frame (a wall that appears suddenly
--      must never be seen through), smaller ones ride 'cwPullInTime'.
--   3. Moving OUT is gated by hysteresis -- 'releaseSlack' metres of new room,
--      held for 'releaseHold' seconds -- and then rides 'cwEaseOutTime'.  A
--      probe that flickers between two answers can never start the release, so
--      the camera holds the tighter answer instead of oscillating.
--   4. First-order lag only (a convex combination), so there is no overshoot
--      and no bounce by construction.
--
-- Break-through: while the boom is pinned, outward wheel notches accumulate
-- inside a short window; @cwBreakNotches@ of them release the constraint and the
-- camera goes to the full requested distance, through the wall.  A small scroll
-- while pinned is the buffer the owner asked for and does nothing.  The
-- constraint re-engages when the requested boom stops crossing the blocker, or
-- as soon as the user scrolls back IN.
module Viewer.CameraWall
  ( -- * Knobs (persisted in viewer_config.json "camera")
    CameraWallKnobs(..), defaultCameraWallKnobs, knobsFromConfig, configFromKnobs
  , clampKnobs
    -- * Per-frame solver state
  , CamWallState(..), initialCamWallState, releaseCamWall
    -- * The solve (pure)
  , clampBoom, lagStep, resolveBoom, wheelBreakStep
  , snapInDistance, releaseSlack, releaseHold, breakWindow
    -- * The probe (render-thread FFI over engine POD)
  , CamProbe(..), probeCameraWall
    -- * UI
  , collisionCameraOpenButton, collisionCameraPanelBody, handleCameraWallEvent
  , widPanel, widEnabled, widRadius, widPullIn, widEaseOut, widNotches
  , widAdvanced, widMinDist, widBuffer, widMinObstacle, widReset
    -- * Persistence / hot reload
  , cameraWallConfigTick, cameraWallConfigStamp, cameraWallStartup
  , flushCameraWallConfig
  ) where

import Control.Monad (when)
import Data.IORef
import Data.Int (Int32)
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime)
import Data.Word (Word8, Word32)
import Foreign (allocaBytesAligned, peekByteOff, pokeByteOff, withArray)
import System.Environment (lookupEnv)
import Viewer.Config
import Viewer.ConfigOwner (getConfigOwner, configUpdate, configObserve)
import Viewer.ConfigWatch (getConfigWatch, watchLatest, reloadDecision)
import qualified Viewer.SafeFile as SF
import Viewer.SceneFFI (sceneCameraProbe)
import Viewer.UITypes

-- ---------------------------------------------------------------- knobs ----

-- | Every knob the owner can turn, live.  Ranges are enforced by 'clampKnobs',
-- through which every load, every slider event and every JSON reload passes.
data CameraWallKnobs = CameraWallKnobs
  { cwEnabled      :: !Bool   -- ^ Master on/off.  Ships ON.
  , cwProbeRadius  :: !Float  -- ^ Sphere-cast radius (m).  0.25 is a body-width eye.
  , cwPullInTime   :: !Float  -- ^ Lag constant pulling towards the avatar (s).
  , cwEaseOutTime  :: !Float  -- ^ Lag constant returning outwards (s).
  , cwBreakNotches :: !Int    -- ^ Outward wheel notches, while pinned, that break through.
  , cwMinDistance  :: !Float  -- ^ Hard boom floor (m): never flips to first person.
  , cwBuffer       :: !Float  -- ^ Extra standoff from the blocking surface (m).
  , cwMinObstacle  :: !Float  -- ^ Objects whose LARGEST extent is under this are ignored.
  , cwAdvanced     :: !Bool   -- ^ Panel-only: is the Advanced group expanded.
  } deriving (Eq, Show)

-- Slider bands.  Each is the full range the owner may tune to.
radiusLo, radiusHi, pullLo, pullHi, easeLo, easeHi :: Float
minDistLo, minDistHi, bufferLo, bufferHi, obstacleLo, obstacleHi :: Float
notchLo, notchHi :: Int
radiusLo   = 0.10; radiusHi   = 1.00
pullLo     = 0.00; pullHi     = 0.30
easeLo     = 0.00; easeHi     = 1.50
minDistLo  = 0.30; minDistHi  = 3.00
bufferLo   = 0.00; bufferHi   = 0.50
obstacleLo = 0.00; obstacleHi = 2.00
notchLo    = 1;    notchHi    = 20

-- | Obstacle size metric handed to the engine: 2 = LARGEST extent.  Fixed, not a
-- knob: with the maximum, "ignored" means every extent is below the threshold,
-- which is the only reading of the size filter that behaves the way a player
-- expects (small clutter ignored; a long thin railing is still a wall).
sizeMetricLargest :: Int32
sizeMetricLargest = 2

-- | Probe flag bit0: stop at the FIRST occluder anywhere along the boom, rather
-- than merely refusing to end inside one.  Fixed, not a knob -- "the camera never
-- sits behind a wall between it and the avatar" is the entire feature.
probeFlagFirstOccluder :: Word32
probeFlagFirstOccluder = 1

-- | An inward correction larger than this is applied in ONE frame instead of
-- riding 'cwPullInTime'.  A wall that appears suddenly (a fast strafe, a
-- teleport, a rezzing prim) must never be visibly seen through; small
-- corrections still ease, so ordinary walking along a wall stays smooth.
snapInDistance :: Float
snapInDistance = 0.75

-- | Outward hysteresis: the probe must report at least this much extra room...
releaseSlack :: Float
releaseSlack = 0.10

-- | ...continuously for this long, before the camera starts easing back out.
releaseHold :: Float
releaseHold = 0.10

-- | Outward wheel notches must arrive within this window of one another to count
-- towards a break-through; pausing lets the accumulator lapse.
breakWindow :: Float
breakWindow = 1.5

-- | Numerical slack for "the boom is the length that was asked for".
clearEps :: Float
clearEps = 1e-3

{-# INLINE finiteClamp #-}
finiteClamp :: Float -> Float -> Float -> Float -> Float
finiteClamp lo hi def x | isNaN x || isInfinite x = def
                        | otherwise = max lo (min hi x)

-- | Clamp every field to its band, mapping NaN\/Inf back to the default.  Every
-- mutation funnels through this, so a corrupt JSON value or a wild slider can
-- never reach the camera math.
{-# INLINE clampKnobs #-}
clampKnobs :: CameraWallKnobs -> CameraWallKnobs
clampKnobs k = k
  { cwProbeRadius  = finiteClamp radiusLo   radiusHi   0.25 (cwProbeRadius k)
  , cwPullInTime   = finiteClamp pullLo     pullHi     0.05 (cwPullInTime k)
  , cwEaseOutTime  = finiteClamp easeLo     easeHi     0.35 (cwEaseOutTime k)
  , cwBreakNotches = max notchLo (min notchHi (cwBreakNotches k))
  , cwMinDistance  = finiteClamp minDistLo  minDistHi  0.75 (cwMinDistance k)
  , cwBuffer       = finiteClamp bufferLo   bufferHi   0.05 (cwBuffer k)
  , cwMinObstacle  = finiteClamp obstacleLo obstacleHi 0.5  (cwMinObstacle k)
  }

{-# INLINE knobsFromConfig #-}
knobsFromConfig :: CameraConfig -> CameraWallKnobs
knobsFromConfig c = clampKnobs $ CameraWallKnobs
  { cwEnabled = cfEnabled c, cwProbeRadius = cfProbeRadius c
  , cwPullInTime = cfPullInTime c, cwEaseOutTime = cfEaseOutTime c
  , cwBreakNotches = cfBreakNotches c, cwMinDistance = cfMinDistance c
  , cwBuffer = cfBuffer c, cwMinObstacle = cfMinObstacle c
  , cwAdvanced = cfAdvanced c }

{-# INLINE configFromKnobs #-}
configFromKnobs :: CameraWallKnobs -> CameraConfig
configFromKnobs k = CameraConfig
  { cfEnabled = cwEnabled k, cfProbeRadius = cwProbeRadius k
  , cfPullInTime = cwPullInTime k, cfEaseOutTime = cwEaseOutTime k
  , cfBreakNotches = cwBreakNotches k, cfMinDistance = cwMinDistance k
  , cfBuffer = cwBuffer k, cfMinObstacle = cwMinObstacle k
  , cfAdvanced = cwAdvanced k }

{-# INLINE defaultCameraWallKnobs #-}
defaultCameraWallKnobs :: CameraWallKnobs
defaultCameraWallKnobs = knobsFromConfig defaultCameraConfig

-- | Startup knobs.  Per the ship-default-on rule the feature is ON unless the
-- owner turned it off in the panel; @OPENGIRL_CAMWALL=0@ is an opt-OUT escape
-- hatch for a bisect, never an opt-in.
{-# INLINE cameraWallStartup #-}
cameraWallStartup :: CameraConfig -> IO CameraWallKnobs
cameraWallStartup c = do
  opt <- lookupEnv "OPENGIRL_CAMWALL"
  let k = knobsFromConfig c
      k' = if opt == Just "0" then k { cwEnabled = False } else k
  putStrLn ("[CAMWALL] startup enabled=" ++ show (cwEnabled k') ++ " (config " ++ show (cfEnabled c)
            ++ ", env " ++ show opt ++ ") radius=" ++ show (cwProbeRadius k') ++ " notches=" ++ show (cwBreakNotches k'))
  pure k'

-- --------------------------------------------------------- solver state ----

-- | Everything the solve carries between frames.  One IORef, written on the
-- render thread only.
data CamWallState = CamWallState
  { cwsBoom      :: !Float  -- ^ Effective boom length actually in use (m).
  , cwsPinned    :: !Bool   -- ^ The probe is currently shortening the boom.
  , cwsClearHold :: !Float  -- ^ Seconds the probe has offered extra room (hysteresis).
  , cwsReleasing :: !Bool   -- ^ Latched: easing back out towards the requested boom.
  , cwsBroken    :: !Bool   -- ^ Wheel break-through engaged: constraint suspended.
  , cwsNotches   :: !Float  -- ^ Outward wheel notches accumulated in the window.
  , cwsNotchAge  :: !Float  -- ^ Seconds since the last outward notch.
  } deriving (Eq, Show)

{-# INLINE initialCamWallState #-}
initialCamWallState :: CamWallState
initialCamWallState = CamWallState 3.2 False 0 False False 0 0

-- | Drop every constraint and sit at the requested boom.  Used when the feature
-- is off, and in first-person \/ locked-pose modes, so re-enabling never
-- resumes from a stale pinned length.
{-# INLINE releaseCamWall #-}
releaseCamWall :: Float -> CamWallState -> CamWallState
releaseCamWall len s = s
  { cwsBoom = len, cwsPinned = False, cwsClearHold = 0
  , cwsReleasing = False, cwsBroken = False, cwsNotches = 0, cwsNotchAge = 0 }

-- ---------------------------------------------------------------- solve ----

-- | Closed-form first-order lag: a convex combination of @from@ and @to@, so
-- the result is always between them.  No overshoot, no bounce, and a zero (or
-- negative) time constant is an exact instant move, including at @dt == 0@.
{-# INLINE lagStep #-}
lagStep :: Float -> Float -> Float -> Float -> Float
lagStep tau dt from to
  | tau <= 1e-4 = to
  | otherwise   = let a = exp (negate (max 0 dt) / tau) in to + (from - to) * a

-- | Turn a raw probe answer into the boom length the camera may use.  The floor
-- is @minDistance@ (or the requested boom, when the user has already zoomed
-- closer than that): the camera is never pushed to zero, so the view never flips
-- to first person no matter how tightly the avatar is wedged.
{-# INLINE clampBoom #-}
clampBoom :: Float -> Float -> Float -> Bool -> Float
clampBoom minDist len allowed inside =
  let floorD = min (max 0.05 minDist) len
  in if inside then floorD else max floorD (min allowed len)

-- | One frame of the collision solve.  PURE: the FFI probe happens at the call
-- site and only its POD result arrives here, which is what makes the behaviour
-- testable without a live scene.
--
-- @len@ is the boom the user asked for (orbit distance including the upward
-- bias); the returned 'cwsBoom' is what the renderer should slide to.
{-# INLINE resolveBoom #-}
resolveBoom :: CameraWallKnobs -> Float -> Float -> CamProbe -> CamWallState -> CamWallState
resolveBoom k dt len probe s =
  let dtE     = max 0 (min dt 0.1)
      inside  = cwrOriginInside probe
      -- "Blocked" == the boom the user asked for crosses something solid.  This
      -- is also the break-through release test: the constraint comes back the
      -- moment the requested boom stops crossing the blocker.
      blocked = inside || cwrAllowed probe < len - clearEps
      target  = clampBoom (cwMinDistance k) len (cwrAllowed probe) inside
      floorD  = min (max 0.05 (cwMinDistance k)) len
      held    = max floorD (min len (cwsBoom s))
  in if cwsBroken s
       -- BROKEN THROUGH.  The requested boom is honoured in full, but it is
       -- reached on 'cwEaseOutTime' rather than in one frame: popping several
       -- metres through a wall in a single frame is exactly the jolt the owner
       -- asked us not to produce.  The constraint comes back once the requested
       -- boom has stopped crossing the blocker for 'releaseHold' seconds -- the
       -- same anti-flicker hold the ordinary release uses.
       then let clear' = if blocked then 0 else cwsClearHold s + dtE
            in s { cwsBoom = lagStep (cwEaseOutTime k) dtE held len
                 , cwsPinned = False, cwsClearHold = clear'
                 , cwsReleasing = False, cwsBroken = clear' < releaseHold }
       else
         let pullingIn = target < held - clearEps
             -- Hysteresis timer: it counts only frames on which the probe
             -- offers MORE room than the boom currently in use, and ANY other
             -- frame resets it to zero.  Parked against a wall, target == held
             -- every blocked frame, so a probe alternating blocked/clear can
             -- never accumulate 'releaseHold' and the camera does not breathe.
             hold' | target > held + clearEps = cwsClearHold s + dtE
                   | otherwise                = 0
             -- Latched release.  Starting one needs BOTH releaseSlack metres of
             -- new room and releaseHold seconds of it; once started it runs to
             -- completion, so the camera does not stall short of the requested
             -- boom.  A flickering probe never starts one.
             releasing
               | pullingIn      = False
               | cwsReleasing s = target > held + clearEps
               | otherwise      = target > held + releaseSlack && hold' >= releaseHold
             goal | pullingIn = target
                  | releasing = target
                  | otherwise = held
             tau  = if goal < held then cwPullInTime k else cwEaseOutTime k
             boom | goal < held - snapInDistance = goal   -- sudden wall: one frame
                  | otherwise                    = lagStep tau dtE held goal
         in s { cwsBoom      = max floorD (min len boom)
              , cwsPinned    = blocked
              , cwsClearHold = if releasing then 0 else hold'
              , cwsReleasing = releasing
              , cwsBroken    = False }

-- | Fold one frame of wheel input into the break-through accumulator.
--
-- @raw@ is the Win32 wheel delta accumulated this frame (120 units per notch,
-- POSITIVE when the wheel is pushed forward, which zooms IN -- see
-- @Viewer.Camera.updateCamera@).  Only outward notches taken while the boom is
-- pinned count, they must arrive within 'breakWindow' of one another, and
-- @cwBreakNotches@ of them flip 'cwsBroken'.  Any inward notch cancels the
-- accumulator AND re-engages the constraint, per the owner's spec.
{-# INLINE wheelBreakStep #-}
wheelBreakStep :: CameraWallKnobs -> Float -> Float -> CamWallState -> CamWallState
wheelBreakStep k dt raw s0 =
  let notches = negate raw / 120       -- positive == scrolled OUT
      -- Age is capped rather than free-running: it only ever has to answer
      -- "has the window lapsed", and an uncapped accumulator would drift over
      -- a long session.
      aged    = s0 { cwsNotchAge = min (2*breakWindow) (cwsNotchAge s0 + max 0 dt) }
      lapsed  = if cwsNotchAge aged > breakWindow
                  then aged { cwsNotches = 0 } else aged
  in if notches < -0.01
       then lapsed { cwsNotches = 0, cwsNotchAge = 0, cwsBroken = False }
     else if notches <= 0.01 then lapsed
     else if not (cwsPinned s0) || cwsBroken s0
       -- Zooming out in the clear (or already broken through) is ordinary zoom:
       -- it must not leave a primed accumulator behind for the next wall.
       then lapsed { cwsNotches = 0, cwsNotchAge = 0 }
     else
       let n = cwsNotches lapsed + notches
       in if n >= fromIntegral (cwBreakNotches k)
            then lapsed { cwsNotches = 0, cwsNotchAge = 0, cwsBroken = True }
            else lapsed { cwsNotches = n, cwsNotchAge = 0 }

-- ---------------------------------------------------------------- probe ----

data CamProbe = CamProbe
  { cwrAllowed :: !Float
  , cwrPoint :: !(Float,Float,Float), cwrNormal :: !(Float,Float,Float)
  , cwrLocalId :: !Word32, cwrHit :: !Bool, cwrOriginInside :: !Bool
  } deriving (Eq, Show)

-- | One sphere cast from the avatar focus to the requested eye, against the
-- draw-distance candidate set (avatars and phantoms excluded, engine side).
-- Explicit ABI offsets: Params=24\/align4, Result=36\/align4, flags last.
{-# INLINE probeCameraWall #-}
probeCameraWall :: (Float,Float,Float) -> (Float,Float,Float) -> CameraWallKnobs -> IO CamProbe
probeCameraWall (ax,ay,az) (bx,by,bz) k =
  withArray [ax,ay,az] $ \a -> withArray [bx,by,bz] $ \b ->
  allocaBytesAligned 24 4 $ \p -> allocaBytesAligned 36 4 $ \out -> do
    let radius = max radiusLo (cwProbeRadius k)
        buffer = max (cwBuffer k) (0.12-radius) -- near plane standoff invariant
        dx = bx-ax; dy = by-ay; dz = bz-az
        len = sqrt (dx*dx + dy*dy + dz*dz)
    pokeByteOff p 0 radius
    pokeByteOff p 4 (cwMinObstacle k)
    pokeByteOff p 8 buffer
    pokeByteOff p 12 sizeMetricLargest
    pokeByteOff p 16 (0 :: Word32)
    pokeByteOff p 20 probeFlagFirstOccluder
    ok <- sceneCameraProbe a b p out
    if ok == 0 then pure (CamProbe len (0,0,0) (0,0,0) 0 False False) else do
      allowed <- peekByteOff out 0
      point <- (,,) <$> peekByteOff out 4 <*> peekByteOff out 8 <*> peekByteOff out 12
      normal <- (,,) <$> peekByteOff out 16 <*> peekByteOff out 20 <*> peekByteOff out 24
      lid <- peekByteOff out 28
      hit <- peekByteOff out 32 :: IO Word8
      insideB <- peekByteOff out 33 :: IO Word8
      pure (CamProbe allowed point normal lid (hit /= 0) (insideB /= 0))

-- ------------------------------------------------------------------- UI ----

-- Widget ids.  A fresh 6140-6150 block: clear of the graphics sliders
-- (6001\/6002), of "Viewer.CameraDefaults" (6120-6125), of the retired
-- camera-wall sub-panel (6100-6110) and of the 6130 block reserved for the
-- Avatars panel.
widPanel, widEnabled, widRadius, widPullIn, widEaseOut, widNotches :: Word32
widAdvanced, widMinDist, widBuffer, widMinObstacle, widReset :: Word32
widPanel       = 6140
widEnabled     = 6141
widRadius      = 6142
widPullIn      = 6143
widEaseOut     = 6144
widNotches     = 6145
widAdvanced    = 6146
widMinDist     = 6147
widBuffer      = 6148
widMinObstacle = 6149
widReset       = 6150

-- | The Graphics-tab entry point: one "Collision Camera" button that opens the
-- panel, mirroring the sibling "Camera" button (2026-09-13 owner: a button that
-- opens its own panel, not a checkbox that expands in place).
{-# INLINE collisionCameraOpenButton #-}
collisionCameraOpenButton :: [UICmd]
collisionCameraOpenButton =
  [ Button widPanel "Collision Camera"
  , Tooltip "Open the Collision Camera panel: keep the camera out of walls. Esc closes it."
  ]

-- | Body of the "Collision Camera" panel.  The window begin\/end is emitted by
-- the caller (@Panels.renderCollisionCameraPanel@).
{-# INLINE collisionCameraPanelBody #-}
collisionCameraPanelBody :: CameraWallKnobs -> [UICmd]
collisionCameraPanelBody k =
  [ UIText "Collision camera"
  , Tooltip "Pulls the camera in when something comes between it and your avatar. Applies live and is saved."
  , Separator
  , Checkbox widEnabled "Enabled" (cwEnabled k)
  , Tooltip "Off = the camera passes through walls (the pre-2026-09 behaviour)."
  , SliderFloat widRadius "Camera size (m)" (cwProbeRadius k) radiusLo radiusHi
  , Tooltip "Radius of the sphere swept along the boom. Bigger keeps the view further off the wall."
  , SliderFloat widPullIn "Pull-in smoothing (s)" (cwPullInTime k) pullLo pullHi
  , Tooltip "How softly the camera moves IN. Keep it small; a big sudden block always snaps."
  , SliderFloat widEaseOut "Ease-out smoothing (s)" (cwEaseOutTime k) easeLo easeHi
  , Tooltip "How gently the camera drifts back out once the way is clear."
  , SliderFloat widNotches "Wheel break-through notches"
      (fromIntegral (cwBreakNotches k)) (fromIntegral notchLo) (fromIntegral notchHi)
  , Tooltip "While pinned against a wall, this many mouse-wheel notches OUT release the camera through it. Scroll back IN to re-engage."
  , Separator
  , Checkbox widAdvanced "Advanced" (cwAdvanced k)
  ] ++ (if not (cwAdvanced k) then [] else
  [ SliderFloat widMinDist "Minimum distance (m)" (cwMinDistance k) minDistLo minDistHi
  , Tooltip "Hard floor on the boom, so a tight corner can never flip the view to first person."
  , SliderFloat widBuffer "Wall standoff (m)" (cwBuffer k) bufferLo bufferHi
  , Tooltip "Extra clearance held off the blocking surface, so the near plane does not clip into it."
  , SliderFloat widMinObstacle "Ignore objects smaller than (m)" (cwMinObstacle k) obstacleLo obstacleHi
  , Tooltip "Objects whose LARGEST side is under this are not colliders: small clutter is ignored, a long thin railing is still a wall."
  ]) ++
  [ Separator
  , Button widReset "Reset to defaults"
  ]

-- | Pure fold of one UI event into the knobs (mirrors @handleCameraDefaultEvent@).
-- Everything is re-clamped, so a slider can never push a value out of range.
-- 'widPanel' is the open button and is routed to the panel toggle in Panels.hs,
-- not folded here.  Reset keeps the Advanced disclosure where the owner left it.
{-# INLINE handleCameraWallEvent #-}
handleCameraWallEvent :: UIEvent -> CameraWallKnobs -> CameraWallKnobs
handleCameraWallEvent e k = clampKnobs $ case e of
  CheckboxToggled 6141 b -> k { cwEnabled = b }
  CheckboxToggled 6146 b -> k { cwAdvanced = b }
  SliderChanged   6142 x -> k { cwProbeRadius = x }
  SliderChanged   6143 x -> k { cwPullInTime = x }
  SliderChanged   6144 x -> k { cwEaseOutTime = x }
  SliderChanged   6145 x -> k { cwBreakNotches = round (finiteClamp
                                 (fromIntegral notchLo) (fromIntegral notchHi) 6 x) }
  SliderChanged   6147 x -> k { cwMinDistance = x }
  SliderChanged   6148 x -> k { cwBuffer = x }
  SliderChanged   6149 x -> k { cwMinObstacle = x }
  ButtonClicked   6150   -> defaultCameraWallKnobs { cwAdvanced = cwAdvanced k }
  _ -> k

-- --------------------------------------------------------- persistence ----

{-# INLINE cameraWallConfigStamp #-}
cameraWallConfigStamp :: IO (Maybe UTCTime)
-- [CFG-STAT] the SAME safe stat as the watcher's ('Viewer.ConfigWatch.defaultStat'), so 'reloadDecision' compares
-- stamps from one code path; failure = Nothing, as before.
cameraWallConfigStamp = SF.getModificationTime "viewer_config.json"

-- Also used by Save Preferences / clean shutdown, so the debounce cannot lose
-- the last adjustment when the owner closes the viewer immediately after tuning.
-- [CONFIG-OWNER] 2026-11-06 (ALPHA MUST R1): no read, no write, no stat here (hs-render). The section goes into the
-- one in-memory config and the whole file is queued to the small-file writer (Viewer.ConfigOwner); the watcher's
-- later post of that write is recognised as ours by its bytes, so nothing re-stamps here.
{-# INLINE flushCameraWallConfig #-}
flushCameraWallConfig :: IORef CameraWallKnobs -> IORef (Maybe UTCTime) -> IO ()
flushCameraWallConfig ref dirtyRef = do
  pending <- readIORef dirtyRef
  when (pending /= Nothing) $ do
    k <- readIORef ref
    o <- getConfigOwner
    configUpdate o (\cfg -> cfg { vcCamera = configFromKnobs k })
    writeIORef dirtyRef Nothing

-- Called every ~60 frames. One live ref for startup, panel events, and JSON reload.
-- Panel writes debounce for 0.3s; external edits are read only with no pending UI edit.
-- Partial/invalid JSON during an editor save retains the live knobs and retries.
-- [CONFIG-WATCH] 2026-11-05: the hot-reload half no longer stats or reads the file here (hs-render): the
-- config-watch thread does, and posts only decodable bytes (Viewer.ConfigWatch; opt-out = the old inline path).
{-# INLINE cameraWallConfigTick #-}
cameraWallConfigTick :: IORef CameraWallKnobs -> IORef (Maybe UTCTime)
                     -> IORef (Maybe UTCTime) -> IO ()
cameraWallConfigTick ref stampRef dirtyRef = do
  dirty <- readIORef dirtyRef
  now <- getCurrentTime
  case dirty of
    Just changed | diffUTCTime now changed >= 0.3 ->
      flushCameraWallConfig ref dirtyRef
    Just _ -> pure ()
    Nothing -> do
      latest <- getConfigWatch >>= watchLatest
      old <- readIORef stampRef
      case reloadDecision old latest of
        Just post@(stamp, _) -> do
          -- [CONFIG-OWNER]: our own write landing reloads nothing; an external edit reloads from the owner's config
          ext <- getConfigOwner >>= \o -> configObserve o post
          mapM_ (\cfg -> writeIORef ref (knobsFromConfig (vcCamera cfg))) ext
          writeIORef stampRef (Just stamp)
        Nothing -> pure ()
