-- | Owner's perf-ladder camera wave (2026-09-10). Bench input only: enabled by
-- OPENGIRL_CAM_WAVE, absent/0 leaves normal camera control alone. FREE pure math,
-- applied on PIN_RENDER. Time is monotonic elapsed seconds, not measured FPS
-- integrated through a clamped dt. Both eye and focus translate along a fixed
-- axis, so passing the focus cannot reverse the view or cause a singularity.
--
-- ============================================================================
-- ⛔ AXIS CHANGED 2026-09-14 (owner, voice, 2026-09-13 21:31 ET, watching a live
--    bench leg): *"change that test harness. It's on like a 45 degree angle and
--    spending half of its time below the ground level and too high in the sky.
--    Have it traverse the ground plane in parallel."*
--
-- THIS MODULE'S DRIVER IS THE ONE HE WATCHED. The pre-09-14 axis was the
-- anchored camera's BOOM direction — @normalize(cos·cos·d, −sin(pitch)·d −
-- bias, cos·sin·d)@ — which carries the anchor pitch's full vertical component.
-- At the ledger's @30:5@ (30 m amplitude) and a third-person anchor pitch near
-- 30°, the rig's vertical excursion is ~±15 m about the anchor: exactly "45
-- degree angle, half its time below the ground and too high in the sky", every
-- five seconds, for the whole leg.
--
-- The DEFAULT axis is now @ground@: the SAME view heading PROJECTED TO THE
-- GROUND PLANE, with the eye held at a fixed height above the local ground
-- (Viewer.Terrain.terrainHeightAtSL, floored at the crowd's standing plane).
-- Amplitude, period, monotonic clock, frozen orientation and the 6\/7 direction
-- codes are all unchanged — the wave still translates the rig the same distance
-- at the same rate, it just does it level.
--
-- ⚠ **BASELINES TAKEN WITH THE @axis@ SWEEP ARE NOT COMPARABLE TO @ground@
-- LEGS.** A different camera path is a different visible set. The old sweep is
-- still reachable, unchanged, as mode @axis@ (3rd env field).
--
-- NOTE ON YAW: this driver deliberately has NO yaw sweep — orientation is
-- frozen at the anchor so an equal-load A\/B sees the identical content
-- sequence in both arms. That property is preserved; the frustum churn here is
-- translational by design, and Viewer.CamStress is the driver that sweeps yaw.
-- ============================================================================
module Viewer.CamWave
  ( CamWave(..)
  , WaveAxis(..)
  , waveAxisName
  , mkCamWave
  , waveOffset
  , waveDirection
  ) where

data CamWave = CamWave
  { waveAmplitude :: !Double
  , wavePeriod    :: !Double
  , waveAxis      :: !WaveAxis
  } deriving (Eq, Show)

-- | Which line the rig slides along.
data WaveAxis
  = WaveGround  -- ^ DEFAULT (2026-09-14). The anchor heading projected to the
                --   ground plane; eye height pinned above the local ground.
  | WaveViewAxis -- ^ The frozen pre-09-14 boom-direction sweep, kept for A\/B
                 --   against the pre-09-14 corpus. Dives and climbs.
  deriving (Eq, Show)

{-# INLINE waveAxisName #-}
waveAxisName :: WaveAxis -> String
waveAxisName WaveGround   = "ground-parallel"
waveAxisName WaveViewAxis = "view-axis(frozen-2026-09-10)"

-- | Parse @OPENGIRL_CAM_WAVE@: @\<amplitude_m\>:\<period_s\>[:\<axis\>]@.
--
-- The two-field form is unchanged and still parses identically, so every
-- existing recipe keeps working; the 3rd field is new and defaults to @ground@.
-- Axis spellings: @ground@ \/ @g@ \/ @1@, and @axis@ \/ @view@ \/ @a@ \/ @0@.
-- An unrecognized axis is 'WaveGround', because a typo must not silently select
-- the sweep we were told to stop using.
{-# INLINE mkCamWave #-}
mkCamWave :: Maybe String -> Maybe CamWave
mkCamWave Nothing = Nothing
mkCamWave (Just "0") = Nothing
mkCamWave (Just "") = Just (CamWave 30 5 WaveGround)
mkCamWave (Just "1") = Just (CamWave 30 5 WaveGround)
mkCamWave (Just raw) =
  case break (== ':') raw of
    (a, ':':rest) ->
      let (p, rest2) = break (== ':') rest
          ax = parseAxis (drop 1 rest2)
      in case (reads a, reads p) of
           ([(am, "")], [(ps, "")])
             | am > 0 && ps > 0 && not (isNaN am || isInfinite am || isNaN ps || isInfinite ps)
             -> Just (CamWave am ps ax)
           _ -> Nothing
    _ -> Nothing

{-# INLINE parseAxis #-}
parseAxis :: String -> WaveAxis
parseAxis s = case map lowerA s of
  "axis" -> WaveViewAxis
  "view" -> WaveViewAxis
  "a"    -> WaveViewAxis
  "0"    -> WaveViewAxis
  _      -> WaveGround

{-# INLINE lowerA #-}
lowerA :: Char -> Char
lowerA c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

{-# INLINE waveOffset #-}
waveOffset :: CamWave -> Double -> Float
waveOffset (CamWave amplitude period _) seconds =
  realToFrac (amplitude * sin (2*pi*seconds/period))

-- | Direction disambiguates identical positions on outgoing/return sweeps in
-- the equal-load comparison. 6/7 are reserved CSV camera harness segment codes.
{-# INLINE waveDirection #-}
waveDirection :: CamWave -> Double -> Int
waveDirection (CamWave _ period _) seconds = if cos (2*pi*seconds/period) >= 0 then 6 else 7
