{-# LANGUAGE BangPatterns #-}
-- | Viewer.CamStress — seeded erratic-camera stress driver for replay legs.
--
-- ============================================================================
-- ⛔ HARNESS CHANGED 2026-09-14 (owner, voice, 2026-09-13 21:31 ET, watching a
--    live bench leg): *"change that test harness. It's on like a 45 degree
--    angle and spending half of its time below the ground level and too high in
--    the sky. Have it traverse the ground plane in parallel."*
--
-- The DEFAULT mode is now @ground@, and it changes exactly ONE thing: the eye's
-- HEIGHT. The horizontal path, the yaw spin\/flick\/pause schedule, the pitch and
-- the orbit distance are all the frozen bench's own — @camPanX@ and @camPanZ@
-- are computed by the same expression they always were.
--
--   * old @orbit@ mode  — the 20 m\/1 Hz dolly slams the rig 40 m peak-to-peak
--     along the view heading while the eye rides the REPLAYED AVATAR'S height.
--     Over varying ground, or an avatar that is flying, or a venue built on a
--     platform, that is "half its time underground, half in the sky".
--   * new @ground@ mode — same horizontal path; the eye's height is SOLVED
--     absolutely against the local ground (@ground + eyeM@) and the vertical pan
--     is whatever makes the rig's eye land there. The height no longer inherits
--     anything from the avatar.
--
-- A third mode, @figure8@, traverses the region on a seeded lemniscate at the
-- same fixed height. It covers far more ground and is the right tool for a
-- coverage sweep, but it is NOT the default: measured on TestVenue it takes 33 % less
-- of the candidate set into frustum, because it is not heading-coupled. See the
-- note on 'CamMode'.
--
-- ⚠ **BASELINES TAKEN WITH @orbit@ ARE NOT COMPARABLE TO LEGS ON @ground@.**
-- Different camera path ⇒ different visible set ⇒ different frame times. The
-- old path is still reachable, byte-for-byte, as mode @orbit@ (4th env field),
-- and its determinism witness is unchanged — see below.
-- ============================================================================
--
-- ============================================================================
-- ⭐ CANONICAL FRUSTUM-STRESS BENCHMARK (owner-declared, voice, 2026-09-02).
--    (Describes mode @orbit@, which is now the NON-default A\/B arm.)
-- ============================================================================
-- The owner watched THIS movement live and ruled it the reference brutal-stress
-- case for the 5→60 fps frustum-CPU arc: *"this is spectacularly brutal, this
-- is beautiful, save it."* The movement below is FROZEN — do NOT tune the yaw
-- rate, the dolly rate, or the level/no-pitch constraint. Every rung of the
-- 5→60 work iterates against THIS bench.
--
-- EXACT, BYTE-REPRODUCIBLE CONFIG:
--   env  : OPENGIRL_CAM_STRESS=20260902:20:1   (seed=20260902, dolly=20 m, 1.0 Hz)
--   base : OPENGIRL_AUTO_ORBIT unset ⇒ 45 deg/s default = 1.5 deg/frame @30fps nominal
--   path : LEVEL — pitch CONSTANT (8°), orbit distance CONSTANT (3 m);
--          motion is yaw (spin/flick/pause) + a horizontal focus-pan dolly ONLY.
--          NO pitch drift, NO orbit-zoom (owner constraint 2026-09-02).
--   pair : capture  TestVenue_pbr_eep_20260902_204259.nrpcap  (PBR+EEP, ~51 av, TestVenue)
--   witness: camPathChecksum 6000 = 6260371210282773528
--            (printed at startup; any future build MUST reproduce this exact
--             value or the canonical movement has drifted — that is a failure).
-- Frame-indexed (not wall-clock): the path per FRAME is fixed, so two runs
-- traverse the identical camera path and a frame-time delta is never an artifact
-- of the two arms having looked at different things. See rung-1 result doc
-- C:\millinbox\_FRUSTUM_RUNG1_2026-09-02.md.
-- ============================================================================
--
-- MISSION 45 (owner directive 2026-08-24): before the job system, intentionally
-- create WORSE 0.1 % lows. Bench legs today either sit static or spin at a
-- constant rate; humans do neither. This module produces a camera path that
-- moves \"kind of like a person would be doing\" — variable-rate spins, direction
-- reversals, brief pauses, and zoom in\/out punches — and it produces the SAME
-- path every time for a given seed, so two runs are comparable frame-for-frame.
--
-- == Classification: BENCH TOOLING, opt-IN. This is the correct polarity.
--
-- The project's standing law is FEATURES SHIP DEFAULT-ON (CLAUDE.md). This is
-- not a feature. It is a replay-leg /input driver/: a test harness whose entire
-- purpose is to make the measured subject worse. Shipping it default-on would
-- degrade every normal run and silently corrupt every baseline in the corpus.
-- A harness that both arms of a comparison carry identically is not a harness.
--
-- So: @OPENGIRL_CAM_STRESS=\<seed\>@ arms it; absent (or @0@) is TODAY'S
-- BEHAVIOR EXACTLY — not \"approximately\", not \"a cheap branch that rounds to
-- the same thing\". Bar 3 of the mission is an A\/A on that claim, and the code
-- path is structured so it is checkable by reading it: when 'mkCamStress'
-- returns 'Nothing', the frame-path call site takes the pre-existing
-- @OPENGIRL_AUTO_ORBIT@ branch verbatim and this module contributes nothing.
--
-- == PIN class
--
-- @FREE@ / @PIN_RENDER@ by residence. The driver is a pure function evaluated
-- on @hs-render@ inside the existing camera-update block, immediately after
-- 'Viewer.Camera.updateCamera' and before the pan accumulation — the same
-- position the auto-orbit yaw advance already occupies. It writes @cameraRef@,
-- which is render-thread state. NO new thread, NO new forcer domain, NO new
-- @queryPerformanceCounter@ read, @pinnedMs@ untouched, @SE_max@ unchanged.
--
-- == Why the path is indexed by FRAME and not by wall-clock time
--
-- The existing auto-orbit advances @camYaw@ by @deg\/sec * dtClamped@. That is
-- not reproducible: @dt@ is the previous frame's duration, so the camera path
-- depends on the frame times it is supposed to be measuring. Worse, it is a
-- positive feedback loop — a slow frame produces a larger yaw step, which
-- churns more of the visible set, which produces another slow frame. A stress
-- harness built that way would amplify its own noise and could never satisfy a
-- determinism bar.
--
-- This driver is therefore a pure function of @(seed, frameIndex)@. The
-- consequence is explicit and must be stated in any report that uses it: the
-- angular rate in /degrees per second/ varies with the achieved frame rate,
-- while the path in /degrees per frame/ is fixed. For a benchmark that is the
-- right trade — both arms traverse the identical camera path, so a frame-time
-- difference cannot be an artifact of the two arms having looked at different
-- things.
--
-- The schedule is calibrated in deg\/frame against a nominal 30 fps, so the
-- mission's \"~45°\/s-class\" base rate is 1.5 deg\/frame.
--
-- == Determinism, stated precisely
--
-- Camera state is a pure function of (seed, frame index). Two runs of the same
-- seed agree exactly on every frame index that both runs reached. Replay legs
-- ended by wall-clock (@--replay-duration-seconds@) reach different frame
-- counts, so the comparison is over the common prefix — which is what
-- 'camPathChecksum' certifies at a fixed frame count, independent of any leg.
--
-- == Layering (\"extend, don't fork\")
--
-- The base spin rate is taken from @OPENGIRL_AUTO_ORBIT@ when that is set, so
-- an existing recipe's orbit rate becomes this driver's MEAN rate and the two
-- knobs compose instead of competing. When @OPENGIRL_AUTO_ORBIT@ is unset the
-- base is 45 deg\/s. The driver writes the same @camYaw@ \/ @camPitch@ \/
-- @camDist@ fields real mouse input writes, so every downstream consumer
-- (frustum cull, LOD, residency, eviction) sees ordinary camera state and no
-- side path exists. Same principle as 'Viewer.ReplayMotion.synthMotionInput'
-- writing the real @inputRef@.
--
-- == GHC INLINE discipline
--
-- Every exported function carries @{-# INLINE #-}@ (CLAUDE.md module-extraction
-- rule).
module Viewer.CamStress
  ( -- * Configuration
    CamStress(..)
  , mkCamStress
  , CamMode(..)
  , camModeName
  , parseCamMode
  , camStressModeError
  , nominalFPS
    -- * Schedule
  , Seg(..)
  , SegKind(..)
  , segKindCode
  , segKindName
    -- * Sampling
  , CamSample(..)
  , camSampleIdle
  , camStressAt
    -- * Determinism witness
  , camPathChecksum
  ) where

import Data.Bits (xor, shiftR, (.&.))
import Data.Char (isDigit)
import Data.Word (Word64)

-- ---------------------------------------------------------------------------
-- splitmix64 — the whole PRNG, 8 lines, no dependencies
-- ---------------------------------------------------------------------------

-- Deliberately NOT @System.Random@: a bench harness's reproducibility must not
-- depend on a library's generator staying bit-stable across versions. splitmix64
-- is fixed-width 'Word64' arithmetic, so the sequence is identical on every
-- machine in the fleet and will still be identical next year.
{-# INLINE smNext #-}
smNext :: Word64 -> (Word64, Word64)
smNext !s0 =
  let !s1 = s0 + 0x9E3779B97F4A7C15
      !z1 = (s1 `xor` (s1 `shiftR` 30)) * 0xBF58476D1CE4E5B9
      !z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
      !z3 = z2 `xor` (z2 `shiftR` 31)
  in (z3, s1)

-- | Uniform 'Float' in @[lo, hi)@ from one draw.
--
-- Uses the TOP 24 bits: @Word64 -> Float@ of a value below @2^24@ is exact, so
-- the same draw yields the same 'Float' bit pattern everywhere. Taking the low
-- bits instead would round.
{-# INLINE uf #-}
uf :: Word64 -> Float -> Float -> Float
uf !w !lo !hi = lo + (hi - lo) * (fromIntegral (w `shiftR` 40) / 16777216.0)

{-# INLINE ui #-}
ui :: Word64 -> Int -> Int -> Int
ui !w !lo !hi = lo + fromIntegral ((w `shiftR` 40) `mod` fromIntegral (max 1 (hi - lo + 1)))

-- ---------------------------------------------------------------------------
-- Segments
-- ---------------------------------------------------------------------------

-- | What the camera is doing during a segment. The per-frame CSV carries the
-- code (see 'segKindCode') so the analyzer can attribute a 0.1 %-low frame to
-- the motion that was happening when it landed — which is the difference
-- between \"erratic movement is expensive\" and \"zoom-out punches are
-- expensive and spins are free\".
data SegKind
  = SegSpin      -- ^ Sustained yaw sweep at a drawn multiple of the base rate.
  | SegFlick     -- ^ Short, fast burst — the snap-turn a person makes.
  | SegPause     -- ^ Camera holds still. Residency gets a moment to catch up.
  | SegZoomIn    -- ^ Orbit distance pulls in while yaw continues slowly.
  | SegZoomOut   -- ^ Orbit distance pushes out. The frustum gains scene.
  deriving (Eq, Show)

{-# INLINE segKindCode #-}
segKindCode :: SegKind -> Int
segKindCode k = case k of
  SegSpin -> 1; SegFlick -> 2; SegPause -> 3; SegZoomIn -> 4; SegZoomOut -> 5

{-# INLINE segKindName #-}
segKindName :: Int -> String
segKindName c = case c of
  0 -> "off"; 1 -> "spin"; 2 -> "flick"; 3 -> "pause"
  4 -> "zoomIn"; 5 -> "zoomOut"; _ -> "?"

-- | One constant-rate stretch of the path. Camera state inside a segment is
-- affine in @frame - sgStart@, so sampling is O(1) once the segment is found
-- and the whole schedule is exactly reconstructible from the seed alone.
data Seg = Seg
  { sgStart   :: !Int
  , sgLen     :: !Int
  , sgKind    :: !SegKind
  , sgYaw0    :: !Float   -- ^ degrees at @sgStart@
  , sgYawRate :: !Float   -- ^ degrees per frame (signed)
  , sgPit0    :: !Float
  , sgPitRate :: !Float
  , sgDst0    :: !Float   -- ^ orbit distance, meters
  , sgDstRate :: !Float   -- ^ meters per frame
  } deriving (Show)

-- | An armed stress driver. Holds the schedule as a lazy infinite list so it is
-- built once and shared: the caller keeps the un-consumed suffix, making
-- per-frame lookup O(1) amortized.
data CamStress = CamStress
  { csSeed     :: !Word64
  , csBaseDegS :: !Float   -- ^ base rate in deg\/sec, as configured
  , csBaseRate :: !Float   -- ^ base rate in deg\/frame (deg\/sec \/ 30)
  , csDollyAmp :: !Float   -- ^ dolly amplitude in METERS; 0 = no dolly
  , csDollyHz  :: !Float   -- ^ dolly frequency in Hz against the 30 fps nominal
  , csDollyPh0 :: !Float   -- ^ seeded initial phase, radians
  , csMode     :: !CamMode -- ^ which path shape (2026-09-14)
  , csEyeM     :: !Float   -- ^ 'CamGround': eye height above local ground, m
  , csPathR    :: !Float   -- ^ 'CamGround': figure-8 long half-axis, m
  , csPathHz   :: !Float   -- ^ 'CamGround': laps per nominal second
  , csPathRot  :: !Float   -- ^ 'CamGround': seeded heading of the long axis, rad
  , csSegments :: [Seg]
  }

-- | Which camera path the driver walks.
--
-- The distinction is ONLY about where the eye is placed; both modes share the
-- identical seeded yaw schedule (same PRNG draws, same segment list), because
-- the yaw schedule is the frustum churn and the bench's whole point is to hold
-- that constant while the eye stops going underground.
data CamMode
  = CamGround   -- ^ DEFAULT (owner ruling 2026-09-13). The frozen dolly's own
                --   horizontal path — byte-identical @camPanX@\/@camPanZ@ — with
                --   the eye's HEIGHT solved against the local ground instead of
                --   inherited from the replayed avatar. The minimum change that
                --   satisfies the ruling; see the measured note below.
  | CamFigure8  -- ^ Region-crossing seeded figure-8 at a fixed height. Covers
                --   far more ground, but MEASURED 33 % lower frustum acceptance
                --   — see below. Opt-in, for coverage rather than for stress.
  | CamOrbit    -- ^ The frozen 2026-09-02 orbit+dolly path, byte-for-byte.
                --   Kept reachable for A\/B against the pre-09-14 corpus.
  deriving (Eq, Show)

-- $measured
--
-- WHY THE DEFAULT IS THE DOLLY PATH AND NOT THE FIGURE-8 (TestVenue, three rounds).
--
-- The figure-8 was the first design and the bench refused it. Against the frozen
-- orbit arm, with @scNearbyN@ IDENTICAL (17,055 vs 17,082 — same candidate set)
-- and a SMALLER eye excursion, per-frame frustum acceptance was 31.7 % vs
-- 46.6 %, and churn 416 vs 698.
--
-- Two hypotheses were tested and ONE WAS WRONG, which is why this note exists.
-- Hypothesis 1, footprint: shrinking the figure-8 from @R=2A@ to @R=A@ moved
-- churn 362 -> 420 and left acceptance flat. Hypothesis 2, framing: pitch 0 -> 8
-- moved acceptance 31.6 % -> 31.7 %. **Falsified.** The commit that made that
-- pitch change asserted it as the cause; the confirmation leg refuted it.
--
-- The actual difference is that the dolly is HEADING-COUPLED — it translates
-- along the very axis the camera is looking down, so the crowd stays in frame by
-- construction as the rig punches through it — while a figure-8 translates
-- independently of a yaw schedule that is sweeping all the while, so the camera
-- spends much of each lap standing off-centre looking outward at the venue edge.
-- Heading-coupling is not incidental to the frozen bench; it IS the frozen
-- bench. So ground mode keeps it and changes only the height, which was the only
-- thing the owner's ruling was ever about.

{-# INLINE camModeName #-}
camModeName :: CamMode -> String
camModeName CamGround  = "ground-parallel(dolly-path,height-solved)"
camModeName CamFigure8 = "ground-figure8(region-traversal)"
camModeName CamOrbit   = "orbit-dolly(frozen-2026-09-02)"

-- | The nominal frame rate the whole module calibrates against. The path is
-- frame-indexed, not time-indexed (see the haddock above); this constant is
-- what turns an author's \"deg\/sec\" or \"Hz\" into deg\/frame.
{-# INLINE nominalFPS #-}
nominalFPS :: Float
nominalFPS = 30.0

-- | Arc length of a Gerono lemniscate @(R sin t, (R\/2) sin 2t)@ divided by its
-- long half-axis @R@: @int_0^2pi sqrt(cos^2 t + cos^2 2t) dt ~= 5.84@.
--
-- Named rather than inlined as a magic number because it is the ONLY thing
-- standing between the figure-8's footprint and its speed: change the path
-- shape and this constant is what must change with it.
{-# INLINE geronoArcFactor #-}
geronoArcFactor :: Float
geronoArcFactor = 5.84

-- | Parse @OPENGIRL_CAM_STRESS@. 'Nothing' = not armed = today's behavior.
--
-- Grammar: @\<seed\>[:\<speed\>[:\<hz\>[:\<mode\>]]]@ — the 2026-09-02 three-field
-- form is unchanged and still parses identically, so every existing recipe
-- keeps working; the 4th field is new and defaults to @ground@.
--
-- @
-- OPENGIRL_CAM_STRESS=20260845            ground-parallel, no translation
-- OPENGIRL_CAM_STRESS=20260902:20:1       ground-parallel figure-8  (DEFAULT)
-- OPENGIRL_CAM_STRESS=20260902:20:1:ground  same, spelled out
-- OPENGIRL_CAM_STRESS=20260902:20:1:orbit   the FROZEN pre-09-14 orbit+dolly
-- @
--
-- What fields 2 and 3 mean per mode — chosen so the canonical @20:1@ string
-- produces the SAME MEAN TRANSLATION SPEED it always did, and a report can say
-- "the rig still sweeps ~80 m\/s, it just does it level":
--
-- * @orbit@:  field 2 = dolly amplitude (m), field 3 = dolly frequency (Hz).
--   Mean rig speed over a wave is @4·A·f@ = 80 m\/s at @20:1@.
-- * @ground@: field 2 is the figure-8's long half-axis @R = A@ — the SAME
--   spatial excursion the dolly had (±A), so the rig covers the same ground and
--   does not wander off a sky-platform venue — and field 3 sets the lap rate,
--   @lapHz = 4·A·f \/ (5.84·R)@, which is exactly the rate that reproduces the
--   dolly's @4·A·f@ mean speed over a lemniscate's @≈5.84·R@ arc. At @20:1@
--   that is a 40 m × 20 m box lapped every 1.46 s at 80 m\/s. Footprint and
--   speed are independent knobs and both are matched BY CONSTRUCTION, not by
--   coincidence, so the translational residency stress is preserved.
--
-- Mode spellings: @ground@ \/ @g@ \/ @1@, and @orbit@ \/ @o@ \/ @0@. Anything
-- else in field 4 is 'CamGround' (the default), because an unrecognized mode
-- must not silently select the path we were told to stop using.
--
-- Amplitude and frequency live in the ENV, not in the binary, so a recipe can
-- sweep dolly variants without a rebuild — a rebuild of this tree is ~20
-- minutes and a variant sweep that costs one is a variant sweep nobody runs.
--
-- @0@, empty, and unparseable seeds all mean OFF. An unparseable seed must not
-- silently arm a run with a default path: the resulting CSV would be
-- indistinguishable from a legitimate one. A malformed dolly field is likewise
-- treated as absent (no dolly) rather than defaulted to something arbitrary.
--
-- @baseDegSec@ is the mean spin rate, normally @OPENGIRL_AUTO_ORBIT@'s value
-- (or 45 when that is unset).
{-# INLINE mkCamStress #-}
mkCamStress :: Maybe String -> Float -> Float -> Maybe CamStress
mkCamStress mraw baseDegSec eyeM = case mraw of
  Nothing  -> Nothing
  Just raw ->
    let clean = filter (not . (`elem` " \t\r\n")) raw
        (sSeed, rest1) = break (== ':') clean
        (sAmp,  rest2) = break (== ':') (drop 1 rest1)
        (sHz,   rest3) = break (== ':') (drop 1 rest2)
        sMode          = drop 1 rest3
    in if null sSeed || not (all isDigit sSeed) || all (== '0') sSeed
         then Nothing
         else
           let seed = read sSeed :: Integer
               w    = fromIntegral (seed .&. 0xFFFFFFFFFFFFFFFF) :: Word64
               -- Nominal 30 fps: deg/sec -> deg/frame. See the haddock on why
               -- the path is frame-indexed and not time-indexed.
               base = max 0.05 (abs baseDegSec / nominalFPS)
               -- Mix the seed once so adjacent seeds (1, 2, 3 ...) give
               -- unrelated paths rather than near-identical ones.
               (st0, stD) = smNext (w + 0x243F6A8885A308D3)
               (wPh, stP) = smNext stD
               -- 2026-09-14: the figure-8's heading is drawn from stP, i.e. from
               -- the branch of the stream that the SEGMENT schedule never
               -- touches (buildSegs is seeded from st0, drawn before this). So
               -- adding it does NOT perturb the yaw path, and the orbit arm's
               -- frozen checksum is preserved by construction, not by luck.
               (wRot, _)  = smNext stP
               amp = case readFloat sAmp of { Just v | v > 0 -> min 60 (abs v); _ -> 0 }
               hz  = case readFloat sHz  of { Just v | v > 0 -> min 15 (abs v); _ -> 1.0 }
               mode = maybe CamGround id (parseCamMode sMode)
               -- Seeded initial phase: two seeds do not start the wave at the
               -- same place, so a dolly-attributed finding cannot be an artifact
               -- of one particular alignment between wave and schedule.
               ph0 = uf wPh 0 (2 * pi)
               -- Ground mode geometry. MEASURED CORRECTION 2026-09-14: the
               -- first cut used R = 2*amp, and the TestVenue A/B said no —
               -- meanVisible fell 7,980 -> 5,634 because an 80 m long axis
               -- carries the rig off the edge of a SKY-PLATFORM venue into
               -- empty air, where a bench measures nothing. The frozen dolly's
               -- own spatial excursion is +/-amp, so that is the footprint the
               -- figure-8 gets: R = amp. amp=0 (no field 2) means "spin in
               -- place", which is a legitimate configuration.
               pathR = if amp > 0 then min 110 amp else 0
               -- ...and the LAP RATE then carries the speed match, instead of
               -- the footprint carrying it. Mean rig speed of the orbit arm's
               -- dolly is 4*A*f; a Gerono lemniscate of long half-axis R has
               -- arc length ~5.84*R, so laps/s = 4*A*f / (5.84*R) reproduces
               -- that speed for ANY footprint. Footprint and speed are now
               -- independent knobs, which is why this survives a future R edit.
               pathHz = if pathR > 0 then (4 * amp * hz) / (geronoArcFactor * pathR) else 0
           in Just CamStress
                { csSeed     = w
                , csBaseDegS = abs baseDegSec
                , csBaseRate = base
                , csDollyAmp = amp
                , csDollyHz  = hz
                , csDollyPh0 = ph0
                , csMode     = mode
                , csEyeM     = eyeM
                , csPathR    = pathR
                , csPathHz   = pathHz
                , csPathRot  = uf wRot 0 (2 * pi)
                -- Initial state: yaw 0, dist 3 m (the Camera.hs default),
                -- turning positive. PITCH is the mode's one schedule
                -- difference: 8 deg for the frozen orbit path (slightly above
                -- the avatar, the default third-person framing), 0 deg for
                -- ground mode, where "level" is the whole point.
                , csSegments = buildSegs base st0 0 0 (initPitch mode) 3.0 1
                }

-- | Starting pitch, held constant for the whole run in both modes.
--
-- MEASURED CORRECTION 2026-09-14: ground mode first shipped at 0° — "level" —
-- and the TestVenue A/B said no. With the candidate set IDENTICAL between arms
-- (@scNearbyN@ 17,062 vs 17,089) and a SMALLER footprint, frustum acceptance
-- fell from 46.7 % to 31.6 %: at a skybox venue a level camera aims a third of
-- its frustum at empty air above the floor, while the frozen bench's 8° looks
-- at the floor the crowd is standing on. Churn followed it down, 692 -> 420.
--
-- So ground mode keeps the frozen bench's own framing. "Ground-parallel"
-- constrains the camera's MOTION — which is now exactly horizontal, at a fixed
-- height above the ground, which is what the owner asked for — not its aim, and
-- sharing the framing is also what keeps the two arms comparable.
-- All three modes share it, so this is deliberately a catch-all rather than
-- three clauses: adding a fourth mode must not be able to make this partial
-- again. The 2026-09-14 crash was exactly that — 'CamFigure8' was added and an
-- edit meant to collapse these clauses silently did not apply, so every
-- @:figure8@ leg died on a PatternMatchFail eight seconds after launch.
{-# INLINE initPitch #-}
initPitch :: CamMode -> Float
initPitch _ = 8

{-# INLINE lowerA #-}
lowerA :: Char -> Char
lowerA c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

-- | The mode field's spellings. 'Nothing' = this is not the name of any mode.
--
-- Absent (the empty field) is 'CamGround', because the three-field form is the
-- canonical recipe and must keep working. But a field that is PRESENT and
-- unrecognized is an error, not a default — see 'camStressModeError'.
{-# INLINE parseCamMode #-}
parseCamMode :: String -> Maybe CamMode
parseCamMode s = case map lowerA s of
  ""        -> Just CamGround
  "ground"  -> Just CamGround
  "g"       -> Just CamGround
  "1"       -> Just CamGround
  "figure8" -> Just CamFigure8
  "fig8"    -> Just CamFigure8
  "f8"      -> Just CamFigure8
  "8"       -> Just CamFigure8
  "orbit"   -> Just CamOrbit
  "o"       -> Just CamOrbit
  "0"       -> Just CamOrbit
  _         -> Nothing

-- | @Just msg@ when @OPENGIRL_CAM_STRESS@'s 4th field names something that is
-- not a mode. The caller refuses the launch with it.
--
-- WHY THIS EXISTS (2026-09-14, and it cost a bench leg to learn): an earlier
-- cut of this parser was missing the @figure8@ cases entirely, so a leg launched
-- with @...:figure8@ ran in @ground@ mode and produced numbers that looked
-- perfectly reasonable — same churn, same acceptance, same everything, because
-- it WAS the other mode. Nothing failed. The only reason it was caught is that
-- the startup banner prints what was APPLIED rather than what was asked for, and
-- somebody read it.
--
-- A mode name that silently selects a different mode is the worst kind of bench
-- bug: it does not produce a wrong answer, it produces a right answer to a
-- question nobody asked. Same family as this module's rule that an unparseable
-- seed must not silently arm a run. So an unrecognized mode now REFUSES.
{-# INLINE camStressModeError #-}
camStressModeError :: Maybe String -> Maybe String
camStressModeError Nothing = Nothing
camStressModeError (Just raw) =
  let clean     = filter (not . (`elem` " \t\r\n")) raw
      (_, r1)   = break (== ':') clean
      (_, r2)   = break (== ':') (drop 1 r1)
      (_, r3)   = break (== ':') (drop 1 r2)
      sMode     = drop 1 r3
  in case parseCamMode sMode of
       Just _  -> Nothing
       Nothing -> Just ("Invalid OPENGIRL_CAM_STRESS mode field " ++ show sMode
                        ++ "; expected ground | figure8 | orbit"
                        ++ " (grammar: <seed>[:<speed>[:<hz>[:<mode>]]])")

-- | Lenient decimal parse for the env's dolly fields. 'Nothing' on anything
-- that is not a complete number, so a typo disarms the dolly loudly (the
-- startup banner prints what was actually applied) rather than half-applying.
{-# INLINE readFloat #-}
readFloat :: String -> Maybe Float
readFloat s = case reads s :: [(Float, String)] of
  [(v, "")] -> Just v
  _         -> Nothing

-- | Generate the schedule. Carries the PRNG state, the frame cursor, and the
-- camera state at the segment boundary, so every segment starts exactly where
-- its predecessor ended — the path is continuous, which matters because a
-- teleporting camera would produce residency spikes that no human could cause.
buildSegs :: Float -> Word64 -> Int -> Float -> Float -> Float -> Float -> [Seg]
buildSegs !base !st !f !yaw !pit !dst !sgn = seg : rest
  where
    (wKind, st1) = smNext st
    (wLen,  st2) = smNext st1
    (wMag,  st3) = smNext st2
    (wRev,  st4) = smNext st3
    (wPit,  st5) = smNext st4
    (wDst,  st6) = smNext st5

    -- OWNER REFINEMENT (2026-09-02): the BRUTALIZE profile is yaw + dolly ONLY.
    -- Zoom (orbit-radius) segments are removed — forward/back motion comes from
    -- the DOLLY wave (a horizontal focus pan), which translates the frustum
    -- through the scene without touching the orbit distance. The freed
    -- probability mass goes to spin/flick, so almost every frame carries a large
    -- yaw step (maximal cull + feed-rebuild churn). SegZoomIn/SegZoomOut are
    -- never generated now (the enum + CSV codes stay for back-compat).
    pk = uf wKind 0 1
    kind | pk < 0.64 = SegSpin
         | pk < 0.90 = SegFlick
         | otherwise = SegPause

    -- Direction reversals. A person changes which way they are turning far more
    -- often than a constant orbit ever does; this is one of the two mechanisms
    -- (with pauses) that makes the visible-set delta bursty instead of smooth.
    sgn' | kind == SegPause          = sgn
         | uf wRev 0 1 < 0.45        = negate sgn
         | otherwise                 = sgn

    len = case kind of
      SegSpin    -> ui wLen 35 145
      SegFlick   -> ui wLen  4  14
      SegPause   -> ui wLen  6  32
      SegZoomIn  -> ui wLen 14  46
      SegZoomOut -> ui wLen 14  46
    lenF = fromIntegral len :: Float

    yawRate = case kind of
      SegSpin    -> sgn' * base * uf wMag 0.55 1.90
      SegFlick   -> sgn' * base * uf wMag 2.40 4.60
      SegPause   -> 0
      SegZoomIn  -> sgn' * base * uf wMag 0.15 0.70
      SegZoomOut -> sgn' * base * uf wMag 0.15 0.70

    -- Pitch handling (HISTORY — superseded by the OWNER CONSTRAINT below, which
    -- pins it constant; kept because the underground-eye reasoning still explains
    -- WHY a level camera is the right stress model, not a lazy one):
    --
    -- RANGE WAS [1, 38] AND THE LOWER BOUND WAS LOAD-BEARING, not taste. In this
    -- codebase the orbit eye sits at @focus_y + sin(pitch) * dist@, so a
    -- NEGATIVE pitch puts the camera BELOW the avatar — at the -34 the first
    -- draft of this module drew, with dist at its 24 m maximum, the eye would
    -- have been 13 m underground. Underground frames are cheap for the wrong
    -- reason (terrain occludes everything) and would have made the harness look
    -- like it reduced the lows on exactly the segments where it was most
    -- aggressive. Staying at or above the focus keeps every sampled frame a
    -- frame a person could actually have been looking at.
    -- OWNER CONSTRAINT (2026-09-02): the camera stays LEVEL — pitch is CONSTANT
    -- for the whole run, never drifts. A changing pitch tilts the eye toward or
    -- under the floor, which is a cheap-for-the-wrong-reason frame (terrain
    -- occludes everything) and not the frustum-churn stress we want to measure.
    -- The angle relative to the horizon is fixed at the seed's starting pitch.
    -- (wPit is still drawn above to keep the PRNG stream stable across edits.)
    _pitUnused = wPit
    pitRate = 0 :: Float
    pitEnd  = pit

    -- Orbit DISTANCE is held constant too: forward/back translation comes from
    -- the DOLLY wave, not from zooming the orbit radius. (wDst still drawn to
    -- keep the stream stable.)
    _dstUnused = wDst
    dstRate = 0 :: Float

    seg = Seg { sgStart = f, sgLen = len, sgKind = kind
              , sgYaw0 = yaw, sgYawRate = yawRate
              , sgPit0 = pit, sgPitRate = pitRate
              , sgDst0 = dst, sgDstRate = dstRate }

    -- Wrap yaw at the boundary so it never accumulates past Float's comfortable
    -- range over a long soak (the same reason the auto-orbit wraps at 360).
    yawEnd = wrap360 (yaw + yawRate * lenF)
    rest   = buildSegs base st6 (f + len) yawEnd pitEnd dst sgn'

{-# INLINE wrap360 #-}
wrap360 :: Float -> Float
wrap360 !x = let r = x - 360 * fromIntegral (floor (x / 360) :: Int) in if r < 0 then r + 360 else r

-- ---------------------------------------------------------------------------
-- Sampling
-- ---------------------------------------------------------------------------

data CamSample = CamSample
  { smpYaw   :: !Float
  , smpPitch :: !Float
  , smpDist  :: !Float
  , smpKind  :: !Int    -- ^ 'segKindCode', or 0 when the driver is not armed
  , smpDolly :: !Float
    -- ^ Signed dolly displacement in METERS along the camera's HORIZONTAL view
    -- heading, to be applied as a world-space focus pan. 0 when no dolly.
    -- 'CamOrbit' only — 'CamGround' translates via 'smpPathX' \/ 'smpPathY'.
  , smpPathX :: !Float
    -- ^ 'CamGround': EYE offset in METERS along SL +X (east) from the path
    -- centre. 0 in 'CamOrbit'.
  , smpPathY :: !Float
    -- ^ 'CamGround': EYE offset in METERS along SL +Y (north) from the path
    -- centre. 0 in 'CamOrbit'.
  } deriving (Eq, Show)

-- | The value the CSV carries when the driver is not armed. Yaw\/pitch\/dist
-- columns are filled from the live camera regardless; only the segment code and
-- the dolly are this module's to zero.
camSampleIdle :: CamSample
camSampleIdle = CamSample 0 0 0 0 0 0 0
{-# INLINE camSampleIdle #-}

-- | Dolly displacement at a frame index: @A · sin(φ₀ + 2π f · frame\/30)@.
--
-- == What it is
--
-- A sinusoidal push of the whole camera rig ALONG ITS OWN VIEW HEADING. At the
-- default 20 m amplitude the rig travels 40 m peak-to-peak — 20 m forward, well
-- past the avatar, and 20 m back — once per second at 1 Hz. It composes with
-- everything else: the segment schedule keeps spinning, reversing, pausing and
-- zooming while the wave runs underneath it, so the frustum is being swept
-- translationally and rotationally at the same time.
--
-- == It is applied as a PAN, not as a negative orbit distance
--
-- The obvious implementation — oscillate @camDist@ through zero — is a trap.
-- The view direction is @normalize(focus − eye)@, so at @dist ≈ 0@ that is
-- @normalize(0)@: NaN through the view matrix and a garbage frame, and on the
-- way past it the view flips 180°. Panning the focus along the heading moves
-- the identical rig the identical distance with the orbit distance untouched,
-- so there is no singularity to be near and no flip.
--
-- == It is HORIZONTAL on purpose
--
-- The displacement uses the heading projected to the ground plane, ignoring
-- pitch. A pitch-following dolly at 20 m and a 30° downward look would drive
-- the eye 10 m below the focus and underground — the same failure the pitch
-- clamp exists to prevent, arriving by a different route. Underground frames
-- are cheap for the wrong reason.
--
-- == Interaction with draw distance and residency (the one line)
--
-- **The dolly translates the frustum through the scene at up to @2πfA@ ≈ 126 m\/s
-- at 20 m\/1 Hz, so at @DRAW_DIST=128@ it sweeps a full draw-distance of new
-- content into and out of residency roughly once per wave — this is a
-- residency\/streaming stressor first and a culling stressor second, where the
-- spin is the reverse.**
{-# INLINE dollyAt #-}
dollyAt :: CamStress -> Int -> Float
dollyAt cs !f
  | csMode cs == CamFigure8 = 0
  | csDollyAmp cs <= 0 = 0
  | otherwise =
      let !t = fromIntegral f / nominalFPS  -- nominal seconds; frame-indexed like the rest
      in csDollyAmp cs * sin (csDollyPh0 cs + 2 * pi * csDollyHz cs * t)

-- | 'CamGround' horizontal traversal: a Gerono lemniscate (figure-8) in the SL
-- ground plane, rotated by the seeded heading, returning the EYE's offset from
-- the path centre in metres.
--
-- == Why a figure-8 and not a lawn-mower
--
-- A boustrophedon sweep reverses direction at each row end, and a reversal at
-- ~78 m\/s is a translational discontinuity in everything downstream of the
-- camera — the visible-set delta spikes on the turn frames and nowhere else, so
-- the residency stress would be concentrated in a handful of frames per row
-- rather than spread over the leg. The lemniscate is closed, C¹, covers a
-- rectangle, crosses its own centre twice per lap (so the crowd is re-entered
-- from two different headings), and has no turn frames at all. It is also two
-- sine calls, which is what a per-frame bench path should cost.
--
-- @x = R·sin θ@, @y = (R\/2)·sin 2θ@, then rotated by 'csPathRot'. Pure function
-- of @(seed, frame)@ like everything else here.
{-# INLINE pathAt #-}
pathAt :: CamStress -> Int -> (Float, Float)
pathAt cs !f
  | csMode cs /= CamFigure8 = (0, 0)
  | csPathR cs <= 0 = (0, 0)
  | otherwise =
      let !r  = csPathR cs
          !t  = fromIntegral f / nominalFPS
          !th = csDollyPh0 cs + 2 * pi * csPathHz cs * t
          !u  = r * sin th
          !v  = (r * 0.5) * sin (2 * th)
          !ca = cos (csPathRot cs)
          !sa = sin (csPathRot cs)
      in (u * ca - v * sa, u * sa + v * ca)

-- | Sample at a frame index, returning the sample and the schedule suffix that
-- still contains that frame.
--
-- The caller stores the returned suffix, so the amortized cost across a run is
-- one list step per segment (~one per 55 frames), not a walk from the head.
-- Passing a suffix whose head starts after @f@ (a frame index going backwards,
-- which the frame loop never does) yields that head's value at its own start —
-- degraded, never crashing, never non-terminating.
{-# INLINE camStressAt #-}
camStressAt :: CamStress -> [Seg] -> Int -> (CamSample, [Seg])
camStressAt cs segs0 !f = go segs0
  where
    !dol = dollyAt cs f
    (!pxm, !pym) = pathAt cs f
    -- In CamOrbit the lower pitch clamp is 1 deg and that bound is load-bearing
    -- (see the history note in buildSegs: a negative pitch puts the eye under
    -- the focus). CamGround wants a LEVEL camera, so 0 must be representable;
    -- it does not need the bound for safety because its eye height is solved
    -- absolutely against the ground rather than inherited from the focus.
    !pitLo = 1 :: Float
    idle = camSampleIdle { smpDolly = dol, smpPathX = pxm, smpPathY = pym }
    go [] = (idle, [])
    go ss@(s:rest)
      | f >= sgStart s + sgLen s = go rest
      | otherwise =
          let !k = fromIntegral (max 0 (f - sgStart s)) :: Float
              !y = wrap360 (sgYaw0 s + sgYawRate s * k)
              -- Clamps are a backstop, not the shaping mechanism: the schedule
              -- already draws inside these. They exist so a future schedule
              -- edit cannot silently produce an underground camera or a
              -- distance the engine's own clamp (0.1..62) would reinterpret.
              !p = clampF pitLo 38 (sgPit0 s + sgPitRate s * k)
              !d = clampF 1.0 26 (sgDst0 s + sgDstRate s * k)
          in (CamSample y p d (segKindCode (sgKind s)) dol pxm pym, ss)

{-# INLINE clampF #-}
clampF :: Float -> Float -> Float -> Float
clampF !lo !hi !x = max lo (min hi x)

-- ---------------------------------------------------------------------------
-- Determinism witness
-- ---------------------------------------------------------------------------

-- | FNV-1a over the quantized camera path for frames @[0, n)@.
--
-- This is the determinism bar's BUILD-SIDE half and it costs no bench time: the
-- viewer prints it at startup, so \"same seed, same path\" is falsifiable from
-- two stdout lines, and \"different seed, different path\" from two more. The
-- CSV column comparison is the RUN-SIDE half — it additionally proves the path
-- reached the camera rather than merely being computed.
--
-- Quantization at 1e-4 matches the CSV's @showFFloat (Just 4)@ exactly, so the
-- checksum agreeing and the columns agreeing are the same claim at the same
-- resolution. Same FNV-1a shape as 'Viewer.ReplayMotion.cameraPathChecksum'.
{-# INLINE camPathChecksum #-}
camPathChecksum :: CamStress -> Int -> Word64
camPathChecksum cs n = go (csSegments cs) 0 14695981039346656037
  where
    go _  !i !h | i >= n = h
    go ss !i !h =
      let (smp, ss') = camStressAt cs ss i
          !h1 = step h (q (smpYaw smp))
          !h2 = step h1 (q (smpPitch smp))
          !h3 = step h2 (q (smpDist smp))
          !h4 = step h3 (fromIntegral (smpKind smp))
          -- MODE-SPLIT (2026-09-14). CamOrbit AND CamGround hash exactly the
          -- five quantities hashed on 2026-09-02, in exactly that order —
          -- CamGround's horizontal path IS the dolly, so it reproduces the
          -- witness 6260371210282773528 too, and that shared value is the check
          -- that says "the frozen horizontal path really is still frozen".
          -- (What CamGround changes, the eye HEIGHT, is not a function of the
          -- seed at all: it depends on the ground under the camera, so it
          -- cannot be in a build-side witness and is measured per-leg by the
          -- camGndY column instead.) CamFigure8 hashes its own translation
          -- instead of a dolly it does not have; its witness is a NEW number
          -- and is not comparable to either.
          !h5 = case csMode cs of
                  CamOrbit   -> step h4 (q (smpDolly smp))
                  CamGround  -> step h4 (q (smpDolly smp))
                  CamFigure8 -> step (step h4 (q (smpPathX smp))) (q (smpPathY smp))
      in go ss' (i + 1) h5
    step !h !v = (h `xor` v) * 1099511628211
    q v = fromIntegral (round (v * 10000) :: Int) :: Word64
