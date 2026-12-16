{-# LANGUAGE BangPatterns #-}

-- | DESCRIPTOR-RADIUS PROBE (2026-08-17) — DIAGNOSTIC SCAFFOLDING, DEFAULT OFF.
--
-- ⛔ THIS IS NOT A SHIPPING FEATURE AND MUST NEVER BECOME ONE.
--
-- CLAUDE.md's hard rule is "features ship default-ON, no exceptions" and this module
-- is deliberately the ONE carve-out that rule names: *throwaway debug/diagnostic
-- scaffolding that must never ship*. It exists to answer one question in one owner
-- session and then be deleted. It is armed only by @OPENGIRL_RADIUS_PROBE=1@; with the
-- variable unset every entry point below returns the shipped value bit-for-bit and
-- emits no output at all (the NEGCTL leg proves this, not this comment).
--
-- When the question is answered, DELETE this module, its two call sites in
-- "Viewer.UdpCircuit" and the census block in @app/OpenGirl.hs@. Do not "keep it
-- around in case" — that is exactly the rot the default-on rule exists to prevent.
--
-- == THE QUESTION
--
-- @_REBASE_BOARD_2026-08-17.md@: __nothing drew from beyond 53.2 m; 98% within 40 m
-- drew__. The sim streams roots\/appearance\/anims for the starved avatars but
-- withholds their child BODY objects, and 59 @RequestMultipleObjects@ went unanswered
-- (@TestVenue LIVE@: armProbed=83 armReply=8, ~10%, against ~50% in open field at Muddy's).
-- The ~60-65 "avatar ceiling" is therefore __a radius times venue density__, not a count.
--
-- __Does that radius MOVE in response to viewer-reported state?__ Three viewer-side
-- claims could plausibly size a sim's interest list, and all three are currently
-- dead knobs (@_SOLICITATION_SCOPE_2026-08-16.md@ §3):
--
--   * @Far@ is hardcoded 128.0 at @UdpCircuit.hs@ (@sendAgentUpdate@) regardless of the
--     user's draw distance — a constant we have never once tuned;
--   * the camera position\/axis we report is the interest-list centre and we only ever
--     report the true one;
--   * @AgentThrottle@ is sent __once, at first handshake__ (@:1400@, gated on
--     @ucHandshakeDone@) and never re-asserted as population climbs 0→100.
--
-- == WHAT THE PROBE DOES
--
-- Cycles a configurable phase list on a wall clock, changing exactly one claim per
-- phase, with __control phases interleaved__ (the project's ABAB idiom) so venue drift
-- cannot masquerade as an effect. Every phase transition logs @[RADIUS-PROBE]@; every
-- completed phase logs @[RADIUS-PROBE-SUMMARY]@ with the per-phase metrics.
--
-- == SAFETY (read this before adding a knob)
--
--   1. __Read-only solicitation and self-state claims ONLY.__ The probe sends no
--      message class the shipped viewer does not already send: @AgentUpdate@ (already
--      10 Hz) and @AgentThrottle@ (already sent at handshake). No new protocol
--      message is invented; no object is mutated; no chat, IM, animation, appearance
--      or inventory op exists anywhere in this module.
--   2. __Nothing outward-facing.__ The camera override rewrites the camera position
--      and the camera at\/left\/up axes ONLY. It deliberately does __not__ touch
--      @bodyQuat@, which is what other residents see — our avatar keeps facing where
--      the owner is actually facing. (Contrast the pre-existing @[TP-NUDGE]@, which
--      rotates the outbound forward and therefore does move the body. The probe must
--      not: a diagnostic must not be visible to third parties.)
--   3. __Caps, enforced in code, not in prose.__ Throttle re-asserts are floor-clamped
--      to at most one per 'rpThrottleFloorSec' (10 s) and capped per phase; the claimed
--      camera point is clamped to 'rpCamMaxOffsetM' from the true camera and into a
--      sane region box; @Far@ is clamped to [16, 512].
--   4. __Everything is logged.__ Every claim in force is on the transition line, and
--      the exact camera block that went on the wire is hexdumped once per phase.
--
-- == PIN CLASS ("PIN TAXONOMY", CLAUDE.md)
--
-- @FREE@ for the arithmetic (POD in, POD out). The two cross-thread refs
-- ('rpFarTargetRef', written by hs-render at the census, read by the UDP heartbeat)
-- carry a strict-field 'FarTarget' that is forced at the write site, so the reader
-- never forces a thunk the writer also forces — no @PIN_SOLE_FORCER@ claim is needed
-- and the optimistic-blackholing hazard is not engaged. Every other shared ref holds
-- an @Int@\/@Double@ mutated with @atomicModifyIORef'@. The sends inherit the class of
-- the site that makes them (the AgentUpdate heartbeat), unchanged.
module Viewer.RadiusProbe
  ( -- * Arming and configuration
    radiusProbeEnabled
  , radiusProbeArm
  , radiusProbePrologue
    -- * Phase clock
  , RadiusPhase(..)
  , RPState(..)
  , rpPhaseName
  , radiusProbeState
  , radiusProbeTransitionLine
    -- * Knobs consumed on the AgentUpdate lane
  , radiusProbeAgentOverride
  , radiusProbeThrottleDue
  , radiusProbeSetFarTarget
  , rpBaseFar
  , setAgentFarClaim
  , agentFarClaim
    -- * Wire witnesses
  , radiusProbeWitnessDue
  , radiusProbeNoteAgentUpdate
  , radiusProbeNoteThrottle
  , rpHexLine
    -- * Census-side accounting (render thread)
  , RadiusCensus(..)
  , radiusProbeCensus
  , radiusProbeCensusDue
  , radiusProbeCensusSec
  , radiusProbeFarBandM
  , radiusProbeNearBandM
  , radiusProbeWideBandM
    -- * Population axis
  , radiusProbePopMin
  , rpPopClass
  ) where

import Control.Monad (when)
import Data.Char (isDigit, toUpper)
import Data.IORef
import Data.Word (Word8)
import GHC.Clock (getMonotonicTime)
import Numeric (showFFloat, showHex)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

-- ---------------------------------------------------------------------------
-- Configuration
-- ---------------------------------------------------------------------------

-- | THE ARM. Default OFF — this is diagnostic scaffolding by design (see the module
-- header for why this is the one legal exception to the default-on rule). Only the
-- exact string @"1"@ arms it: a stray @OPENGIRL_RADIUS_PROBE=0@ or @=off@ left in an
-- environment must not silently turn a live session into an experiment.
--
-- [DEVTOOLS] DEV FLAVOR ONLY (TPV-FIX item 2, 2026-12-07). The order was to delete this
-- module, but tools/m48_avatar_ceiling_live_launch.ps1 and tools/radius_probe_verdict.ps1
-- still arm it, so it stays for the dev flavor (cabal -f +dev-tools -> BG_DEV_TOOLS). In the
-- user flavor the arm is the constant False: no env read, and every entry point below takes
-- its disarmed branch, which returns the shipped value. The live Far claim
-- ('setAgentFarClaim' / 'agentFarClaim') is shipped code and is the same in both flavors.
#ifdef BG_DEV_TOOLS
{-# NOINLINE radiusProbeEnabled #-}
radiusProbeEnabled :: Bool
radiusProbeEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_RADIUS_PROBE"
  pure (v == Just "1")
#else
{-# INLINE radiusProbeEnabled #-}
radiusProbeEnabled :: Bool
radiusProbeEnabled = False
#endif

-- | The shipped @Far@ claim. Single source of truth so the negative control is
-- literally the same constant the shipped path used (@UdpCircuit.hs@ used to write
-- @packF32 128.0@ inline).
rpBaseFar :: Float
rpBaseFar = 128.0

-- | [AGENT-FAR] (2026-09-08) The @Far@ we actually CLAIM to the simulator. Until tonight the
-- shipped path sent the constant 'rpBaseFar' (128 m) on every AgentUpdate regardless of the
-- viewer's draw distance -- the burner DD-512 recording (ON1, 2026-09-08) showed all 1,628
-- outbound AgentUpdates advertising Far=128, and recording 1931 the same in all 2,651. The
-- simulator sizes its interest list from this claim, so any object whose centre lies beyond
-- 128 m of the camera is never sent, however large it is: the Inspire "lava planet", the
-- nebula backdrops and Saturn were absent from every recording and from live OpenGirl for
-- exactly this reason (memory/project-inspire-pbr-visual-gaps-2026-09-08.md).
--
-- The frame loop publishes the GUI draw distance here every frame ('setAgentFarClaim');
-- 'sendAgentUpdate' reads it through 'radiusProbeAgentOverride'. Clamped by 'clampFar'
-- (16..512) so no typo can put an absurd float on the wire. 'rpBaseFar' remains the initial
-- value before the first frame and the probe's own reference constant.
{-# NOINLINE agentFarClaimRef #-}
agentFarClaimRef :: IORef Float
agentFarClaimRef = unsafePerformIO (newIORef rpBaseFar)

-- | Publish the viewer's current draw distance as the Far claim (called every frame).
setAgentFarClaim :: Float -> IO ()
setAgentFarClaim d = writeIORef agentFarClaimRef $! clampFar d

-- | The Far value the next AgentUpdate will claim.
agentFarClaim :: IO Float
agentFarClaim = readIORef agentFarClaimRef

-- | Band edge under test: @_REBASE_BOARD_2026-08-17.md@ measured that nothing drew
-- from beyond this distance.
radiusProbeFarBandM :: Float
radiusProbeFarBandM = 53.2

-- | Inner band. 98% of avatars within this distance drew, so a nonzero arrival
-- hazard here means the venue is still streaming and the leg started too early.
radiusProbeNearBandM :: Float
radiusProbeNearBandM = 40.0

-- | Outer band. Beyond this an arrival is a much stronger claim: it is outside any
-- plausible "we were nearly there anyway" reading of the 53.2 m edge.
radiusProbeWideBandM :: Float
radiusProbeWideBandM = 80.0

-- | __POPULATION IS THE SECOND AXIS, NOT A FOOTNOTE__ (owner, 2026-08-17).
--
-- The whole reason this probe exists is that the board is measured at TWO densities
-- and they disagree: Muddy's open field answered ~50% of childless-root requests,
-- TestVenue at ~100 av answered ~10% (@_SUNDAY_FABLE_QUEUE.md@, "TestVenue LIVE"). The refusal
-- is __density-conditioned__. So a phase that ran while the venue was half-empty
-- cannot be read as evidence about the dense regime at all — whatever it shows, it
-- shows about the easy case.
--
-- Every phase therefore carries its own population, and the rule is mechanical:
-- __a phase whose mean avatar-root population is below this threshold is CONTROL-CLASS
-- DATA__ — it may be pooled into the control baseline, and it may NEVER be cited as a
-- treatment result. The reader script enforces this; the @popClass@ token on every
-- summary line makes it checkable by eye.
--
-- 65 is the operative edge: the "ceiling" the owner asked about sits at ~60-65 drawn
-- avatars, so below 65 the venue is not even exercising the regime under test.
{-# NOINLINE radiusProbePopMin #-}
radiusProbePopMin :: Int
radiusProbePopMin = envInt "OPENGIRL_RADIUS_PROBE_POP_MIN" 65 0 1000

-- | Seconds per phase. 90 s by default: long enough that the ~5-20 s census cadence
-- gives several independent samples per phase, short enough that a full 8-phase cycle
-- fits a 12-minute stretch of an owner session. Bench legs override this down to a few
-- seconds so a short replay witnesses several transitions.
{-# NOINLINE radiusProbePhaseSec #-}
radiusProbePhaseSec :: Double
radiusProbePhaseSec = envDouble "OPENGIRL_RADIUS_PROBE_SEC" 90.0 5.0 3600.0

-- | Wall-clock seconds between census samples. THE FIX for the 08-18 under-sampling:
-- the census used to be frame-gated (@frameCount mod 300@ at the OpenGirl call site),
-- so at the ~9 fps of a dense club a 300-frame cadence stretched to ~33 s and a 90 s
-- phase yielded only n=1-2 clean samples (every phase came back @mixed=1@). Gating the
-- census on WALL time instead makes samples\/phase independent of frame rate:
-- @phaseSec \/ censusSec@ per phase whether the venue runs at 9 fps or 60 fps — 6 at
-- the 90 s phase default, 12 at the 180 s dense-run setting — and unlike a small
-- frame-count gate it does NOT flood a 60 fps session. 15 s sits inside the ~5-20 s
-- cadence the 'radiusProbePhaseSec' comment already assumed. Disarmed, this value is
-- never consulted: 'radiusProbeCensusDue' returns the caller's frame gate unchanged, so
-- the shipped (probe-off) path is bit-for-bit what it was.
{-# NOINLINE radiusProbeCensusSec #-}
radiusProbeCensusSec :: Double
radiusProbeCensusSec = envDouble "OPENGIRL_RADIUS_PROBE_CENSUS_SEC" 15.0 1.0 600.0

-- | Warm-up held at CONTROL before the cycle starts, so login\/arrival streaming
-- (which delivers descriptors at every distance) does not land inside phase 0 and
-- manufacture an effect.
{-# NOINLINE radiusProbeWarmupSec #-}
radiusProbeWarmupSec :: Double
radiusProbeWarmupSec = envDouble "OPENGIRL_RADIUS_PROBE_WARMUP_SEC" 120.0 0.0 3600.0

-- | Re-assert cadence inside a throttle phase, floor-clamped to 'rpThrottleFloorSec'.
{-# NOINLINE radiusProbeThrottleEverySec #-}
radiusProbeThrottleEverySec :: Double
radiusProbeThrottleEverySec =
  max rpThrottleFloorSec (envDouble "OPENGIRL_RADIUS_PROBE_THROTTLE_SEC" 15.0 0.0 600.0)

-- | HARD CAP. At most one AgentThrottle datagram per this many seconds, whatever the
-- configured cadence says. A diagnostic may not become a packet source.
rpThrottleFloorSec :: Double
rpThrottleFloorSec = 10.0

-- | Second hard cap: total re-asserts within a single phase.
rpThrottleMaxPerPhase :: Int
rpThrottleMaxPerPhase = 12

-- | Furthest the claimed camera may sit from the true camera.
rpCamMaxOffsetM :: Float
rpCamMaxOffsetM = 256.0

-- | Where the camera claim points when the census has not yet published a far-cluster
-- centroid: straight down the owner's true view axis.
rpCamFallbackM :: Float
rpCamFallbackM = 96.0

-- | The phase cycle. Controls are INTERLEAVED, one between every treatment, because
-- venue population at a club drifts monotonically over a session and an
-- all-treatments-then-control layout would confound drift with effect.
--
-- Default: @CONTROL,FAR512,CONTROL,CAMFAR,CONTROL,THROTTLEX4,CONTROL,FAR64@
-- = 8 phases = 12 min at the default 90 s.
--
-- Override with @OPENGIRL_RADIUS_PROBE_PHASES@ (comma-separated). Recognised names:
--
--   * @CONTROL@      — nothing changed. The reference arm.
--   * @FAR<n>@       — claim @Far = n@ metres (clamped to [16,512]). @FAR64@ is the
--                      __negative control__: if the radius is @Far@-driven at all, a
--                      64 m claim should push childless count UP.
--   * @CAMFAR@       — claim the camera has flown out to the far childless cluster and
--                      is looking further outward. Body rotation untouched.
--   * @THROTTLE@     — re-assert AgentThrottle at the shipped bucket values.
--   * @THROTTLEX<n>@ — re-assert with the Task (object) bucket multiplied by n.
{-# NOINLINE radiusProbePhases #-}
radiusProbePhases :: [RadiusPhase]
radiusProbePhases = unsafePerformIO $ do
  mv <- lookupEnv "OPENGIRL_RADIUS_PROBE_PHASES"
  let dflt = [ PhControl, PhFar 512, PhControl, PhCamFar
             , PhControl, PhThrottle 4, PhControl, PhFar 64 ]
  pure $ case mv of
    Nothing -> dflt
    Just s  -> case [ p | tok <- splitOn ',' s
                        , let t = trim tok, not (null t)
                        , Just p <- [parsePhase t] ] of
                 [] -> dflt
                 ps -> ps

-- ---------------------------------------------------------------------------
-- Phases
-- ---------------------------------------------------------------------------

data RadiusPhase
  = PhControl           -- ^ no claim changed
  | PhFar !Float        -- ^ claimed @Far@ in metres
  | PhCamFar            -- ^ claimed camera centre\/axis pushed at the far cluster
  | PhThrottle !Float   -- ^ AgentThrottle re-assert, Task bucket x this multiplier
  deriving (Eq, Show)

rpPhaseName :: RadiusPhase -> String
rpPhaseName PhControl      = "CONTROL"
rpPhaseName (PhFar f)      = "FAR" ++ showInt f
rpPhaseName PhCamFar       = "CAMFAR"
rpPhaseName (PhThrottle m)
  | m == 1    = "THROTTLE"
  | otherwise = "THROTTLEX" ++ showInt m

parsePhase :: String -> Maybe RadiusPhase
parsePhase raw = case map toUpper raw of
  "CONTROL"  -> Just PhControl
  "CAMFAR"   -> Just PhCamFar
  "THROTTLE" -> Just (PhThrottle 1)
  s | Just r <- stripPfx "THROTTLEX" s, all isDigit r, not (null r)
        -> Just (PhThrottle (clampF 1 32 (fromIntegral (read r :: Int))))
    | Just r <- stripPfx "FAR" s, all isDigit r, not (null r)
        -> Just (PhFar (clampFar (fromIntegral (read r :: Int))))
    | otherwise -> Nothing

-- | @Far@ is a claim about our own draw distance. Clamped so a typo cannot put an
-- absurd float on the wire.
clampFar :: Float -> Float
clampFar = clampF 16 512

-- ---------------------------------------------------------------------------
-- Mutable state (all CAFs; see the PIN CLASS note in the module header)
-- ---------------------------------------------------------------------------

-- | Monotonic seconds at arm; @-1@ = unarmed.
{-# NOINLINE rpT0Ref #-}
rpT0Ref :: IORef Double
rpT0Ref = unsafePerformIO (newIORef (-1))

-- | Strict triple. Written by hs-render (census), read by the UDP heartbeat. Forced at
-- the write site so the reader never forces a thunk — see the PIN CLASS note.
data FarTarget = FarTarget !Float !Float !Float

{-# NOINLINE rpFarTargetRef #-}
rpFarTargetRef :: IORef (Maybe FarTarget)
rpFarTargetRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE rpThrLastRef #-}
rpThrLastRef :: IORef Double
rpThrLastRef = unsafePerformIO (newIORef (-1e9))

-- | (phase index the count belongs to, sends made in it) — the per-phase throttle cap.
{-# NOINLINE rpThrPhaseRef #-}
rpThrPhaseRef :: IORef (Int, Int)
rpThrPhaseRef = unsafePerformIO (newIORef (minBound, 0))

{-# NOINLINE rpAuCountRef #-}
rpAuCountRef :: IORef Int
rpAuCountRef = unsafePerformIO (newIORef 0)

{-# NOINLINE rpAuBytesRef #-}
rpAuBytesRef :: IORef Int
rpAuBytesRef = unsafePerformIO (newIORef 0)

{-# NOINLINE rpThrCountRef #-}
rpThrCountRef :: IORef Int
rpThrCountRef = unsafePerformIO (newIORef 0)

{-# NOINLINE rpThrBytesRef #-}
rpThrBytesRef :: IORef Int
rpThrBytesRef = unsafePerformIO (newIORef 0)

{-# NOINLINE rpWitnessIdxRef #-}
rpWitnessIdxRef :: IORef Int
rpWitnessIdxRef = unsafePerformIO (newIORef minBound)

{-# NOINLINE rpAnnouncedIdxRef #-}
rpAnnouncedIdxRef :: IORef Int
rpAnnouncedIdxRef = unsafePerformIO (newIORef minBound)

-- | Last observed avatar-root population. Written by hs-render at the census, read by
-- the UDP heartbeat so the TRANSITION line can state the density a phase began at —
-- the operator needs to see "this phase started at 88 av" at the moment it starts, not
-- 90 s later in the summary. @Int@ under @atomicModifyIORef'@, so no thunk crosses.
{-# NOINLINE rpPopRef #-}
rpPopRef :: IORef Int
rpPopRef = unsafePerformIO (newIORef 0)

-- | Monotonic seconds at the last census the wall-time gate ('radiusProbeCensusDue')
-- let through. Initialised far in the past so the first armed frame samples
-- immediately. Written only by that gate on hs-render; a strict @Double@ under
-- @atomicModifyIORef'@, so no thunk crosses.
{-# NOINLINE rpCensusLastRef #-}
rpCensusLastRef :: IORef Double
rpCensusLastRef = unsafePerformIO (newIORef (-1e9))

-- | DENSE / SPARSE per 'radiusProbePopMin'. The single place the classification is
-- made, so the transition line, the summary line and the reader agree by construction.
rpPopClass :: Int -> String
rpPopClass n = if n >= radiusProbePopMin then "DENSE" else "SPARSE"

-- ---------------------------------------------------------------------------
-- Arming
-- ---------------------------------------------------------------------------

-- | Idempotent. Called from the AgentUpdate heartbeat, i.e. after the handshake, so
-- the phase clock starts at the beginning of the SESSION rather than at process start
-- (login can take 30 s+ and would otherwise eat phase 0). Idempotence also means a
-- teleport — which forks a fresh heartbeat — does NOT restart the cycle; the summary
-- lines carry a monotonic index so a TP mid-cycle is visible rather than silent.
radiusProbeArm :: IO ()
radiusProbeArm = when radiusProbeEnabled $ do
  now <- getMonotonicTime
  atomicModifyIORef' rpT0Ref (\t -> (if t < 0 then now else t, ()))

-- | One-line configuration banner, printed by the caller at arm. Everything the run's
-- interpretation depends on is here, so a log alone reconstructs the experiment.
radiusProbePrologue :: String
radiusProbePrologue =
  "[RADIUS-PROBE] ARMED (diagnostic scaffolding, OPENGIRL_RADIUS_PROBE=1)"
  ++ " phases=" ++ show (length radiusProbePhases)
  ++ "[" ++ intercalate' "," (map rpPhaseName radiusProbePhases) ++ "]"
  ++ " phaseSec=" ++ f1 radiusProbePhaseSec
  ++ " censusSec=" ++ f1 radiusProbeCensusSec
  ++ " warmupSec=" ++ f1 radiusProbeWarmupSec
  ++ " cycleSec=" ++ f1 (radiusProbePhaseSec * fromIntegral (length radiusProbePhases))
  ++ " baseFar=" ++ f1 (realToFrac rpBaseFar)
  ++ " bands=" ++ f1 (realToFrac radiusProbeNearBandM)
       ++ "/" ++ f1 (realToFrac radiusProbeFarBandM)
       ++ "/" ++ f1 (realToFrac radiusProbeWideBandM)
  ++ " thrEverySec=" ++ f1 radiusProbeThrottleEverySec
  ++ " thrFloorSec=" ++ f1 rpThrottleFloorSec
  ++ " thrMaxPerPhase=" ++ show rpThrottleMaxPerPhase
  ++ " camMaxOffsetM=" ++ f1 (realToFrac rpCamMaxOffsetM)
  ++ " popMin=" ++ show radiusProbePopMin
  ++ " popSrc=avRootsInObjectsRaw"
  ++ " bodyRotUntouched=TRUE"

-- ---------------------------------------------------------------------------
-- Phase clock
-- ---------------------------------------------------------------------------

data RPState = RPState
  { rpsArmed   :: !Bool
  , rpsWarmup  :: !Bool
  , rpsIdx     :: !Int          -- ^ monotonic phase index; @-1@ while unarmed\/warming
  , rpsCycle   :: !Int
  , rpsPhase   :: !RadiusPhase
  , rpsElapsed :: !Double       -- ^ seconds since arm
  , rpsInPhase :: !Double       -- ^ seconds into the current phase
  } deriving (Eq, Show)

rpIdle :: RPState
rpIdle = RPState False False (-1) 0 PhControl 0 0

-- | The phase is a PURE FUNCTION OF THE CLOCK — there is no tick to miss and no
-- ordering between the UDP thread and hs-render to get wrong. Both threads read the
-- same monotonic clock and derive the same index.
radiusProbeState :: IO RPState
radiusProbeState
  | not radiusProbeEnabled = pure rpIdle
  | otherwise = do
      t0 <- readIORef rpT0Ref
      if t0 < 0
        then pure rpIdle
        else do
          now <- getMonotonicTime
          let !el = now - t0
          if el < radiusProbeWarmupSec
            then pure rpIdle { rpsArmed = True, rpsWarmup = True, rpsElapsed = el
                             , rpsInPhase = el }
            else do
              let ps  = case radiusProbePhases of { [] -> [PhControl]; xs -> xs }
                  n   = length ps
                  !sp = el - radiusProbeWarmupSec
                  !k  = floor (sp / radiusProbePhaseSec) :: Int
                  !i  = k `mod` n
              pure RPState
                { rpsArmed   = True
                , rpsWarmup  = False
                , rpsIdx     = k
                , rpsCycle   = k `div` n
                , rpsPhase   = ps !! i
                , rpsElapsed = el
                , rpsInPhase = sp - fromIntegral k * radiusProbePhaseSec
                }

-- | Emits the @[RADIUS-PROBE]@ transition line exactly once per phase index. Called
-- from the 10 Hz heartbeat, so the transition is logged within 100 ms of the knob
-- actually changing — the SUMMARY line lands later (at the next census) and names its
-- index, so the two are never confused.
radiusProbeTransitionLine :: IO (Maybe String)
radiusProbeTransitionLine
  | not radiusProbeEnabled = pure Nothing
  | otherwise = do
      st <- radiusProbeState
      if not (rpsArmed st) || rpsWarmup st
        then pure Nothing
        else do
          fresh <- atomicModifyIORef' rpAnnouncedIdxRef $ \i ->
                     if i == rpsIdx st then (i, False) else (rpsIdx st, True)
          if not fresh then pure Nothing else do
            mt <- readIORef rpFarTargetRef
            pop <- readIORef rpPopRef
            let ph = rpsPhase st
                ps = case radiusProbePhases of { [] -> [PhControl]; xs -> xs }
                tgt = case mt of
                  Nothing -> "none"
                  Just (FarTarget x y z) ->
                    "(" ++ f1 (realToFrac x) ++ "," ++ f1 (realToFrac y)
                        ++ "," ++ f1 (realToFrac z) ++ ")"
            pure $ Just $
              "[RADIUS-PROBE] phase idx=" ++ show (rpsIdx st)
              ++ " slot=" ++ show (rpsIdx st `mod` length ps + 1) ++ "/" ++ show (length ps)
              ++ " cycle=" ++ show (rpsCycle st)
              ++ " name=" ++ rpPhaseName ph
              ++ " tSinceArmSec=" ++ f1 (rpsElapsed st)
              -- Density at the moment the knob changed. A phase that opens SPARSE is
              -- control-class data whatever it goes on to show (see radiusProbePopMin).
              ++ " avPopAtStart=" ++ show pop
              ++ " popClass=" ++ rpPopClass pop
              ++ " farClaim=" ++ f1 (realToFrac (phaseFar ph))
              ++ " camOverride=" ++ (if ph == PhCamFar then "ON" else "off")
              ++ " camTarget=" ++ tgt
              ++ " throttleReassert=" ++ (case ph of
                                            PhThrottle m -> "ON x" ++ showInt m
                                            _            -> "off")
              ++ " bodyRot=untouched"

phaseFar :: RadiusPhase -> Float
phaseFar (PhFar f) = f
phaseFar _         = rpBaseFar

-- ---------------------------------------------------------------------------
-- Knobs (consumed on the AgentUpdate lane)
-- ---------------------------------------------------------------------------

-- | The single hook @sendAgentUpdate@ calls. Given the TRUE camera position and TRUE
-- forward, returns the position\/forward\/Far to CLAIM.
--
-- __With the probe disarmed this returns its inputs unchanged and the live Far claim__
-- ('agentFarClaim' = the GUI draw distance, clamped; see [AGENT-FAR]). The probe's own
-- control/throttle/cam phases use the same live value, so a probe leg compares against the
-- shipped claim of ITS run, not a stale 128.
--
-- The caller must apply the returned forward to the camera at\/left\/up axes ONLY.
-- Body rotation stays derived from the true forward (safety rule 2).
radiusProbeAgentOverride
  :: (Float, Float, Float)   -- ^ true camera position (SL coords)
  -> (Float, Float, Float)   -- ^ true forward
  -> IO ((Float, Float, Float), (Float, Float, Float), Float)
radiusProbeAgentOverride pos fwd
  | not radiusProbeEnabled = do { far <- agentFarClaim; pure (pos, fwd, far) }
  | otherwise = do
      st <- radiusProbeState
      far <- agentFarClaim
      if not (rpsArmed st) || rpsWarmup st
        then pure (pos, fwd, far)
        else case rpsPhase st of
          PhControl    -> pure (pos, fwd, far)
          PhThrottle _ -> pure (pos, fwd, far)
          PhFar f      -> pure (pos, fwd, clampFar f)
          PhCamFar     -> do
            mt <- readIORef rpFarTargetRef
            let (p', f') = camClaim pos fwd mt
            pure (p', f', far)

-- | Claimed camera = true camera pushed toward the far childless cluster (clamped to
-- 'rpCamMaxOffsetM' and into a sane region box), looking further along the same axis.
camClaim :: (Float, Float, Float) -> (Float, Float, Float) -> Maybe FarTarget
         -> ((Float, Float, Float), (Float, Float, Float))
camClaim (cx, cy, cz) fwd mt =
  let (nx, ny, nz) = norm3 fwd
      (tx, ty, tz) = case mt of
        Just (FarTarget a b c) -> (a, b, c)
        Nothing -> ( cx + nx * rpCamFallbackM
                   , cy + ny * rpCamFallbackM
                   , cz + nz * rpCamFallbackM )
      dx = tx - cx; dy = ty - cy; dz = tz - cz
      l  = sqrt (dx*dx + dy*dy + dz*dz)
  in if l < 1.0
       then ((cx, cy, cz), fwd)   -- degenerate: claim nothing
       else
         let s = min l rpCamMaxOffsetM / l
             p = ( clampF (-256) 1024 (cx + dx * s)
                 , clampF (-256) 1024 (cy + dy * s)
                 , clampF 0 4096      (cz + dz * s) )
         in (p, (dx / l, dy / l, dz / l))

-- | Publishes the centroid of the far childless cluster for 'PhCamFar' to aim at.
-- Called from the census on hs-render. Forced at the write site (PIN CLASS note).
radiusProbeSetFarTarget :: Maybe (Float, Float, Float) -> IO ()
radiusProbeSetFarTarget m = when radiusProbeEnabled $ case m of
  Nothing        -> writeIORef rpFarTargetRef Nothing
  Just (x, y, z) -> let !t = FarTarget x y z in t `seq` writeIORef rpFarTargetRef (Just t)

-- | @Just mult@ when an AgentThrottle re-assert is due this heartbeat tick, with the
-- Task (object) bucket multiplier to use. Enforces BOTH caps: the floor-clamped
-- cadence and the per-phase send count.
radiusProbeThrottleDue :: IO (Maybe Float)
radiusProbeThrottleDue
  | not radiusProbeEnabled = pure Nothing
  | otherwise = do
      st <- radiusProbeState
      case rpsPhase st of
        PhThrottle m | rpsArmed st && not (rpsWarmup st) -> do
          -- Per-phase counter, reset when the index moves.
          nInPhase <- atomicModifyIORef' rpThrPhaseRef $ \(i, c) ->
                        if i == rpsIdx st then ((i, c), c) else ((rpsIdx st, 0), 0)
          if nInPhase >= rpThrottleMaxPerPhase
            then pure Nothing
            else do
              now <- getMonotonicTime
              ok <- atomicModifyIORef' rpThrLastRef $ \tLast ->
                      if now - tLast >= radiusProbeThrottleEverySec
                        then (now, True)
                        else (tLast, False)
              if not ok
                then pure Nothing
                else do
                  atomicModifyIORef' rpThrPhaseRef (\(i, c) -> ((i, c + 1), ()))
                  pure (Just m)
        _ -> pure Nothing

-- ---------------------------------------------------------------------------
-- Wire witnesses
-- ---------------------------------------------------------------------------

-- | True exactly once per phase index — the caller then hexdumps the AgentUpdate
-- camera block it is about to send. This is what proves the knob FIRED, independently
-- of whether the datagram left the box (under replay it does not: @sendCounted@
-- no-ops on a dead circuit, so the byte counters below read "queued", not "sent").
radiusProbeWitnessDue :: IO Bool
radiusProbeWitnessDue
  | not radiusProbeEnabled = pure False
  | otherwise = do
      st <- radiusProbeState
      if not (rpsArmed st) || rpsWarmup st
        then pure False
        else atomicModifyIORef' rpWitnessIdxRef $ \i ->
               if i == rpsIdx st then (i, False) else (rpsIdx st, True)

radiusProbeNoteAgentUpdate :: Int -> IO ()
radiusProbeNoteAgentUpdate n = when radiusProbeEnabled $ do
  atomicModifyIORef' rpAuCountRef (\c -> (c + 1, ()))
  atomicModifyIORef' rpAuBytesRef (\b -> (b + n, ()))

radiusProbeNoteThrottle :: Int -> IO ()
radiusProbeNoteThrottle n = when radiusProbeEnabled $ do
  atomicModifyIORef' rpThrCountRef (\c -> (c + 1, ()))
  atomicModifyIORef' rpThrBytesRef (\b -> (b + n, ()))

-- | Lowercase hex, no separators.
rpHexLine :: [Word8] -> String
rpHexLine = concatMap (\w -> let s = showHex w "" in if length s == 1 then '0':s else s)

-- ---------------------------------------------------------------------------
-- Census-side accounting
-- ---------------------------------------------------------------------------

-- | One census observation, assembled by the caller on hs-render from the fold it
-- already runs. Arrival counts are for roots that WERE childless at the previous
-- census and now have at least one child, banded by the distance recorded when they
-- were childless (not the current distance — the avatar may have moved).
data RadiusCensus = RadiusCensus
  { rcNow          :: !Double   -- ^ monotonic seconds
  , rcObjRaw       :: !Int
  , rcAvRoots      :: !Int
  , rcChildless    :: !Int      -- ^ childless pcode-47 roots, resident >10 s
  , rcFarChildless :: !Int      -- ^ …of those, beyond 'radiusProbeFarBandM'
  , rcAvDistMax    :: !Float    -- ^ furthest ANNOUNCED avatar root, any child state
  , rcAvDistP90    :: !Float    -- ^ 90th-percentile announced-avatar-root distance
  , rcArrNear      :: !Int      -- ^ arrivals: < 'radiusProbeNearBandM'
  , rcArrMid       :: !Int      -- ^ arrivals: near .. 'radiusProbeFarBandM'
  , rcArrFar       :: !Int      -- ^ arrivals: far .. 'radiusProbeWideBandM'
  , rcArrWide      :: !Int      -- ^ arrivals: beyond 'radiusProbeWideBandM'
  , rcRmoIssued    :: !Int      -- ^ CUMULATIVE (childProbeABRef armProbed)
  , rcRmoReply     :: !Int      -- ^ CUMULATIVE (childProbeABRef armReply)
  , rcRxPps        :: !Double
  , rcWireOn       :: !Bool     -- ^ False under replay: sends are queued, never sent
  } deriving (Eq, Show)

data RPAcc = RPAcc
  { accIdx        :: !Int
  , accPhase      :: !RadiusPhase
  , accT0         :: !Double
  , accT1         :: !Double
  , accSamples    :: !Int
  , accMixed      :: !Int
  , accChSum      :: !Int
  , accChMin      :: !Int
  , accChMax      :: !Int
  , accPopSum     :: !Int
  , accPopMin     :: !Int
  , accPopMax     :: !Int
  , accPopDense   :: !Int      -- ^ counted samples at or above 'radiusProbePopMin'
  -- OBJRAW. Total announced object count, summed over clean samples and reported as a
  -- per-phase MEAN on the summary line. This is the channel the 08-18 London-45
  -- dose-response actually turned on (FAR64 −24 %, FAR512 +12 %, THROTTLEX4 null); it
  -- was declared on 'RadiusCensus' ('rcObjRaw') but read NOWHERE, so it had to be
  -- recovered from the independent [VIS] line. Now the probe self-reports it.
  , accObjRawSum  :: !Int
  -- REACH. The furthest avatar root the sim ANNOUNCED during this phase.
  --
  -- Without this the probe can produce a confident NULL from a venue that never had a
  -- far avatar to begin with, and NULL would be read as "the radius does not move"
  -- when the truth is "nothing was ever at risk". This is the R9 instrument lesson
  -- applied in advance: an instrument aimed at a failure must be validated against
  -- the POPULATION AT RISK, not against the transitions it happens to observe.
  --
  -- Note what it can and cannot see: an avatar the sim never announced AT ALL is not
  -- a childless root, it is ABSENT, and no fold over objectsRaw can count it. So
  -- avDistMax is an upper bound on the reach we can even measure. If it sits under
  -- the 53.2 m band, the venue cannot answer the question and the honest verdict is
  -- WRONG-VENUE, never NULL.
  , accReachMax   :: !Float
  , accReachP90   :: !Float
  , accFarExp     :: !Int
  , accArrN       :: !Int
  , accArrM       :: !Int
  , accArrF       :: !Int
  , accArrW       :: !Int
  , accRmoI0      :: !Int
  , accRmoR0      :: !Int
  , accRmoI1      :: !Int
  , accRmoR1      :: !Int
  , accPpsSum     :: !Double
  , accAu0        :: !Int
  , accAuB0       :: !Int
  , accThr0       :: !Int
  , accThrB0      :: !Int
  , accWireOn     :: !Bool
  }

{-# NOINLINE rpAccRef #-}
rpAccRef :: IORef (Maybe RPAcc)
rpAccRef = unsafePerformIO (newIORef Nothing)

-- | Previous census: (time, phase index). Used to detect an interval that STRADDLES a
-- phase boundary — such a sample is attributed to neither phase, only counted as
-- @mixed@. Without this the first sample of every phase would carry the previous
-- phase's arrivals and every treatment would look like it worked.
{-# NOINLINE rpPrevCensusRef #-}
rpPrevCensusRef :: IORef (Maybe (Double, Int))
rpPrevCensusRef = unsafePerformIO (newIORef Nothing)

-- | WALL-TIME CENSUS GATE (2026-08-18 prereq). The census fold in @app/OpenGirl.hs@ is
-- shared with @[VIS]@ and the childless census and is deliberately frame-gated
-- (@frameCount mod 300@) to stay off the hot path when the probe is off. This hook lets
-- the ARMED probe drive that same fold on a wall clock instead, so samples\/phase stop
-- collapsing as frame rate drops in a dense venue.
--
--   * Disarmed: returns @frameGate@ unchanged — the shipped @mod 300@ decision, so the
--     probe-off path is bit-for-bit what it was.
--   * Armed: True once 'radiusProbeCensusSec' wall-seconds have elapsed since the last
--     census this gate let through (frame rate irrelevant). The @frameGate@ argument is
--     ignored while armed; the wall clock is the sole cadence.
--
-- Render-thread only (the census caller). @Double@ under @atomicModifyIORef'@, no thunk
-- crosses — class FREE.
radiusProbeCensusDue :: Bool -> IO Bool
radiusProbeCensusDue frameGate
  | not radiusProbeEnabled = pure frameGate
  | otherwise = do
      now <- getMonotonicTime
      atomicModifyIORef' rpCensusLastRef $ \tLast ->
        if now - tLast >= radiusProbeCensusSec
          then (now, True)
          else (tLast, False)

-- | Fold one census sample in; returns any log lines the caller should print (a
-- @[RADIUS-PROBE-SUMMARY]@ when a phase has just completed). Render-thread only.
radiusProbeCensus :: RadiusCensus -> IO [String]
radiusProbeCensus rc
  | not radiusProbeEnabled = pure []
  | otherwise = do
      st <- radiusProbeState
      if not (rpsArmed st) || rpsWarmup st
        then do
          -- Keep the boundary bookkeeping honest across the warm-up edge, and publish
          -- density during warm-up too — otherwise the FIRST transition line of the run
          -- would report avPopAtStart=0 and read as SPARSE at a packed club.
          writeIORef rpPrevCensusRef (Just (rcNow rc, rpsIdx st))
          atomicModifyIORef' rpPopRef (\_ -> (rcAvRoots rc, ()))
          pure []
        else do
          prev <- readIORef rpPrevCensusRef
          writeIORef rpPrevCensusRef (Just (rcNow rc, rpsIdx st))
          -- Publish density for the next transition line (cross-thread; Int).
          atomicModifyIORef' rpPopRef (\_ -> (rcAvRoots rc, ()))
          au <- readIORef rpAuCountRef
          aub <- readIORef rpAuBytesRef
          thr <- readIORef rpThrCountRef
          thrb <- readIORef rpThrBytesRef
          mAcc <- readIORef rpAccRef
          let idx = rpsIdx st
              -- The interval [prevCensus, now] lies wholly inside one phase only if the
              -- previous census saw the SAME index.
              straddles = case prev of
                Just (_, pi') -> pi' /= idx
                Nothing       -> True
              fresh = RPAcc
                { accIdx = idx, accPhase = rpsPhase st
                , accT0 = rcNow rc, accT1 = rcNow rc
                , accSamples = 0, accMixed = 0
                , accChSum = 0, accChMin = maxBound, accChMax = minBound
                , accPopSum = 0, accPopMin = maxBound, accPopMax = minBound
                , accPopDense = 0
                , accObjRawSum = 0
                , accReachMax = 0, accReachP90 = 0
                , accFarExp = 0
                , accArrN = 0, accArrM = 0, accArrF = 0, accArrW = 0
                , accRmoI0 = rcRmoIssued rc, accRmoR0 = rcRmoReply rc
                , accRmoI1 = rcRmoIssued rc, accRmoR1 = rcRmoReply rc
                , accPpsSum = 0
                , accAu0 = au, accAuB0 = aub, accThr0 = thr, accThrB0 = thrb
                , accWireOn = rcWireOn rc
                }
              addSample a counted = a
                { accT1 = rcNow rc
                , accSamples = accSamples a + (if counted then 1 else 0)
                , accMixed = accMixed a + (if counted then 0 else 1)
                , accChSum = accChSum a + (if counted then rcChildless rc else 0)
                , accChMin = if counted then min (accChMin a) (rcChildless rc) else accChMin a
                , accChMax = if counted then max (accChMax a) (rcChildless rc) else accChMax a
                , accPopSum = accPopSum a + (if counted then rcAvRoots rc else 0)
                , accPopMin = if counted then min (accPopMin a) (rcAvRoots rc) else accPopMin a
                , accPopMax = if counted then max (accPopMax a) (rcAvRoots rc) else accPopMax a
                , accPopDense = accPopDense a
                    + (if counted && rcAvRoots rc >= radiusProbePopMin then 1 else 0)
                , accObjRawSum = accObjRawSum a + (if counted then rcObjRaw rc else 0)
                -- Reach takes the MAX even on a straddling sample: "was anything ever
                -- out there during this phase" is a question about the venue, not a
                -- rate, so excluding a mixed interval would only hide exposure.
                , accReachMax = max (accReachMax a) (rcAvDistMax rc)
                , accReachP90 = max (accReachP90 a) (rcAvDistP90 rc)
                , accFarExp = accFarExp a + (if counted then rcFarChildless rc else 0)
                , accArrN = accArrN a + (if counted then rcArrNear rc else 0)
                , accArrM = accArrM a + (if counted then rcArrMid rc else 0)
                , accArrF = accArrF a + (if counted then rcArrFar rc else 0)
                , accArrW = accArrW a + (if counted then rcArrWide rc else 0)
                , accRmoI1 = rcRmoIssued rc, accRmoR1 = rcRmoReply rc
                , accPpsSum = accPpsSum a + (if counted then rcRxPps rc else 0)
                , accWireOn = accWireOn a && rcWireOn rc
                }
          case mAcc of
            Just a | accIdx a == idx -> do
              writeIORef rpAccRef (Just $! addSample a (not straddles))
              pure []
            Just a -> do
              -- Phase completed. The straddling sample is charged to the OLD phase as
              -- `mixed` (excluded from every rate) and the new accumulator starts clean.
              let closed = addSample a False
              writeIORef rpAccRef (Just $! fresh { accAu0 = au, accAuB0 = aub
                                                 , accThr0 = thr, accThrB0 = thrb })
              pure [summaryLine closed au aub thr thrb]
            Nothing -> do
              writeIORef rpAccRef (Just $! fresh)
              pure []

summaryLine :: RPAcc -> Int -> Int -> Int -> Int -> String
summaryLine a au aub thr thrb =
  "[RADIUS-PROBE-SUMMARY] idx=" ++ show (accIdx a)
  ++ " name=" ++ rpPhaseName (accPhase a)
  ++ " durSec=" ++ f1 (accT1 a - accT0 a)
  ++ " samples=" ++ show (accSamples a)
  ++ " mixed=" ++ show (accMixed a)
  ++ " childlessMean=" ++ f2 chMean
  ++ " childlessMin=" ++ show (if accSamples a == 0 then 0 else accChMin a)
  ++ " childlessMax=" ++ show (if accSamples a == 0 then 0 else accChMax a)
  -- THE SECOND AXIS. popClass is derived from the phase MEAN, and denseSamples says
  -- how much of the phase actually sat in the dense regime — a phase that averages 66
  -- because it ran 40→92 is not the same evidence as one that held at 66 throughout,
  -- and the reader must be able to tell those apart without the raw census lines.
  ++ " avPopMean=" ++ f2 popMean
  ++ " avPopMin=" ++ show (if accSamples a == 0 then 0 else accPopMin a)
  ++ " avPopMax=" ++ show (if accSamples a == 0 then 0 else accPopMax a)
  ++ " denseSamples=" ++ show (accPopDense a)
  -- OBJRAW MEAN — the announced-object channel (rcObjRaw), per-phase mean over clean
  -- samples. The 08-18 dose-response ran entirely on this; it now self-reports instead
  -- of being reconstructed from [VIS]. NODATA phase (n==0) reports 0.00, like the others.
  ++ " objRawMean=" ++ f2 objRawMean
  -- A phase with no CLEAN sample has no population reading, and calling that SPARSE
  -- would quietly demote it into the control pool on the strength of a mean of zero.
  -- NODATA is a third state and the reader must see it as one.
  ++ " popClass=" ++ (if n == 0 then "NODATA" else rpPopClass (round popMean))
  ++ " popMin=" ++ show radiusProbePopMin
  -- VENUE REACH. If avDistMax never clears the far band, this phase had no population
  -- at risk and cannot produce a null — see accReachMax.
  ++ " avDistMax=" ++ f1 (realToFrac (accReachMax a))
  ++ " avDistP90=" ++ f1 (realToFrac (accReachP90 a))
  ++ " farBandM=" ++ f1 (realToFrac radiusProbeFarBandM)
  ++ " arrNear=" ++ show (accArrN a)
  ++ " arrMid=" ++ show (accArrM a)
  ++ " arrFar=" ++ show (accArrF a)
  ++ " arrWide=" ++ show (accArrW a)
  ++ " arrBeyondBand=" ++ show beyond
  ++ " farExposure=" ++ show (accFarExp a)
  ++ " farHazardPer60s=" ++ f4 hazard
  ++ " rmoIssued=" ++ show (accRmoI1 a - accRmoI0 a)
  ++ " rmoReply=" ++ show (accRmoR1 a - accRmoR0 a)
  ++ " rxPps=" ++ f1 ppsMean
  ++ " auQueued=" ++ show (au - accAu0 a)
  ++ " auBytes=" ++ show (aub - accAuB0 a)
  ++ " thrQueued=" ++ show (thr - accThr0 a)
  ++ " thrBytes=" ++ show (thrb - accThrB0 a)
  ++ " wire=" ++ (if accWireOn a then "on" else "off-replay")
  where
    n = accSamples a
    chMean | n == 0 = 0
           | otherwise = fromIntegral (accChSum a) / fromIntegral n :: Double
    popMean | n == 0 = 0
            | otherwise = fromIntegral (accPopSum a) / fromIntegral n :: Double
    objRawMean | n == 0 = 0
               | otherwise = fromIntegral (accObjRawSum a) / fromIntegral n :: Double
    ppsMean | n == 0 = 0
            | otherwise = accPpsSum a / fromIntegral n
    beyond = accArrF a + accArrW a
    dur = accT1 a - accT0 a
    -- THE VERDICT SCALAR. Arrivals beyond the 53.2 m band, per far-childless root,
    -- per 60 s of phase. Exposure-normalised because childless population differs
    -- between phases and a raw count would reward whichever phase was busiest.
    hazard | accFarExp a <= 0 || dur <= 0 = 0
           | otherwise = fromIntegral beyond
                           / (fromIntegral (accFarExp a) / fromIntegral (max 1 n))
                           / dur * 60 :: Double

-- ---------------------------------------------------------------------------
-- Small helpers (kept local: this module must not pull in new dependencies)
-- ---------------------------------------------------------------------------

envInt :: String -> Int -> Int -> Int -> Int
envInt name dflt lo hi = unsafePerformIO $ do
  mv <- lookupEnv name
  pure $ case mv >>= \s -> case reads s of { [(n, "")] -> Just n; _ -> Nothing } of
    Just n  -> max lo (min hi n)
    Nothing -> dflt

envDouble :: String -> Double -> Double -> Double -> Double
envDouble name dflt lo hi = unsafePerformIO $ do
  mv <- lookupEnv name
  pure $ case mv >>= readD of
    Just d  -> max lo (min hi d)
    Nothing -> dflt
  where
    readD s = case reads s of
      [(d, "")] -> Just d
      _         -> case reads (s ++ ".0") of
        [(d, "")] -> Just d
        _         -> Nothing

norm3 :: (Float, Float, Float) -> (Float, Float, Float)
norm3 (x, y, z) =
  let l = sqrt (x*x + y*y + z*z)
  in if l < 1e-6 then (1, 0, 0) else (x/l, y/l, z/l)

clampF :: Float -> Float -> Float -> Float
clampF lo hi v = max lo (min hi v)

showInt :: Float -> String
showInt f = show (round f :: Int)

stripPfx :: String -> String -> Maybe String
stripPfx [] s = Just s
stripPfx _ [] = Nothing
stripPfx (p:ps) (c:cs) | p == c = stripPfx ps cs
                       | otherwise = Nothing

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, [])     -> [a]
  (a, _:rest) -> a : splitOn c rest

trim :: String -> String
trim = dropWhile (== ' ') . reverse . dropWhile (== ' ') . reverse

intercalate' :: String -> [String] -> String
intercalate' _ []       = ""
intercalate' sep (x:xs) = foldl' (\acc y -> acc ++ sep ++ y) x xs

f1 :: Double -> String
f1 v = showFFloat (Just 1) v ""

f2 :: Double -> String
f2 v = showFFloat (Just 2) v ""

f4 :: Double -> String
f4 v = showFFloat (Just 4) v ""
