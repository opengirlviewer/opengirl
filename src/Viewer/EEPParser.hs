{-# LANGUAGE BangPatterns #-}
-- | Parse Windlight / EEP environment settings from sim capabilities.
--
-- Supports TWO formats:
--   1. Legacy Windlight (EnvironmentSettings cap) — lightnorm vector
--   2. Modern EEP (ExtEnvironment cap) — sun_rotation quaternion
--
-- Coordinate conversion: SL uses Z-up (X=East, Y=North, Z=Up).
-- Our engine uses Y-up (X=East, Y=Up, Z=South).
module Viewer.EEPParser
  ( parseEnvironmentSettings
  , parseExtEnvironment
  , parseSkySettings
  , parseWaterSettings
  , defaultSkyParams
  , defaultWaterParams
    -- * The sun's light on things
  , fullSunLight
  , limitSunLight
  , sunLimitFactor
    -- * Day/night cycle (LLSettingsDay)
  , DayCycle(..)
  , SkyKeyframe(..)
  , parseDayCycleSky
  , dayPosition
  , interpSkyAt
  , interpSkyAtPos
  , interpSkyAtAltitude
  , interpSkyAtPosAltitude
  , blendSky
    -- * Water over the day (track 0)
  , WaterKeyframe(..)
  , parseWaterDay
  , waterInForce
  , waterDayAt
  , interpWaterAt
  , interpWaterAtPos
  , easeWater
  , stepWaveClock
  , waveClockDay
  , waveClockSpeed
    -- * Handing a sky to another thread
  , workedOutSky
    -- * A region's one fixed sky, kept apart from the sky on show
  , FixedSky
  , newFixedSky
  , keepFixedSky
  , forgetFixedSky
  , coverFixedSky
  , uncoverFixedSky
  ) where

import Control.DeepSeq (rnf)
import LLCommon.LLSD (LLSD(..), mapGet, mapHas, mapKeys, arrayGet, arraySize, asReal, asString, asUUID)
import LLCommon.UUID (LLUUID, defaultWaterNormal, nullUUID, isNull)
import Control.Monad (when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (sortBy)
import Data.Ord (comparing)
import Renderer.Types (SkyParams(..), WaterParams(..))

-- | Parse the full EnvironmentSettings cap response (legacy Windlight).
--
-- Expected LLSD structure:
--
-- > Array [ Map { "skySettings" -> Array [ Map { ... } ]
-- >             , "waterSettings" -> Map { ... } } ]
{-# INLINE parseEnvironmentSettings #-}
parseEnvironmentSettings :: LLSD -> Maybe (SkyParams, WaterParams)
parseEnvironmentSettings llsd = do
  let outerMap = case llsd of
        LLSDArray _  -> arrayGet 0 llsd
        LLSDMap _    -> llsd
        _            -> LLSDUndefined
  case outerMap of
    LLSDMap _ -> do
      let skyLLSD = case mapGet "skySettings" outerMap of
            LLSDArray _  -> arrayGet 0 (mapGet "skySettings" outerMap)
            LLSDMap _    -> mapGet "skySettings" outerMap
            _            -> LLSDUndefined
      let waterLLSD = mapGet "waterSettings" outerMap
      case skyLLSD of
        LLSDMap _ -> Just (parseSkySettings skyLLSD, parseWaterSettings waterLLSD)
        _         -> Nothing
    _ -> Nothing

-- | Parse the ExtEnvironment cap response (modern EEP).
--
-- Expected LLSD structure:
--
-- > Map { "environment" -> Map { "sky" -> Map { "sun_rotation" -> Array[x,y,z,w], ... }
-- >                            , "water" -> Map { ... } }
-- >     , "track_altitudes" -> Array [...] }
--
-- Also handles alternate layouts where sky is nested under day_cycle or
-- where the environment map is at the top level.
{-# INLINE parseExtEnvironment #-}
parseExtEnvironment :: LLSD -> Maybe (SkyParams, WaterParams)
parseExtEnvironment llsd = case llsd of
  LLSDMap _ ->
    let env = mapGet "environment" llsd
    in case env of
      LLSDMap _ ->
        -- Try direct sky/water under environment
        let skyLLSD = findSkyMap env
        in case skyLLSD of
          Just skyMap -> Just (parseSkySettings skyMap, firstWater llsd)
          Nothing -> Nothing
      _ ->
        -- Maybe the top-level IS the environment (some sims)
        let skyLLSD = findSkyMap llsd
        in case skyLLSD of
          Just skyMap -> Just (parseSkySettings skyMap, firstWater llsd)
          Nothing -> Nothing
  LLSDArray _ -> parseExtEnvironment (arrayGet 0 llsd)
  _ -> Nothing

-- | Find sky settings map in an environment container.
-- Checks: "sky", "daycycle" -> first entry, skySettings, etc.
findSkyMap :: LLSD -> Maybe LLSD
findSkyMap env =
  let sky = mapGet "sky" env
  in case sky of
    LLSDMap _ -> Just sky
    LLSDArray _ -> case arrayGet 0 sky of
      LLSDMap _ -> Just (arrayGet 0 sky)
      _ -> Nothing
    _ ->
      -- Try day_cycle -> frames -> first frame's sky settings.
      -- bug-fsi-cloudy-sky 2026-05-17: real SL ExtEnvironment responses nest
      -- sky data at environment.day_cycle.frames["<frame_id>"]. The frame value
      -- IS the sky-settings map directly (keys like absorption_config,
      -- cloud_color, cloud_pos_density1, sun_rotation, etc.). Earlier parser
      -- bailed with "too complex to iterate without mapKeys" — now uses
      -- mapKeys to grab the first frame. TODO: time-of-day-aware frame
      -- selection (currently uses arbitrary first frame, which is fine for
      -- static day-cycle but loses time-of-day variation).
      let dc = mapGet "day_cycle" env
          frames = mapGet "frames" dc
      in case frames of
        LLSDMap _ ->
          -- type-blind-frame-fix: real EEP day_cycle.frames maps contain BOTH
          -- sky- and water-type frames. Prefer a sky-typed frame instead of the
          -- alphabetical first key (which could be a water frame picked by accident).
          let isSkyTyped k = let f = mapGet k frames
                             in mapHas "sun_rotation" f || asString (mapGet "type" f) == "sky"
              chosen = case filter isSkyTyped (mapKeys frames) of
                         (k:_) -> Just k
                         []    -> case mapKeys frames of { (k:_) -> Just k; [] -> Nothing }
          in case chosen of
               Just firstKey -> case mapGet firstKey frames of
                                  m@(LLSDMap _) -> Just m
                                  _             -> Nothing
               Nothing -> Nothing
        _ ->
          -- Try skySettings (legacy wrapper inside EEP response)
          let ss = mapGet "skySettings" env
          in case ss of
            LLSDArray _ -> case arrayGet 0 ss of
              LLSDMap _ -> Just (arrayGet 0 ss)
              _ -> Nothing
            LLSDMap _ -> Just ss
            _ -> Nothing

-- | One water keyframe: day-cycle time (0..1) and the water it asks for.
data WaterKeyframe = WaterKeyframe
  { wkfTime  :: !Float
  , wkfWater :: !WaterParams
  } deriving (Eq, Show)

-- | The water a region's or parcel's reply asks for, over the day; [] when it
-- holds none (the caller then keeps the viewer's own default water).
--
-- A real reply keeps its water in @day_cycle.frames@ beside the sky frames, and
-- track 0 of the cycle says which of them is used when. Older replies carry one
-- @water@ (or @waterSettings@) map at the top; that one wins, as for the sky. A
-- cycle whose track 0 names no usable water falls back to its first water frame.
{-# INLINE parseWaterDay #-}
parseWaterDay :: LLSD -> [WaterKeyframe]
parseWaterDay llsd = case llsd of
  LLSDArray _ -> parseWaterDay (arrayGet 0 llsd)
  LLSDMap _   ->
    let env = case mapGet "environment" llsd of { e@(LLSDMap _) -> e; _ -> llsd }
        dc     = mapGet "day_cycle" env
        frames = mapGet "frames" dc
        direct = [ w | w@(LLSDMap _) <- [mapGet "water" env, mapGet "waterSettings" env] ]
        named  = sortBy (comparing wkfTime)
          [ WaterKeyframe (clampF 0 1 (rf time)) (parseWaterSettings fm)
          | (tv, nm) <- trackEntries (arrayGet 0 (mapGet "tracks" dc))
          , let fm = mapGet nm frames
          , isWaterFrame fm
          , let time = asReal tv
          , not (isNaN time)
          ]
        loose  = [ fm | k <- mapKeys frames, let fm = mapGet k frames, isWaterFrame fm ]
        fixed w = [WaterKeyframe 0 (parseWaterSettings w)]
    in case (direct, named, loose) of
      (w:_, _, _)   -> fixed w
      ([], _:_, _)  -> named
      ([], [], w:_) -> fixed w
      _             -> []
  _ -> []
  where
    isWaterFrame fm = case fm of
      LLSDMap _ -> asString (mapGet "type" fm) == "water" || mapHas "water_fog_density" fm
      _         -> False

-- | Where the water in force comes from, and its values at a region time. A
-- parcel's own water wins over the region's; a parcel that sets only a sky
-- leaves the region's water as it is (held at its value of this moment). Without
-- either it is the viewer's default.
{-# INLINE waterInForce #-}
waterInForce :: LLSD -> Maybe LLSD -> Double -> (String, WaterParams)
waterInForce inForce region tSec = case (has inForce, region) of
  (True, _)               -> ("own", at inForce)
  (_, Just r) | has r     -> ("region", at r)
  _                       -> ("default", defaultWaterParams)
  where
    has = not . null . parseWaterDay
    at reply = case parseDayCycleSky reply of
      Just dc -> interpWaterAt dc tSec
      Nothing -> firstWater reply

-- | The water at the start of the day, or the default when the reply has none.
{-# INLINE firstWater #-}
firstWater :: LLSD -> WaterParams
firstWater llsd = case parseWaterDay llsd of
  (k:_) -> wkfWater k
  []    -> defaultWaterParams

-- | Parse a sky settings map into SkyParams.
-- Handles BOTH legacy Windlight keys (lightnorm) and EEP keys (sun_rotation).
{-# INLINE parseSkySettings #-}
parseSkySettings :: LLSD -> SkyParams
parseSkySettings m = SkyParams
  { spSunDirection       = sunDir
  , spMoonDirection      = moonDir
  , spSunlightColor      = getRGB3 "sunlight_color" m (1.0, 0.95, 0.85)
    -- Modern EEP nests the classic WindLight atmospherics under a "legacy_haze"
    -- submap; older/legacy responses put them at the top level. Read top-level
    -- first, then legacy_haze, then the default — so real region haze/scattering
    -- (which drives the sky's whole character) is used instead of hardcoded
    -- defaults. Ground-truthed against a live FSI-region ExtEnvironment dump.
  , spAmbientColor       = getRGB3 "ambient" m (getRGB3 "ambient" lh (0.15, 0.18, 0.25))
  , spBlueDensity        = getRGB3 "blue_density" m (getRGB3 "blue_density" lh (0.22, 0.38, 0.72))
  , spBlueHorizon        = getRGB3 "blue_horizon" m (getRGB3 "blue_horizon" lh (0.5, 0.6, 0.78))
  , spHazeDensity        = getScalar "haze_density" m (getScalar "haze_density" lh 0.7)
  , spHazeHorizon        = getScalar "haze_horizon" m (getScalar "haze_horizon" lh 0.19)
  , spCloudColor         = getRGB3 "cloud_color" m (0.9, 0.9, 0.9)
  , spCloudShadow        = getScalar "cloud_shadow" m 0.3
  , spCloudScale         = getScalar "cloud_scale" m 0.42
  , spSunScale           = getScalar "sun_scale" m 1.0
  , spGamma              = getScalar "gamma" m 1.0
  , spGlow               = getRGB3 "glow" m (5.0, 0.001, -0.48)
  , spMaxY               = convertMaxY (getScalar "max_y" m 1605.0)
  , spDensityMultiplier  = getScalar "density_multiplier" m (getScalar "density_multiplier" lh 0.00018)
  , spDistanceMultiplier = getScalar "distance_multiplier" m (getScalar "distance_multiplier" lh 0.8)
  , spMoonBrightness     = moonBr
  , spStarBrightness     = convertStarBrightness (getScalarDirect "star_brightness" m 0.0)
  , spCloudDensity       = cloudDensity
  , spMoonScale          = getScalar "moon_scale" m 1.0
  , spSunTextureId       = getTextureId "sun_id" m
  , spMoonTextureId      = getTextureId "moon_id" m
  }
  where
    lh = mapGet "legacy_haze" m  -- modern-EEP atmospherics submap (may be undefined)
    sunDir@(_, sy, _) = parseSunDirection m
    moonDir = parseMoonDirection m sunDir
    -- fsi-sky-moonbr-fix: epsilon tolerance so a sun_rotation quaternion whose
    -- float-jitter puts sy at ~-6e-7 (horizon) does not false-trigger night-mode
    -- moonBr=2.0 on a daytime scene. Symmetric with the elev>-0.05 dawn/dusk
    -- boundary in CallbackWiring.applyParsedSky.
    moonBr = let supplied = getScalarDirect "moon_brightness" m (-1.0)
             in if supplied >= 0 then supplied
                else if sy < -0.05 then 2.0 else 0.2
    -- bug-fsi-cloudy-sky 2026-05-17: empirical refinement after live FSI dump.
    -- INITIALLY (failed): assumed cloud_pos_density1.b was coverage; FSI dump
    -- shows it's [1, 0.526, 1] for default sunny day = noise-position triple
    -- not coverage. CORRECTED: use cloud_shadow as coverage proxy. SL semantics:
    --   cloud_shadow ≈ 0.2-0.4  → mostly clear (FSI sends 0.27)
    --   cloud_shadow ≈ 0.4-0.6  → partly cloudy
    --   cloud_shadow ≈ 0.7-0.9  → heavily cloudy
    --   cloud_shadow ≈ 0.9-1.0  → overcast
    -- Monotonic proxy (heavy clouds cast heavier shadows). Our shader scales
    -- procedural cloud coverage by this value so FSI's 0.27 maps to ~light
    -- wispy clouds instead of fixed-default heavy coverage.
    cloudDensity = max 0.0 (min 1.0 (getScalar "cloud_shadow" m 0.5))

-- | Parse sun direction — tries EEP quaternion first, then Windlight lightnorm.
{-# INLINE parseSunDirection #-}
parseSunDirection :: LLSD -> (Float, Float, Float)
parseSunDirection m
  -- EEP format: sun_rotation quaternion [x, y, z, w]
  -- Fix#3 Path A: bang each asReal result so quaternion components are NF
  -- at decode-time, not lazy thunks retaining mapGet/arrayGet-derived LLSD.
  | hasKey "sun_rotation" m =
      let q = mapGet "sun_rotation" m
          !qx = rf (asReal (arrayGet 0 q))
          !qy = rf (asReal (arrayGet 1 q))
          !qz = rf (asReal (arrayGet 2 q))
          !qw = rf (asReal (arrayGet 3 q))
          -- Rotate (1, 0, 0) by quaternion in SL coords (Z-up).
          -- Matches Firestorm convention: LLSettingsSky::getSunDirection() does
          -- LLVector3::x_axis * sunquat. For FSGW Midday EEP with sun_rotation
          -- (0,-0.707,0,0.707), this yields SL (0,0,1) = sun-at-zenith (correct).
          -- v' = q * v * q^-1 expanded for v = (1,0,0):
          !slX = 1.0 - 2.0 * (qy * qy + qz * qz)
          !slY = 2.0 * (qx * qy + qw * qz)
          !slZ = 2.0 * (qx * qz - qw * qy)
      in slToEngine slX slY slZ
  -- Legacy Windlight: lightnorm vector [x, y, z, w]
  | hasKey "lightnorm" m =
      let lnorm = mapGet "lightnorm" m
          !slX = rf (asReal (arrayGet 0 lnorm))
          !slY = rf (asReal (arrayGet 1 lnorm))
          !slZ = rf (asReal (arrayGet 2 lnorm))
      in slToEngine slX slY slZ
  | otherwise = (0.3, 0.6, 0.2)

-- | Parse moon direction — tries EEP quaternion, otherwise negate sun.
{-# INLINE parseMoonDirection #-}
parseMoonDirection :: LLSD -> (Float, Float, Float) -> (Float, Float, Float)
parseMoonDirection m (sx, sy, sz)
  -- Fix#3 Path A: bang each asReal result; same rationale as parseSunDirection.
  | hasKey "moon_rotation" m =
      let q = mapGet "moon_rotation" m
          !qx = rf (asReal (arrayGet 0 q))
          !qy = rf (asReal (arrayGet 1 q))
          !qz = rf (asReal (arrayGet 2 q))
          !qw = rf (asReal (arrayGet 3 q))
          -- Rotate (1, 0, 0) by quaternion — same FS convention as parseSunDirection.
          !slX = 1.0 - 2.0 * (qy * qy + qz * qz)
          !slY = 2.0 * (qx * qy + qw * qz)
          !slZ = 2.0 * (qx * qz - qw * qy)
      in slToEngine slX slY slZ
  | otherwise = (negate sx, negate sy, negate sz)

-- | Convert an SL direction (X=East, Y=North, Z=Up) to the engine frame, normalized.
-- Same axes as the scene and the camera (Viewer.Camera.slToEnginePos):
-- engine X = -SL Y (south), engine Y = SL Z (up), engine Z = -SL X (west).
-- [SUNFRAME lane-HPSCENE 2026-12-14] was (slX, slZ, -slY): every EEP sun/moon,
-- the directional light and the shadows were drawn rotated 90 deg about up.
{-# INLINE slToEngine #-}
slToEngine :: Float -> Float -> Float -> (Float, Float, Float)
slToEngine slX slY slZ =
  let ex = negate slY   -- SL Y (north) → engine -X
      ey = slZ          -- SL Z (up)    → engine Y (up)
      ez = negate slX   -- SL X (east)  → engine -Z
      len = sqrt (ex*ex + ey*ey + ez*ez)
  in if len > 0.001
     then (ex / len, ey / len, ez / len)
     else (0.3, 0.6, 0.2)

-- | Parse a Windlight water settings map into WaterParams.
--
-- Defaults track FSGW "EEP Water - Sparkling Depths" reference values
-- (water-arc Phase 1 ground-truth from the FSI EEP dump):
--   water_fog_color = (0.05, 0.18, 0.27), water_fog_density = 1.07,
--   fresnel_offset = 0.48, fresnel_scale = 1.0,
--   normal_scale = (0, 4.3, 4.4), scale_above = 0.38, scale_below = 0.15.
{-# INLINE parseWaterSettings #-}
parseWaterSettings :: LLSD -> WaterParams
parseWaterSettings m = case m of
  LLSDMap _ -> WaterParams
    { wpWaterHeight      = 20.0
    , wpFogColor         = triple ["waterFogColor", "water_fog_color"] 1 (wpFogColor def)
    , wpFogDensity       = num ["waterFogDensity", "water_fog_density", "water_fog_density_exponent"]
                             0.001 100 (wpFogDensity def)
    , wpNormalScale      = case mapGet "normScale" m of
                             v | Just !x <- number 0 10 v, not (isArray v) -> (x, x, x)
                             _ -> triple ["normScale", "normal_scale"] 10 (wpNormalScale def)
    , wpFresnelScale     = num ["fresnelScale", "fresnel_scale"] 0 1 (wpFresnelScale def)
    , wpFresnelOffset    = num ["fresnelOffset", "fresnel_offset"] 0 1 (wpFresnelOffset def)
    , wpPhaseTime        = 0.0
    , wpBlurMultiplier   = num ["blurMultiplier", "blur_multiplier"] (-0.5) 0.5 (wpBlurMultiplier def)
    , wpWaveDir1         = pair ["wave1Dir", "wave1_direction", "normal_map_wave1"] (wpWaveDir1 def)
    , wpWaveDir2         = pair ["wave2Dir", "wave2_direction", "normal_map_wave2"] (wpWaveDir2 def)
    , wpScaleAbove       = num ["scaleAbove", "scale_above"] 0 3 (wpScaleAbove def)
    , wpScaleBelow       = num ["scaleBelow", "scale_below"] 0 3 (wpScaleBelow def)
    , wpUnderwaterFogMod = num ["underwaterFogMod", "underWaterFogMod", "underwater_fog_mod"]
                             0 20 (wpUnderwaterFogMod def)
    -- The standard wave picture counts as none: our own waves stand in for it.
    , wpWaveTextureId    = let own = getTextureId "normal_map" m
                           in if own == defaultWaterNormal then nullUUID else own
    }
  _ -> defaultWaterParams
  where
    def = defaultWaterParams
    isArray v = case v of { LLSDArray _ -> True; _ -> False }
    -- A usable number, held to the range the setting may have. Zero counts: flat
    -- or black water is a creator's choice. Text, NaN or nothing does not.
    number :: Double -> Double -> LLSD -> Maybe Float
    number lo hi v = case v of
      LLSDReal r | isNaN r   -> Nothing
                 | otherwise -> Just (rf (max lo (min hi r)))
      LLSDInteger i -> Just (rf (max lo (min hi (fromIntegral i))))
      LLSDArray _   -> number lo hi (arrayGet 0 v)
      _             -> Nothing
    firstOf fallback found = case found of { (x:_) -> x; [] -> fallback }
    num keys lo hi fallback =
      firstOf fallback [ x | k <- keys, Just !x <- [number lo hi (mapGet k m)] ]
    triple keys hi fallback = firstOf fallback
      [ (x, y, z)
      | k <- keys, let v = mapGet k m, isArray v
      , Just !x <- [number 0 hi (arrayGet 0 v)]
      , Just !y <- [number 0 hi (arrayGet 1 v)]
      , Just !z <- [number 0 hi (arrayGet 2 v)] ]
    pair keys fallback = firstOf fallback
      [ (x, y)
      | k <- keys, let v = mapGet k m, isArray v
      , Just !x <- [number (-20) 20 (arrayGet 0 v)]
      , Just !y <- [number (-20) 20 (arrayGet 1 v)] ]

-- | Default sky parameters (matches SkyCompute.hs hardcoded defaults).
{-# INLINE defaultSkyParams #-}
defaultSkyParams :: SkyParams
defaultSkyParams = SkyParams
  { spSunDirection       = (0.3, 0.6, 0.2)
  , spMoonDirection      = (-0.3, -0.6, -0.2)
  , spSunlightColor      = (1.0, 0.95, 0.85)
  , spAmbientColor       = (0.15, 0.18, 0.25)
  , spBlueDensity        = (0.22, 0.38, 0.72)
  , spBlueHorizon        = (0.5, 0.6, 0.78)
  , spHazeDensity        = 0.7
  , spHazeHorizon        = 0.19
  , spCloudColor         = (0.9, 0.9, 0.9)
  , spCloudShadow        = 0.3
  , spCloudScale         = 0.42
  , spSunScale           = 1.0
  , spGamma              = 1.0
  , spGlow               = (5.0, 0.001, -0.48)
  , spMaxY               = 1.6
  , spDensityMultiplier  = 0.00018
  , spDistanceMultiplier = 0.8
  , spMoonBrightness     = 0.2
  , spStarBrightness     = 0.0
  , spCloudDensity       = 0.5  -- bug-fsi-cloudy-sky: matches prior fixed-coverage shader behavior; EEP-loaded sims override via cloud_pos_density1.b.
  , spMoonScale          = 1.0
  , spSunTextureId       = nullUUID
  , spMoonTextureId      = nullUUID
  }

-- | Default water parameters (track FSGW "Sparkling Depths" reference).
{-# INLINE defaultWaterParams #-}
defaultWaterParams :: WaterParams
defaultWaterParams = WaterParams
  { wpWaterHeight      = 20.0
  , wpFogColor         = (0.05, 0.18, 0.27)
  , wpFogDensity       = 1.07
  , wpNormalScale      = (0.0, 4.3, 4.4)
  , wpFresnelScale     = 1.0
  , wpFresnelOffset    = 0.48
  , wpPhaseTime        = 0.0
  , wpBlurMultiplier   = 0.04
  , wpWaveDir1         = (-1.61, 0.57)
  , wpWaveDir2         = (1.14, -1.56)
  , wpScaleAbove       = 0.38
  , wpScaleBelow       = 0.15
  , wpUnderwaterFogMod = 0.0
  , wpWaveTextureId    = nullUUID
  }

-- ---- Day/night cycle (LLSettingsDay) ----
--
-- An EEP ExtEnvironment response for a region that runs a day cycle carries a
-- @day_cycle@ map with @frames@ (name -> settings block) and @tracks@ (an array
-- of tracks: track 0 = water, tracks 1..4 = sky by altitude). Each track is an
-- array of keyframes @{ key_keyframe: 0..1, key_name: <ref into frames> }@.
-- The region day position is @fmod(regionTime + day_offset, day_length)/day_length@;
-- the current sky is the component-blend of the two bracketing keyframes.

-- | A single sky keyframe: normalized day-cycle time (0..1) + its parsed sky.
data SkyKeyframe = SkyKeyframe
  { skfTime :: !Float
  , skfSky  :: !SkyParams
  }

-- | A parsed EEP day cycle. @dcFrames@ retains the ground-track view used by
-- pre-altitude callers; @dcSkyTracks@ preserves sky tracks 1..4 positionally
-- (including empty tracks), and @dcTrackAltitudes@ holds their three transition
-- heights in metres. The settings worker hands it to the render thread, so
-- 'parseDayCycleSky' leaves no work in it that both threads could start. The PIN
-- class of that hand-over stands at
-- CallbackWiring.applyEnvironmentToExistingRenderer:
-- PIN_SOLE_FORCER(eep-effective-environment) for the working out, then
-- PIN_SEQ(eep-apply -> frame-read).
data DayCycle = DayCycle
  { dcFrames         :: ![SkyKeyframe]
  , dcSkyTracks      :: ![[SkyKeyframe]]
  , dcTrackAltitudes :: ![Float]
  , dcWaterFrames    :: ![WaterKeyframe]  -- ^ track 0; [] = the reply holds no water
  , dcDayLength      :: !Float  -- ^ seconds (EEP day_length; default 14400 = 4h SL day)
  , dcDayOffset      :: !Float  -- ^ seconds (EEP day_offset; default 57600)
  }

-- | Parse the sky day cycle from an ExtEnvironment LLSD response. A lone
-- single-keyframe ground track remains a static environment, as before. Two or
-- more altitude tracks are a cycle even when each track contains one fixed sky,
-- and so is water that changes over the day under one fixed sky.
{-# INLINE parseDayCycleSky #-}
parseDayCycleSky :: LLSD -> Maybe DayCycle
parseDayCycleSky llsd = case llsd of
  LLSDArray _ -> parseDayCycleSky (arrayGet 0 llsd)
  LLSDMap _   ->
    let env0 = mapGet "environment" llsd
        env  = case env0 of { LLSDMap _ -> env0; _ -> llsd }
        dc   = mapGet "day_cycle" env
    in case dc of
      LLSDMap _ ->
        let frames = mapGet "frames" dc
            tracks = mapGet "tracks" dc
        in case (frames, tracks) of
          (LLSDMap _, LLSDArray _) ->
            let skyTracks =
                  [ sortBy (comparing skfTime)
                      (trackKeyframes frames (arrayGet i tracks))
                  | i <- [1 .. arraySize tracks - 1]
                  ]
                nonEmptyTracks = filter (not . null) skyTracks
                groundFrames = firstNonEmpty skyTracks
                hasTimedTrack = any ((>= 2) . length) skyTracks
                hasAltitudeTracks = length nonEmptyTracks >= 2
                waterFrames = parseWaterDay llsd
                hasTimedWater = length waterFrames >= 2
            in case groundFrames of
              Just ground
                | hasTimedTrack || hasAltitudeTracks || hasTimedWater -> Just $! DayCycle
                    { dcFrames         = ground
                    , dcSkyTracks      = workedOut (rnf . map skyNumbers) skyTracks
                    , dcTrackAltitudes = workedOut rnf (lookupTrackAltitudes llsd env)
                    , dcWaterFrames    = workedOut waterNumbers waterFrames
                    , dcDayLength      = lookupSeconds "day_length" env dc 14400.0
                    , dcDayOffset      = lookupSeconds "day_offset" env dc 57600.0
                    }
              _ -> Nothing
          _ -> Nothing
      _ -> Nothing
  _ -> Nothing

-- | A list that is worked out to the last number of its last entry as soon as
-- anyone looks at it.
{-# INLINE workedOut #-}
workedOut :: (a -> ()) -> [a] -> [a]
workedOut numbers entries = rnf (map numbers entries) `seq` entries

-- | The fields of a keyframe are strict, but not the numbers inside its tuples.
{-# INLINE waterNumbers #-}
waterNumbers :: WaterKeyframe -> ()
waterNumbers (WaterKeyframe _ w) =
  rnf (wpFogColor w, wpNormalScale w, wpWaveDir1 w, wpWaveDir2 w)

{-# INLINE skyNumbers #-}
skyNumbers :: SkyKeyframe -> ()
skyNumbers (SkyKeyframe _ s) = workedOutSky s `seq` ()

-- | A sky that is worked out to its last number as soon as anyone looks at it.
{-# INLINE workedOutSky #-}
workedOutSky :: SkyParams -> SkyParams
workedOutSky s = rnf
  [ spSunDirection s, spMoonDirection s, spSunlightColor s, spAmbientColor s
  , spBlueDensity s, spBlueHorizon s, spCloudColor s, spGlow s ] `seq` s

-- | The sun's light on things when a sky's sunlight is 1: every sky's colour is
-- handed to the light list three times as strong (EnvironmentParams, epSunColor).
{-# INLINE fullSunLight #-}
fullSunLight :: Float
fullSunLight = 3

-- | The sun's light on things, held at 'fullSunLight'. A sky may carry a sun
-- above 1: Second Life's own Midday has (1.74, 1.74, 1.93), saved region skies go
-- up to 2.84, and light like that bleaches skin, cloth and ground white. When the
-- largest of the three parts is above the limit, all three are divided by the
-- same number, so the sun keeps its colour. Any other light comes back as it is,
-- bit for bit. The Second Life viewer holds every sky's sun the same way (release
-- 26.4, e960123, indra/newview/pipeline.cpp:5792-5797: divided by its largest
-- part when that is above 1).
--
-- Only for what the sun shines ON. The sky itself, its clouds and what the water
-- mirrors of them keep the sky's own colour.
{-# INLINE limitSunLight #-}
limitSunLight :: (Float, Float, Float) -> (Float, Float, Float)
limitSunLight light@(r, g, b)
  | top > fullSunLight = (held r, held g, held b)
  | otherwise          = light
  where
    top = max r (max g b)
    held part = part / top * fullSunLight

-- | How far 'limitSunLight' turns a light down: 1 = not at all.
{-# INLINE sunLimitFactor #-}
sunLimitFactor :: (Float, Float, Float) -> Float
sunLimitFactor (r, g, b)
  | top > fullSunLight = fullSunLight / top
  | otherwise          = 1
  where top = max r (max g b)

-- | First non-empty sky track, preserving the old first-usable-track fallback
-- when track 1 is absent or malformed.
{-# INLINE firstNonEmpty #-}
firstNonEmpty :: [[a]] -> Maybe [a]
firstNonEmpty [] = Nothing
firstNonEmpty (xs:xss)
  | null xs   = firstNonEmpty xss
  | otherwise = Just xs

-- | Look up a seconds value under @env@, then @day_cycle@, else a default.
{-# INLINE lookupSeconds #-}
lookupSeconds :: String -> LLSD -> LLSD -> Float -> Float
lookupSeconds key env dc def =
  let a = getScalarDirect key env 0
  in if a > 0 then a
     else let b = getScalarDirect key dc 0
          in if b > 0 then b else def

-- | Transition altitudes can be carried by the environment wrapper or, in
-- alternate layouts, by the response root. Preserve their positional order:
-- altitude 0 starts sky track 2, altitude 1 starts track 3, and so on.
{-# INLINE lookupTrackAltitudes #-}
lookupTrackAltitudes :: LLSD -> LLSD -> [Float]
lookupTrackAltitudes root env =
  let envValues = mapGet "track_altitudes" env
      values = case envValues of
        LLSDArray _ -> envValues
        _           -> mapGet "track_altitudes" root
  in case values of
       LLSDArray _ ->
         [ realToFrac (asReal (arrayGet i values))
         | i <- [0 .. arraySize values - 1]
         ]
       _ -> []

-- | Turn a track (array of @{key_keyframe,key_name}@) into sky keyframes,
-- keeping only entries whose referenced frame is a valid sky-settings map.
{-# INLINE trackKeyframes #-}
trackKeyframes :: LLSD -> LLSD -> [SkyKeyframe]
trackKeyframes frames track =
  [ SkyKeyframe (realToFrac (asReal tv)) (parseSkySettings fm)
  | (tv, nm) <- trackEntries track
  , let fm = mapGet nm frames
  , isSkyFrame fm
  ]
  where
    isSkyFrame fm = case fm of
      LLSDMap _ -> mapHas "sun_rotation" fm || mapHas "blue_density" fm
                     || asString (mapGet "type" fm) == "sky"
      _         -> False

-- | A track's entries: when (a number 0..1) and which frame (its name).
{-# INLINE trackEntries #-}
trackEntries :: LLSD -> [(LLSD, String)]
trackEntries track =
  [ (keyframeTime e, keyframeName e)
  | i <- [0 .. arraySize track - 1]
  , let e = arrayGet i track
  ]
  where
    keyframeTime e = let a = mapGet "key_keyframe" e
                     in case a of { LLSDUndefined -> mapGet "key" e; _ -> a }
    keyframeName e = let a = mapGet "key_name" e
                     in case a of { LLSDUndefined -> asString (mapGet "name" e); _ -> asString a }

-- | The region's water at a region time (seconds), on the same clock as the sky.
{-# INLINE interpWaterAt #-}
interpWaterAt :: DayCycle -> Double -> WaterParams
interpWaterAt dc tSec =
  waterDayAt (dcWaterFrames dc) (dayPosition (dcDayLength dc) (dcDayOffset dc) tSec)

-- | The region's water at a day position (0..1), for the time-of-day buttons.
{-# INLINE interpWaterAtPos #-}
interpWaterAtPos :: DayCycle -> Float -> WaterParams
interpWaterAtPos dc = waterDayAt (dcWaterFrames dc)

-- | Blend the two water keyframes around a day position (wrapped into 0..1).
{-# INLINE waterDayAt #-}
-- PIN class: FREE. Pure keyframe interpolation over strict parsed values.
waterDayAt :: [WaterKeyframe] -> Float -> WaterParams
waterDayAt [] _  = defaultWaterParams
waterDayAt [k] _ = wkfWater k
waterDayAt ks@(firstK:_) p0 =
  let pos   = p0 - fromIntegral (floor p0 :: Int)
      lastK = last ks
      (before, after) = span ((<= pos) . wkfTime) ks
      mix ta a tb b = blendWater (if tb <= ta then 0 else clampF 0 1 ((pos - ta) / (tb - ta)))
                                 (wkfWater a) (wkfWater b)
  in case (reverse before, after) of
       (a:_, b:_) -> mix (wkfTime a) a (wkfTime b) b
       ([],  b:_) -> mix (wkfTime lastK - 1) lastK (wkfTime b) b          -- before the day's first
       (a:_, [])  -> mix (wkfTime a) a (wkfTime firstK + 1) firstK        -- after its last
       ([],  [])  -> wkfWater firstK

-- | One frame of the way from the water on the screen to the water that belongs
-- there: most of the way in the first half second, exactly there after a second
-- or so. A region border, a teleport, a parcel or a time-of-day button never
-- swaps one water for another between two frames. Only the wave directions are
-- taken at once, see 'blendWater'.
{-# INLINE easeWater #-}
-- PIN class: FREE. Pure arithmetic over strict parsed values.
easeWater :: Float -> WaterParams -> WaterParams -> WaterParams
easeWater dtSec was wanted
  | shown == wanted = wanted
  | and (zipWith close (numbers shown) (numbers wanted)) = wanted
  | otherwise = blendWater (1 - exp (negate (max 0 dtSec) / 0.2)) shown wanted
  where
    shown = was { wpWaveDir1 = wpWaveDir1 wanted, wpWaveDir2 = wpWaveDir2 wanted
                , wpWaveTextureId = wpWaveTextureId wanted }
    close a b = abs (a - b) <= 0.005 * max 0.1 (abs b)
    numbers w =
      let (r, g, b)    = wpFogColor w
          (nx, ny, nz) = wpNormalScale w
      in [ r, g, b, wpFogDensity w, nx, ny, nz, wpFresnelScale w, wpFresnelOffset w
         , wpBlurMultiplier w, wpScaleAbove w, wpScaleBelow w
         , wpUnderwaterFogMod w, wpWaterHeight w, wpPhaseTime w ]

-- | Seconds on the wave clock until it starts over (4.7 hours): a number that
-- grows for days gets too coarse for smooth waves. engine/shaders/water.vert and
-- water.frag hold the same length: over its last seconds they turn the sea into
-- the one after the start-over, so nothing jumps.
waveClockDay :: Double
waveClockDay = 16384

-- | How fast the waves run: seconds on the wave clock for one real second. This is
-- the only place. 0.96 is what the old clock (0.016 a frame) came to at 60 frames
-- per second; for the speed it had at F frames per second, write 0.016 * F.
waveClockSpeed :: Double
waveClockSpeed = 0.96

-- | The wave clock after one more frame of this many seconds. Real time, so the
-- waves run at one speed at every frame rate. A hitch counts for 0.1 s at most, so
-- the sea doesn't jump.
{-# INLINE stepWaveClock #-}
-- PIN class: FREE. Pure arithmetic.
stepWaveClock :: Double -> Double -> Double
stepWaveClock dtSec t
  | t' >= waveClockDay = t' - waveClockDay
  | otherwise          = t'
  where t' = t + waveClockSpeed * min 0.1 (max 0 dtSec)

-- | The water between two waters (0 -> a, 1 -> b). Every number is blended but the
-- two wave directions, which change over at the middle: the shader has a wave at
-- "speed x the whole wave time", and the speed is the length of its direction. A
-- direction on its way from one water to the other would sweep that product
-- through hundreds of turns, and the waves would race and spin.
{-# INLINE blendWater #-}
blendWater :: Float -> WaterParams -> WaterParams -> WaterParams
blendWater f a b = WaterParams
  { wpWaterHeight      = one wpWaterHeight
  , wpFogColor         = three wpFogColor
  , wpFogDensity       = one wpFogDensity
  , wpNormalScale      = three wpNormalScale
  , wpFresnelScale     = one wpFresnelScale
  , wpFresnelOffset    = one wpFresnelOffset
  , wpPhaseTime        = one wpPhaseTime
  , wpBlurMultiplier   = one wpBlurMultiplier
  , wpWaveDir1         = nearer wpWaveDir1
  , wpWaveDir2         = nearer wpWaveDir2
  , wpScaleAbove       = one wpScaleAbove
  , wpScaleBelow       = one wpScaleBelow
  , wpUnderwaterFogMod = one wpUnderwaterFogMod
  , wpWaveTextureId    = if f < 0.5 then wpWaveTextureId a else wpWaveTextureId b
  }
  where
    -- Banged: the render thread must get numbers, not work left over from here.
    one g   = lerpF f (g a) (g b)
    nearer g = case if f < 0.5 then g a else g b of (!x, !y) -> (x, y)
    three g = let { (x1, y1, z1) = g a; (x2, y2, z2) = g b
                  ; !x = lerpF f x1 x2; !y = lerpF f y1 y2; !z = lerpF f z1 z2 } in (x, y, z)

-- | Where in its day (0..1) a region stands: day length, day offset and the region's clock, all in seconds. The clock
-- counts from 1970 and a Float holds such a number only in steps of 128 seconds: the sums are done in Double, or the sun
-- stands still and jumps every two minutes.
{-# INLINE dayPosition #-}
dayPosition :: Float -> Float -> Double -> Float
dayPosition dayLength dayOffset clock =
  let p = (clock + realToFrac dayOffset) / realToFrac dayLength
  in realToFrac (p - fromIntegral (floor p :: Int))

-- | Interpolate the sky for a given region time (seconds) from the day cycle.
-- Existing callers deliberately retain the ground-track behaviour.
{-# INLINE interpSkyAt #-}
interpSkyAt :: DayCycle -> Double -> SkyParams
interpSkyAt dc tSec =
  blendAtPos (dcFrames dc) (dayPosition (dcDayLength dc) (dcDayOffset dc) tSec)

-- | Interpolate the active sky track at the camera's SL altitude in metres.
-- Track 1 is the ground fallback below the first transition; track 2 covers
-- @[altitude 0, altitude 1)@, and so on. An empty/missing selected track falls
-- back to the first usable (normally ground) track.
{-# INLINE interpSkyAtAltitude #-}
-- PIN class: FREE. Pure track selection and keyframe interpolation over a
-- strict DayCycle snapshot; no renderer state, FFI publication, or IO ownership.
interpSkyAtAltitude :: DayCycle -> Float -> Double -> SkyParams
interpSkyAtAltitude dc cameraAltitude tSec =
  blendAtPos (skyFramesAtAltitude dc cameraAltitude) (dayPosition (dcDayLength dc) (dcDayOffset dc) tSec)

-- | Interpolate the sky at an explicit day-cycle position (0..1), wrapping into
-- range. Used by the manual time-of-day override (Sunrise/Midday/Sunset/Midnight)
-- so the day cycle can be scrubbed independent of the region clock.
{-# INLINE interpSkyAtPos #-}
interpSkyAtPos :: DayCycle -> Float -> SkyParams
interpSkyAtPos dc pos =
  let q = pos - fromIntegral (floor pos :: Int)
  in blendAtPos (dcFrames dc) q

-- | Explicit-position variant of 'interpSkyAtAltitude', used by the manual
-- time-of-day controls while retaining camera-altitude track selection.
{-# INLINE interpSkyAtPosAltitude #-}
interpSkyAtPosAltitude :: DayCycle -> Float -> Float -> SkyParams
interpSkyAtPosAltitude dc cameraAltitude pos =
  let q = pos - fromIntegral (floor pos :: Int)
  in blendAtPos (skyFramesAtAltitude dc cameraAltitude) q

-- | Resolve the positional EEP sky track for an altitude. Threshold equality
-- advances to the upper track, giving the documented half-open intervals.
{-# INLINE skyFramesAtAltitude #-}
skyFramesAtAltitude :: DayCycle -> Float -> [SkyKeyframe]
skyFramesAtAltitude dc cameraAltitude =
  let trackIndex = length (takeWhile (<= cameraAltitude) (dcTrackAltitudes dc))
  in case drop trackIndex (dcSkyTracks dc) of
       (frames:_) | not (null frames) -> frames
       _                              -> dcFrames dc

-- | Cyclically bracket @pos@ (0..1) between two keyframes and blend. A fixed
-- one-keyframe altitude layer simply returns its sky.
{-# INLINE blendAtPos #-}
blendAtPos :: [SkyKeyframe] -> Float -> SkyParams
blendAtPos [] _ = defaultSkyParams
blendAtPos [kf] _ = skfSky kf
blendAtPos kfs pos =
  let before = filter (\k -> skfTime k <= pos) kfs
      after  = filter (\k -> skfTime k >  pos) kfs
      lastK  = last kfs
      firstK = head kfs
  in case (before, after) of
       ([], _) -> mix (skfTime lastK - 1.0) lastK (skfTime firstK) firstK   -- wrap: prev-day last -> first
       (_, []) -> mix (skfTime lastK) lastK (skfTime firstK + 1.0) firstK   -- wrap: last -> next-day first
       _       -> let a = last before; b = head after
                  in mix (skfTime a) a (skfTime b) b
  where
    mix ta a tb b =
      let f = if tb == ta then 0 else clampF 0 1 ((pos - ta) / (tb - ta))
      in blendSky f (skfSky a) (skfSky b)

-- | Component-wise blend of two skies (factor 0 -> a, 1 -> b). Scalars and colors
-- lerp; the sun/moon unit directions normalized-lerp (adjacent keyframes are never
-- antiparallel, so nlerp is stable — with an antiparallel guard for safety).
{-# INLINE blendSky #-}
-- PIN class: FREE. The day-cycle frame node performs pure interpolation over
-- already-parsed strict sky values; it owns no renderer state or scene thunk.
blendSky :: Float -> SkyParams -> SkyParams -> SkyParams
blendSky f a b = SkyParams
  { spSunDirection       = ndir spSunDirection
  , spMoonDirection      = ndir spMoonDirection
  , spSunlightColor      = l3 spSunlightColor
  , spAmbientColor       = l3 spAmbientColor
  , spBlueDensity        = l3 spBlueDensity
  , spBlueHorizon        = l3 spBlueHorizon
  , spHazeDensity        = l1 spHazeDensity
  , spHazeHorizon        = l1 spHazeHorizon
  , spCloudColor         = l3 spCloudColor
  , spCloudShadow        = l1 spCloudShadow
  , spCloudScale         = l1 spCloudScale
  , spSunScale           = l1 spSunScale
  , spGamma              = l1 spGamma
  , spGlow               = l3 spGlow
  , spMaxY               = l1 spMaxY
  , spDensityMultiplier  = l1 spDensityMultiplier
  , spDistanceMultiplier = l1 spDistanceMultiplier
  , spMoonBrightness     = l1 spMoonBrightness
  , spStarBrightness     = l1 spStarBrightness
  , spCloudDensity       = l1 spCloudDensity
  , spMoonScale          = l1 spMoonScale
  , spSunTextureId       = discrete spSunTextureId
  , spMoonTextureId      = discrete spMoonTextureId
  }
  where
    l1 g = lerpF f (g a) (g b)
    l3 g = let (ax,ay,az) = g a; (bx,by,bz) = g b
           in (lerpF f ax bx, lerpF f ay by, lerpF f az bz)
    ndir g = nlerpDir f (g a) (g b)
    discrete g = if f < 0.5 then g a else g b

{-# INLINE lerpF #-}
lerpF :: Float -> Float -> Float -> Float
lerpF f x y = x + f * (y - x)

-- | Normalized-lerp of two unit direction vectors, with an antiparallel guard.
{-# INLINE nlerpDir #-}
nlerpDir :: Float -> (Float,Float,Float) -> (Float,Float,Float) -> (Float,Float,Float)
nlerpDir f (ax,ay,az) (bx,by,bz) =
  let d = ax*bx + ay*by + az*bz
  in if d < -0.999
       then (bx,by,bz)  -- near-antiparallel: nlerp would collapse; snap to b
       else let x = lerpF f ax bx; y = lerpF f ay by; z = lerpF f az bz
                l = sqrt (x*x + y*y + z*z)
            in if l > 0.0001 then (x/l, y/l, z/l) else (bx,by,bz)

-- ---- Helpers ----

-- | Check if a key exists in an LLSD map.
{-# INLINE hasKey #-}
hasKey :: String -> LLSD -> Bool
hasKey key m = case mapGet key m of
  LLSDUndefined -> False
  _             -> True

-- | Read a texture UUID, normalizing missing/invalid values to the null UUID.
{-# INLINE getTextureId #-}
getTextureId :: String -> LLSD -> LLUUID
getTextureId key m =
  let value = asUUID (mapGet key m)
  in if isNull value then nullUUID else value

-- | Extract RGB from a [R,G,B,A] array.
{-# INLINE getRGB3 #-}
getRGB3 :: String -> LLSD -> (Float, Float, Float) -> (Float, Float, Float)
getRGB3 key m def =
  let v = mapGet key m
  in case v of
    LLSDArray _ ->
      -- Fix#3 Path A: bang each component so the returned tuple has NF
      -- floats rather than lazy asReal thunks retaining v / mapGet key m.
      let !r = rf (asReal (arrayGet 0 v))
          !g = rf (asReal (arrayGet 1 v))
          !b = rf (asReal (arrayGet 2 v))
      in if r == 0 && g == 0 && b == 0 then def else (r, g, b)
    _ -> def

-- | Extract first element from a [V,0,0,1] array.
{-# INLINE getScalar #-}
getScalar :: String -> LLSD -> Float -> Float
getScalar key m def =
  let v = mapGet key m
  in case v of
    -- Fix#3 Path A: bang the asReal result in the LLSDArray branch.
    LLSDArray _   -> let !x = rf (asReal (arrayGet 0 v)) in x
    LLSDReal r    -> rf r
    LLSDInteger i -> fromIntegral i  -- whole-number sky scalars (else silently defaulted)
    _             -> def

-- | Extract a direct scalar (not array-wrapped).
{-# INLINE getScalarDirect #-}
getScalarDirect :: String -> LLSD -> Float -> Float
getScalarDirect key m def =
  let v = mapGet key m
  in case v of
    LLSDReal r    -> rf r
    LLSDInteger i -> fromIntegral i
    -- Fix#3 Path A: bang the asReal result in the LLSDArray branch.
    LLSDArray _   -> let !x = rf (asReal (arrayGet 0 v)) in x
    _             -> def

-- | Convert Windlight max_y (meters, ~1605) to engine brightness clamp (~1.6).
{-# INLINE convertMaxY #-}
convertMaxY :: Float -> Float
convertMaxY v
  | v > 100   = clampF 0.5 3.0 (v / 1000.0)
  | otherwise = clampF 0.5 3.0 v

-- | Convert Windlight star_brightness (0-512) to engine range (0-0.5).
{-# INLINE convertStarBrightness #-}
convertStarBrightness :: Float -> Float
convertStarBrightness v
  | v > 2.0   = clampF 0.0 1.0 (v / 512.0)
  | otherwise = clampF 0.0 1.0 v

rf :: Double -> Float
rf = realToFrac
{-# INLINE rf #-}

clampF :: Float -> Float -> Float -> Float
clampF lo hi x = max lo (min hi x)
{-# INLINE clampF #-}

orDefault :: Float -> Float -> Float
orDefault v def = if v == 0 then def else v
{-# INLINE orDefault #-}

-- | A region with ONE fixed sky sends it once. The render loop writes a sky of its own over it while a time button is
-- on (and until the settings are there), so the region's own is kept here and put back when the button says Auto.
data FixedSky s = FixedSky
  { fsOwn     :: !(IORef (Maybe s))  -- the region's sky as its settings gave it
  , fsCovered :: !(IORef Bool)       -- the sky on show may be another one
  }

newFixedSky :: IO (FixedSky s)
newFixedSky = FixedSky <$> newIORef Nothing <*> newIORef False
{-# INLINE newFixedSky #-}

-- | The region's settings arrived (on another thread than the loop). Call it BEFORE the region counts as having
-- settings. The loop may be putting an older sky back at this very moment, so the new one counts as covered.
keepFixedSky :: FixedSky s -> s -> IO ()
keepFixedSky fs !s = writeIORef (fsOwn fs) (Just s) >> writeIORef (fsCovered fs) True
{-# INLINE keepFixedSky #-}

-- | The region has a day cycle: there is no one sky to put back.
forgetFixedSky :: FixedSky s -> IO ()
forgetFixedSky fs = writeIORef (fsOwn fs) Nothing
{-# INLINE forgetFixedSky #-}

-- | The loop writes a sky of its own.
coverFixedSky :: FixedSky s -> IO ()
coverFixedSky fs = writeIORef (fsCovered fs) True
{-# INLINE coverFixedSky #-}

-- | The loop shows the region's fixed sky: if one of its own lies over it, the region's is put back with the given
-- writer, once. Otherwise nothing is written. The mark goes BEFORE the sky is read: settings that arrive in between set
-- it again and the next picture has them.
uncoverFixedSky :: FixedSky s -> (s -> IO ()) -> IO ()
uncoverFixedSky fs put = do
  covered <- readIORef (fsCovered fs)
  when covered $ do
    writeIORef (fsCovered fs) False
    readIORef (fsOwn fs) >>= mapM_ put
{-# INLINE uncoverFixedSky #-}
