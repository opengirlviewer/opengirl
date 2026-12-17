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
    -- * Day/night cycle (LLSettingsDay)
  , DayCycle(..)
  , SkyKeyframe(..)
  , parseDayCycleSky
  , interpSkyAt
  , interpSkyAtPos
  , interpSkyAtAltitude
  , interpSkyAtPosAltitude
  , blendSky
  ) where

import LLCommon.LLSD (LLSD(..), mapGet, mapHas, mapKeys, arrayGet, arraySize, asReal, asString, asUUID)
import LLCommon.UUID (LLUUID, nullUUID, isNull)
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
            waterLLSD = findWaterMap env
        in case skyLLSD of
          Just skyMap -> Just (parseSkySettings skyMap, parseWaterSettings waterLLSD)
          Nothing -> Nothing
      _ ->
        -- Maybe the top-level IS the environment (some sims)
        let skyLLSD = findSkyMap llsd
        in case skyLLSD of
          Just skyMap -> Just (parseSkySettings skyMap, parseWaterSettings (mapGet "water" llsd))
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

-- | Find water settings map.
findWaterMap :: LLSD -> LLSD
findWaterMap env =
  let w = mapGet "water" env
  in case w of
    LLSDMap _ -> w
    _ -> mapGet "waterSettings" env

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
    , wpFogColor         = getRGB3 "waterFogColor" m
                           (getRGB3 "water_fog_color" m (0.05, 0.18, 0.27))
    , wpFogDensity       = let v = getScalarDirect "waterFogDensity" m 0
                           in if v == 0
                                then getScalarDirect "water_fog_density" m
                                       (getScalarDirect "water_fog_density_exponent" m 1.07)
                                else v
    , wpNormalScale      = getRGB3 "normal_scale" m
                           (let !s = getScalar "normScale" m 0
                            in if s == 0 then (0.0, 4.3, 4.4) else (s, s, s))
    , wpFresnelScale     = getScalarDirect "fresnelScale" m
                           (getScalarDirect "fresnel_scale" m 1.0)
    , wpFresnelOffset    = getScalarDirect "fresnelOffset" m
                           (getScalarDirect "fresnel_offset" m 0.48)
    , wpPhaseTime        = 0.0
    , wpBlurMultiplier   = getScalarDirect "blurMultiplier" m
                           (getScalarDirect "blur_multiplier" m 0.04)
    , wpWaveDir1         = getXY "wave1Dir" m
                           (getXY "wave1_direction" m
                             (getXY "normal_map_wave1" m (1.0, 0.0)))
    , wpWaveDir2         = getXY "wave2Dir" m
                           (getXY "wave2_direction" m
                             (getXY "normal_map_wave2" m (0.7, 0.7)))
    , wpScaleAbove       = getScalarDirect "scaleAbove" m
                           (getScalarDirect "scale_above" m 0.38)
    , wpScaleBelow       = getScalarDirect "scaleBelow" m
                           (getScalarDirect "scale_below" m 0.15)
    , wpUnderwaterFogMod = getScalarDirect "underwaterFogMod" m
                           (getScalarDirect "underwater_fog_mod" m 0.0)
    }
  _ -> defaultWaterParams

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
-- heights in metres.
data DayCycle = DayCycle
  { dcFrames         :: ![SkyKeyframe]
  , dcSkyTracks      :: ![[SkyKeyframe]]
  , dcTrackAltitudes :: ![Float]
  , dcDayLength      :: !Float  -- ^ seconds (EEP day_length; default 14400 = 4h SL day)
  , dcDayOffset      :: !Float  -- ^ seconds (EEP day_offset; default 57600)
  }

-- | Parse the sky day cycle from an ExtEnvironment LLSD response. A lone
-- single-keyframe ground track remains a static environment, as before. Two or
-- more altitude tracks are a cycle even when each track contains one fixed sky.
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
            in case groundFrames of
              Just ground
                | hasTimedTrack || hasAltitudeTracks -> Just DayCycle
                    { dcFrames         = ground
                    , dcSkyTracks      = skyTracks
                    , dcTrackAltitudes = lookupTrackAltitudes llsd env
                    , dcDayLength      = lookupSeconds "day_length" env dc 14400.0
                    , dcDayOffset      = lookupSeconds "day_offset" env dc 57600.0
                    }
              _ -> Nothing
          _ -> Nothing
      _ -> Nothing
  _ -> Nothing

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
  | i <- [0 .. arraySize track - 1]
  , let e  = arrayGet i track
  , let tv = keyframeTime e
  , let nm = keyframeName e
  , let fm = mapGet nm frames
  , isSkyFrame fm
  ]
  where
    keyframeTime e = let a = mapGet "key_keyframe" e
                     in case a of { LLSDUndefined -> mapGet "key" e; _ -> a }
    keyframeName e = let a = mapGet "key_name" e
                     in case a of { LLSDUndefined -> asString (mapGet "name" e); _ -> asString a }
    isSkyFrame fm = case fm of
      LLSDMap _ -> mapHas "sun_rotation" fm || mapHas "blue_density" fm
                     || asString (mapGet "type" fm) == "sky"
      _         -> False

-- | Interpolate the sky for a given region time (seconds) from the day cycle.
-- Existing callers deliberately retain the ground-track behaviour.
{-# INLINE interpSkyAt #-}
interpSkyAt :: DayCycle -> Float -> SkyParams
interpSkyAt dc tSec =
  let p0  = (tSec + dcDayOffset dc) / dcDayLength dc
      pos = p0 - fromIntegral (floor p0 :: Int)
  in blendAtPos (dcFrames dc) pos

-- | Interpolate the active sky track at the camera's SL altitude in metres.
-- Track 1 is the ground fallback below the first transition; track 2 covers
-- @[altitude 0, altitude 1)@, and so on. An empty/missing selected track falls
-- back to the first usable (normally ground) track.
{-# INLINE interpSkyAtAltitude #-}
-- PIN class: FREE. Pure track selection and keyframe interpolation over a
-- strict DayCycle snapshot; no renderer state, FFI publication, or IO ownership.
interpSkyAtAltitude :: DayCycle -> Float -> Float -> SkyParams
interpSkyAtAltitude dc cameraAltitude tSec =
  let p0  = (tSec + dcDayOffset dc) / dcDayLength dc
      pos = p0 - fromIntegral (floor p0 :: Int)  -- fractional part in [0,1)
  in blendAtPos (skyFramesAtAltitude dc cameraAltitude) pos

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

-- | Extract XY pair from a [X,Y] array.
{-# INLINE getXY #-}
getXY :: String -> LLSD -> (Float, Float) -> (Float, Float)
getXY key m def =
  let v = mapGet key m
  in case v of
    LLSDArray _ ->
      -- Fix#3 Path A: bang each component before tuple construction
      -- (tuple constructors force WHNF of the tuple only, not elements).
      let !x = rf (asReal (arrayGet 0 v))
          !y = rf (asReal (arrayGet 1 v))
      in (x, y)
    _ -> def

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
