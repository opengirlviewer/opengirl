-- | Convert a sun direction vector into SkyParams + EnvironmentParams.
-- Called from the SimulatorViewerTimeMessage callback.
module Viewer.SkyCompute (computeSkyFromSun) where

import Renderer.Types (SkyParams(..), EnvironmentParams(..))
import LLCommon.UUID (nullUUID)

-- | Compute sky and environment params from sun direction (engine Y-up) and phase.
{-# INLINE computeSkyFromSun #-}
computeSkyFromSun :: (Float, Float, Float) -> Float -> (SkyParams, EnvironmentParams)
computeSkyFromSun (sx, sy, sz) _phase = (sky, env)
  where
    -- Sun elevation drives day/night.  Y component: +1 = overhead, -1 = nadir.
    elev = sy
    -- Smooth transition band
    t | elev >  0.05 = 1.0        -- full day
      | elev < -0.05 = 0.0        -- full night
      | otherwise     = (elev + 0.05) / 0.10  -- linear ramp

    -- Moon direction (simplified: opposite of sun)
    moonDir = (negate sx, negate sy, negate sz)

    -- Sunlight color: warm white at day, very dim at night
    sunR = lerp t 0.05 1.0
    sunG = lerp t 0.05 0.95
    sunB = lerp t 0.08 0.85

    -- Ambient color: blue-tinted at day, very dark at night
    ambR = lerp t 0.02 0.15
    ambG = lerp t 0.02 0.18
    ambB = lerp t 0.04 0.25

    -- Star and moon brightness
    starBr = lerp t 0.5 0.0
    moonBr = lerp t 2.0 0.2

    sky = SkyParams
      { spSunDirection       = (sx, sy, sz)
      , spMoonDirection      = moonDir
      , spSunlightColor      = (sunR, sunG, sunB)
      , spAmbientColor       = (ambR, ambG, ambB)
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
      , spMoonBrightness     = moonBr
      , spStarBrightness     = starBr
      , spCloudDensity       = 0.5  -- bug-fsi-cloudy-sky: default coverage; EEP overrides
      , spMoonScale          = 1.0
      , spSunTextureId       = nullUUID
      , spMoonTextureId      = nullUUID
      }

    -- Environment params for PBR lighting
    env = EnvironmentParams
      { epSunDirection    = (sx, sy, sz)
      , epSunColor        = (sunR * 3.0, sunG * 3.0, sunB * 3.0)
      , epAmbientIntensity = lerp t 0.1 0.3
      }

lerp :: Float -> Float -> Float -> Float
lerp t a b = a + t * (b - a)
{-# INLINE lerp #-}
