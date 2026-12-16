module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (unless)
import Data.IORef
import qualified Data.ByteString as BS
import Data.Int (Int8)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Foreign.Storable (sizeOf)

import LLCommon.LLSD (LLSD(..))
import LLCommon.LLSDSerialize (deserialize)
import LLCommon.UUID (LLUUID, uuidFromString)
import Renderer.Types (SkyParams(..))
import Viewer.EEPParser
  ( DayCycle(..), interpSkyAt, interpSkyAtAltitude
  , interpSkyAtPos, interpSkyAtPosAltitude, parseDayCycleSky
  , parseExtEnvironment
  )
import Viewer.EnvironmentSettings

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  assertEqual "SkyParams ABI size" 180 (sizeOf (undefined :: SkyParams))
  modern <- decodeFile ExtEnvironmentCapability
    "test/fixtures/eep/modern_region.xml"
  assertEqual "settings asset type" (56 :: Int8) settingsAssetTypeId
  assertEqual "modern source" ExtEnvironmentCapability (esSource modern)
  assertEqual "region scope" RegionEnvironment (esScope modern)
  assertEqual "region day name" (Just "Fixture Four Hour Day") (esName modern)
  assertEqual "region version" (Just 1) (esVersion modern)
  assertEqual "region day hash" (Just 4242) (esDayHash modern)
  assertEqual "region day length" (Just 14400) (esDayLengthSeconds modern)
  assertEqual "region day offset" (Just 57600) (esDayOffsetSeconds modern)
  assertEqual "region default marker" (Just False) (esIsDefault modern)
  assertEqual "track altitudes" [1000, 2000, 3000] (esTrackAltitudes modern)
  assertEqual "sky frame count" 2 (length (esSkySettings modern))
  assertEqual "water frame count" 1 (length (esWaterSettings modern))
  assertEqual "track count" 5 (length (esTracks modern))
  case esTracks modern of
    _:groundSky:_ -> assertEqual "ground sky keyframes" 2
      (length (etKeyframes groundSky))
    tracks -> fail $ "ground sky track: expected five tracks, got " ++ show tracks
  case esSkySettings modern of
    asset:_ -> assertTrue "retained sky payload" $ case eaSettings asset of
      LLSDMap _ -> True
      _         -> False
    [] -> fail "retained sky payload: no sky assets"
  let loadedLine = summarizeEnvironmentState (EnvironmentFetched "" modern)
  assertContains "loaded summary status" "status=loaded" loadedLine
  assertContains "loaded summary region" "11111111-2222-3333-4444-555555555555" loadedLine
  assertContains "loaded summary sky" "Fixture Dawn" loadedLine
  assertContains "loaded summary water" "Fixture Water" loadedLine
  assertContains "loaded summary cycle" "Fixture Four Hour Day" loadedLine

  parcel <- decodeFile ExtEnvironmentCapability
    "test/fixtures/eep/modern_parcel.xml"
  assertEqual "parcel scope" (ParcelEnvironment 37) (esScope parcel)
  assertEqual "parcel direct sky" 1 (length (esSkySettings parcel))
  assertEqual "parcel direct water" 1 (length (esWaterSettings parcel))
  assertEqual "parcel URL no query"
    "https://example.invalid/ext?parcelid=37"
    (parcelEnvironmentUrl "https://example.invalid/ext" 37)
  assertEqual "parcel URL existing query"
    "https://example.invalid/ext?foo=bar&parcelid=37"
    (parcelEnvironmentUrl "https://example.invalid/ext?foo=bar" 37)

  altitudeParcel <- decodeFile ExtEnvironmentCapability
    "test/fixtures/eep/altitude_parcel.xml"
  assertEqual "altitude parcel scope" (ParcelEnvironment 37)
    (esScope altitudeParcel)
  assertEqual "altitude parcel wins selection" (Just altitudeParcel)
    (selectEffectiveEnvironment (Just modern) (Just altitudeParcel))
  case parseDayCycleSky (esPayload altitudeParcel) of
    Nothing -> fail "altitude parcel cycle: expected four sky tracks"
    Just dc -> do
      assertEqual "parsed altitude thresholds" [1000, 2000, 3000]
        (dcTrackAltitudes dc)
      -- Track zero is water and must not enter the four positional sky tracks.
      assertEqual "sky tracks exclude water" [1, 1, 1, 1]
        (map length (dcSkyTracks dc))
      assertSkyGamma "ground camera sky" 0.5
        (interpSkyAtAltitude dc 20 0)
      assertSkyGamma "1500m camera sky" 1.5
        (interpSkyAtAltitude dc 1500 0)
      assertSkyGamma "2500m camera sky" 2.5
        (interpSkyAtAltitude dc 2500 0)
      assertSkyGamma "3000m boundary sky" 3.5
        (interpSkyAtAltitude dc 3000 0)
      assertSkyGamma "1000m boundary is upper track" 1.5
        (interpSkyAtPosAltitude dc 1000 0.73)

  -- Synthetic override bar: selection switches from the unchanged region
  -- fixture to parcel sky and requests every custom celestial/environment id.
  assertEqual "parcel wins selection" (Just parcel)
    (selectEffectiveEnvironment (Just modern) (Just parcel))
  let sunId = fixtureUUID "11111111-aaaa-bbbb-cccc-000000000001"
      moonId = fixtureUUID "22222222-aaaa-bbbb-cccc-000000000002"
      expectedAssets = Set.fromList
        [ sunId, moonId
        , fixtureUUID "33333333-aaaa-bbbb-cccc-000000000003"
        , fixtureUUID "44444444-aaaa-bbbb-cccc-000000000004"
        , fixtureUUID "55555555-aaaa-bbbb-cccc-000000000005"
        ]
  assertEqual "parcel texture references" expectedAssets
    (Set.fromList (environmentTextureIds parcel))
  case parseExtEnvironment (esPayload parcel) of
    Nothing -> fail "parcel renderer parse: expected direct sky"
    Just (sky, _) -> do
      assertEqual "custom sun texture" sunId (spSunTextureId sky)
      assertEqual "custom moon texture" moonId (spMoonTextureId sky)
      assertEqual "sun scale" 6.5 (spSunScale sky)
      assertEqual "moon scale" 2.25 (spMoonScale sky)
      assertEqual "moon brightness" 1.75 (spMoonBrightness sky)
  requestedRef <- newIORef ([] :: [LLUUID])
  appliedRef <- newIORef (Nothing :: Maybe EnvironmentSettings)
  activated <- activateEffectiveEnvironment
    (writeIORef requestedRef) (writeIORef appliedRef . Just)
    (Just modern) (Just parcel)
  assertEqual "activated parcel" (Just parcel) activated
  assertEqual "applied parcel" (Just parcel) =<< readIORef appliedRef
  assertEqual "requested custom assets" expectedAssets . Set.fromList
    =<< readIORef requestedRef

  -- NEGCTL: the M48 region-only fixture remains byte-for-byte unchanged and
  -- still selects/applies its original two-frame day cycle with no custom ids.
  assertEqual "region-only selection" (Just modern)
    (selectEffectiveEnvironment (Just modern) Nothing)
  assertEqual "region-only texture refs" [] (environmentTextureIds modern)
  case parseDayCycleSky (esPayload modern) of
    Nothing -> fail "region-only cycle: expected original ground day cycle"
    Just dc -> do
      assertEqual "single-track cycle shape" [2, 0, 0, 0]
        (map length (dcSkyTracks dc))
      assertEqual "NEGCTL single-track auto ground unchanged"
        (interpSkyAt dc 4321)
        (interpSkyAtAltitude dc 2500 4321)
      assertEqual "NEGCTL single-track preset ground unchanged"
        (interpSkyAtPos dc 0.37)
        (interpSkyAtPosAltitude dc 1500 0.37)

  legacy <- decodeFile LegacyEnvironmentCapability
    "test/fixtures/eep/legacy_region.xml"
  assertEqual "legacy source" LegacyEnvironmentCapability (esSource legacy)
  assertEqual "legacy scope" UnknownEnvironmentScope (esScope legacy)
  assertEqual "legacy sky count" 1 (length (esSkySettings legacy))
  assertEqual "legacy water count" 1 (length (esWaterSettings legacy))
  case esSkySettings legacy of
    asset:_ -> assertEqual "legacy sky name" (Just "Legacy Sky") (eaName asset)
    []      -> fail "legacy sky name: no sky assets"

  assertLeft "malformed response" $
    decodeEnvironmentSettings ExtEnvironmentCapability LLSDUndefined
  assertLeft "empty modern response" $
    decodeEnvironmentSettings ExtEnvironmentCapability (LLSDMap mempty)
  assertLeft "success=false response" $
    decodeEnvironmentSettings ExtEnvironmentCapability $
      LLSDMap (Map.singleton "success" (LLSDBool False))
  let noDataLine = summarizeEnvironmentState $
        defaultEnvironmentFetchState "" "http-404"
  assertContains "no-data summary" "status=no-data" noDataLine
  assertContains "default sky summary" "sky=\"<default>\"" noDataLine
  assertContains "no-data reason" "reason=\"http-404\"" noDataLine

  putStrLn "EEP fixture tests: PASS"

decodeFile :: EnvironmentCapability -> FilePath -> IO EnvironmentSettings
decodeFile capability path = do
  bytes <- BS.readFile path
  value <- either (fail . ((path ++ ": ") ++)) pure (deserialize bytes)
  either (fail . ((path ++ ": ") ++)) pure
    (decodeEnvironmentSettings capability value)

assertTrue :: String -> Bool -> IO ()
assertTrue label condition = unless condition (fail (label ++ ": assertion failed"))

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual = assertTrue
  (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
  (expected == actual)

assertSkyGamma :: String -> Float -> SkyParams -> IO ()
assertSkyGamma label expected sky =
  assertEqual label expected (spGamma sky)

assertContains :: String -> String -> String -> IO ()
assertContains label needle haystack = assertTrue
  (label ++ ": missing " ++ show needle ++ " in " ++ show haystack)
  (needle `isInfixOf` haystack)

assertLeft :: Show a => String -> Either String a -> IO ()
assertLeft _ (Left _) = pure ()
assertLeft label (Right value) = fail (label ++ ": unexpectedly decoded " ++ show value)

fixtureUUID :: String -> LLUUID
fixtureUUID value = case uuidFromString value of
  Just uuid -> uuid
  Nothing   -> error ("invalid fixture UUID: " ++ value)
