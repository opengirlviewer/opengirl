module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM_, unless)
import Data.IORef
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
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
  ( DayCycle(..), fullSunLight, interpSkyAt, interpSkyAtAltitude, limitSunLight, sunLimitFactor
  , interpSkyAtPos, interpSkyAtPosAltitude, parseDayCycleSky
  , parseExtEnvironment, parseSkySettings
  , dayPosition, newFixedSky, keepFixedSky, forgetFixedSky, coverFixedSky, uncoverFixedSky
  )
import Viewer.Camera (engineToSLPos)
import Viewer.EnvironmentSettings
import WaterCases (waterCases)
import Renderer.Types (WaterParams(..))
import Viewer.EEPParser
  ( SkyKeyframe(..), WaterKeyframe(..), defaultSkyParams, defaultWaterParams, interpWaterAt, waterInForce )
import WaterCases (evenWaterDay)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  sunLimitCases
  sunFrameOracle
  dayClockTests
  waterCases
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
  wavesRef <- newIORef [sunId]
  appliedRef <- newIORef (Nothing :: Maybe EnvironmentSettings)
  activated <- activateEffectiveEnvironment
    (\waves assets -> writeIORef wavesRef waves >> writeIORef requestedRef assets)
    (writeIORef appliedRef . Just)
    (Just modern) (Just parcel)
  assertEqual "activated parcel" (Just parcel) activated
  assertEqual "applied parcel" (Just parcel) =<< readIORef appliedRef
  assertEqual "requested custom assets" expectedAssets . Set.fromList
    =<< readIORef requestedRef
  assertEqual "no wave picture among them" [] =<< readIORef wavesRef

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

  dayPositionTests
  fixedSkyTests
  putStrLn "EEP fixture tests: PASS"

-- [SUN-LIMIT] The sun's light on things, held at fullSunLight. The skies are real
-- ones: saved from regions, and Second Life's own Midday. MUST FAIL for the light
-- as it was (the sky's colour times 3, whatever it is) and for a limit that cuts
-- each part by itself (that would turn a blue sun gray).
sunLimitCases :: IO ()
sunLimitCases = do
  let lightOf (r, g, b) = (r * 3, g * 3, b * 3) :: (Float, Float, Float)
      largest (r, g, b) = max r (max g b)
      cutEach (r, g, b) = (min 3 r, min 3 g, min 3 b) :: (Float, Float, Float)
      near a b = abs (a - b) <= 1.0e-6 * max 1 (abs b) :: Bool
      keepsColour (r, g, b) (r', g', b') =
        near (r' * largest (r, g, b)) (r * 3) && near (g' * largest (r, g, b)) (g * 3)
          && near (b' * largest (r, g, b)) (b * 3)
      dim = [ ("night", (0.3488, 0.3557, 0.66)), ("day", (0.7342, 0.7816, 0.9))
            , ("our own noon", (1.0, 0.95, 0.85)), ("no sun", (0, 0, 0)) ]
      bright = [ ("Second Life's Midday", (1.741, 1.741, 1.741)), ("blue", (0.6024, 0.6145, 1.14))
               , ("1.44", (1.44, 1.44, 1.44)), ("morning", (2.37, 2.37, 2.37))
               , ("horizon", (2.58, 2.58, 2.58)), ("evening", (2.8386, 2.8386, 2.8386)) ]
  assertEqual "a sky's sun of 1 is the full light" 3 fullSunLight
  forM_ dim $ \(label, sky) -> do
    assertEqual (label ++ ": the light as before, bit for bit") (lightOf sky) (limitSunLight (lightOf sky))
    assertEqual (label ++ ": not turned down") 1 (sunLimitFactor (lightOf sky))
  forM_ bright $ \(label, sky) -> do
    let before = lightOf sky
        after = limitSunLight before
    assertEqual (label ++ ": the largest part stands at the limit") fullSunLight (largest after)
    assertTrue (label ++ ": the sun keeps its colour, got " ++ show after) (keepsColour before after)
    assertTrue (label ++ ": the light as it was is told apart") (before /= after)
    assertTrue (label ++ ": factor " ++ show (sunLimitFactor before))
      (near (sunLimitFactor before * largest before) fullSunLight)
  assertTrue "a limit for each part by itself is told apart"
    (cutEach (lightOf (0.6024, 0.6145, 1.14)) /= limitSunLight (lightOf (0.6024, 0.6145, 1.14)))
  putStrLn "SUN-LIMIT cases: PASS"

-- [SUNFRAME lane-HPSCENE 2026-12-14] The EEP sun/moon must land in the SAME
-- engine frame as the scene and the camera. Each case is an EEP sky with a
-- sun_rotation / moon_rotation quaternion (public EEP format: the body
-- direction is the +X axis rotated by the quaternion). The parsed engine
-- direction goes back through the camera's engineToSLPos and must give the
-- key's true compass azimuth (0 = north, 90 = east) and elevation. The first
-- three are a region default day cycle's keys 0.25 / 0.5 / 0.75 (sunrise E,
-- noon zenith, sunset W); the last is a synthetic NE sun so a north/south
-- flip cannot pass. MUST FAIL on the old (slX, slZ, -slY) mapping: there the
-- 0.25 sun reads azimuth 180 (south) and the 0.75 sun azimuth 0 (north).
sunFrameOracle :: IO ()
sunFrameOracle = do
  let cases =
        -- (label, sun q, moon q, sun az, sun el, moon az, moon el); az Nothing = at the zenith/nadir
        [ ("key 0.25 sunrise", (0, -0.04711, 0, 0.99889), (0, 0.99889, 0, 0.04711)
          , Just 90, 5.4, Just 270, -5.4)
        , ("key 0.50 noon", (0, -0.70711, 0, 0.70711), (0, 0.70711, 0, 0.70711)
          , Nothing, 90, Nothing, -90)
        , ("key 0.75 sunset", (0, -0.99929, 0, 0.03769), (0, 0.03769, 0, 0.99929)
          , Just 270, 4.3, Just 90, -4.3)
        , ("synthetic NE", (0.099046, -0.239118, 0.369644, 0.892399)
          , (0.099046, -0.239118, 0.369644, 0.892399), Just 45, 30, Just 45, 30)
        ]
  forM_ cases $ \(label, sq, mq, sAz, sEl, mAz, mEl) -> do
    sky <- either (fail . ((label ++ ": ") ++)) (pure . parseSkySettings)
             (deserialize (BC.pack (skyXml sq mq)))
    let (sa, se) = compassAzEl (spSunDirection sky)
        (ma, me) = compassAzEl (spMoonDirection sky)
    putStrLn ("SUNFRAME " ++ label ++ ": sun az/el " ++ show (sa, se)
              ++ " moon az/el " ++ show (ma, me))
    assertAzEl (label ++ " sun") sAz sEl (sa, se)
    assertAzEl (label ++ " moon") mAz mEl (ma, me)
  putStrLn "SUNFRAME oracle: PASS"
  where
    skyXml (a, b, c, d) (e, f, g, h) =
      "<llsd><map><key>sun_rotation</key>" ++ arr [a, b, c, d :: Double]
        ++ "<key>moon_rotation</key>" ++ arr [e, f, g, h :: Double] ++ "</map></llsd>"
    arr :: [Double] -> String
    arr vs = "<array>" ++ concatMap (\v -> "<real>" ++ show v ++ "</real>") vs ++ "</array>"
    compassAzEl :: (Float, Float, Float) -> (Float, Float)
    compassAzEl dir =
      let (x, y, z) = engineToSLPos dir        -- SL: x east, y north, z up
          len = sqrt (x * x + y * y + z * z)
          az = atan2 x y * 180 / pi
      in (if az < 0 then az + 360 else az, asin (max (-1) (min 1 (z / len))) * 180 / pi)
    assertAzEl :: String -> Maybe Float -> Float -> (Float, Float) -> IO ()
    assertAzEl label wantAz wantEl (az, el) = do
      assertTrue (label ++ ": elevation " ++ show el ++ ", want " ++ show wantEl)
        (abs (el - wantEl) < 0.5)
      case wantAz of
        Nothing -> pure ()
        Just w  -> assertTrue (label ++ ": azimuth " ++ show az ++ ", want " ++ show w)
          (let d = abs (az - w) in min d (360 - d) < 1.0)

-- | The region's day runs evenly and stands where Linden's viewer has it, for the sky and for the water. The region's
-- clock counts seconds from 1970, and a Float holds such a number only in steps of 128 seconds: with the clock cut to a
-- Float the sun stood still for two minutes and then jumped by 1/128 or 2/128 of the day. The sky below goes in its
-- gamma, and the water in its fresnel offset, from 0 at the start of the day to 1 at its end, so the number that comes
-- out IS the place in the day. The clock goes through the four functions the viewer calls, by realToFrac: so this test
-- also builds on the code from before the repair, and fails there.
dayClockTests :: IO ()
dayClockTests = do
  wrong <- mapM check
    [ ("interpSkyAt", const True
      , \len offset clock -> spGamma (interpSkyAt (day len offset) (realToFrac clock)))
    , ("interpSkyAtAltitude", const True
      , \len offset clock -> spGamma (interpSkyAtAltitude (day len offset) 20 (realToFrac clock)))
    , ("interpWaterAt", const True
      , \len offset clock -> wpFresnelOffset (interpWaterAt (day len offset) (realToFrac clock)))
    , ("waterInForce", (> 0)  -- this one starts from a reply, and a reply's offset of 0 or less is read as 57600
      , \len offset clock ->
          wpFresnelOffset (snd (waterInForce (evenWaterDay len offset) Nothing (realToFrac clock))))
    ]
  assertEqual "day clock, wrong rows" 0 (sum wrong)
  putStrLn "DAYCLOCK: PASS"
  where
    check :: (String, Float -> Bool, Float -> Float -> Double -> Float) -> IO Int
    check (name, carries, place) = do
      let path  = [place 14400 57600 (1766434800 + s) | s <- [0 .. 128]]
          steps = zipWith (-) (drop 1 path) path
          rows  = [ ("length " ++ show len ++ " offset " ++ show offset ++ " clock " ++ show clock
                    , want, place len offset clock, 1.0e-7)
                  | (len, offset, clock, want) <- linden, carries offset ]
               ++ [ ("smallest of 128 steps of 1 s", 1 / 14400, minimum steps, 1.0e-6)
                  , ("largest of 128 steps of 1 s", 1 / 14400, maximum steps, 1.0e-6) ]
          bad (_, want, got, bar) = not (abs (want - got) < bar)
      forM_ rows $ \row@(label, want, got, _) -> putStrLn $
        "DAYCLOCK " ++ name ++ ", " ++ label ++ ": want " ++ show want ++ ", got " ++ show got
          ++ (if bad row then "  WRONG" else "")
      pure (length (filter bad rows))
    day len offset = DayCycle
      { dcFrames = track, dcSkyTracks = [track], dcTrackAltitudes = [], dcWaterFrames = waters
      , dcDayLength = len, dcDayOffset = offset }
    track  = [SkyKeyframe t (defaultSkyParams { spGamma = t }) | t <- [0, 1]]
    waters = [WaterKeyframe t (defaultWaterParams { wpFresnelOffset = t }) | t <- [0, 1]]
    -- day length, day offset, clock (all in seconds), and the place in the day that Linden's own code gives for them
    linden :: [(Float, Float, Double, Float)]
    linden =
      [ (14400, 57600, 1766434800.25, 0.0833506957)
      , (86400, 57600, 1766434800, 0.513888896)
      , (604800, 86400, 1766434800.5, 0.835318267)
      , (10800, 57600, 1766434801.125, 0.111215279)
      , (14400, -3600, 1766434800, 0.833333313)
      , (14400, 0, 14399.5, 0.99996525)
      , (14400, 0, 14400, 0)
      , (100, 30, 1070, 0)
      ]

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

-- | The place in the day against Linden's own numbers for the same clock (lane-SPEC's cases K001, K002, K009), and the
-- day really moves in ten seconds. Every row fails when the clock goes through a Float.
dayPositionTests :: IO ()
dayPositionTests = do
  let near label want got = assertTrue ("day position: " ++ label ++ ": want " ++ show want ++ ", got " ++ show got)
        (abs (want - got) < (1.0e-6 :: Float))
  near "4 h day" 0.0833506957 (dayPosition 14400 57600 1766434800.25)
  near "24 h day" 0.513888896 (dayPosition 86400 57600 1766434800)
  near "3 h day" 0.111215279 (dayPosition 10800 57600 1766434801.125)
  near "ten seconds later" (10 / 14400) (dayPosition 14400 57600 1766434810 - dayPosition 14400 57600 1766434800)
  putStrLn "day position from the region's clock: PASS"

-- | A region with one fixed sky, a time button, then Auto. The first row fails on the old loop, where Auto wrote
-- nothing and the button's sky stayed.
fixedSkyTests :: IO ()
fixedSkyTests = do
  shown <- newIORef "start"
  fs <- newFixedSky
  let arrive s  = writeIORef shown s >> keepFixedSky fs s          -- applyParsedSky
      cycleOn s = arrive s >> forgetFixedSky fs                    -- a region with a day cycle
      button s  = coverFixedSky fs >> writeIORef shown s           -- the loop, a time button on
      auto      = uncoverFixedSky fs (writeIORef shown)            -- the loop, Auto on a fixed sky
      is label want = readIORef shown >>= assertEqual ("fixed sky: " ++ label) (want :: String)
  arrive "region" >> auto >> is "no button, the region's sky stays" "region"
  button "midday" >> button "midday" >> is "a button is on show" "midday"
  auto >> is "Auto after a button" "region"
  writeIORef shown "later" >> auto >> is "put back once, not every frame" "later"
  button "sunset" >> arrive "region 2" >> button "sunset" >> auto >> is "settings that came under a button" "region 2"
  button "sunset" >> cycleOn "cycle" >> writeIORef shown "cycle now" >> auto
  is "a day cycle's first sky is never put back" "cycle now"
  arrive "region 3" >> auto >> is "from a day cycle to a fixed sky" "region 3"
  button "sunset" >> uncoverFixedSky fs (\s -> arrive "parcel" >> writeIORef shown s) >> auto
  is "settings that came while the loop put the old sky back" "parcel"
  putStrLn "fixed sky under the time buttons: PASS"
