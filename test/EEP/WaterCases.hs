-- | A region's (or parcel's) own water must reach the screen.
--
-- The settings replies of real regions keep the water in the day cycle's frames,
-- named by track 0. The parser used to look only at the top level, so every
-- region was drawn with the viewer's default water.
module WaterCases
  (regionWaterReachesTheScreen, waterCases, waterChangeCases, waveClockCases, evenWaterDay) where

import Control.Concurrent (threadDelay)
import Control.Exception (ErrorCall(..), evaluate, try)
import Control.Monad (forM_, unless)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import Data.Word (Word64, Word8)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (castPtr)
import Foreign.Storable (peek, poke, sizeOf)
import GHC.Conc (atomically, newTVarIO, readTVar, readTVarIO, writeTVar)

import LLCommon.LLSD (LLSD(..), mapInsert)
import LLCommon.LLSDSerialize (deserialize)
import LLCommon.UUID (LLUUID(..), defaultWaterNormal, nullUUID, uuidToString)
import Renderer.Types (WaterParams(..))
import Viewer.EEPParser
import Viewer.EnvironmentSettings
import Viewer.QueueForce (requeueAfter, wantNow)

-- | The case that failed before the fix (it uses only what the parser already
-- exported then): the saved region asks for a fog density of 4.0.
regionWaterReachesTheScreen :: IO ()
regionWaterReachesTheScreen = do
  region <- load "test/fixtures/eep/modern_region.xml"
  equal "region water density" (Just 4.0) (wpFogDensity . snd <$> parseExtEnvironment region)

waterCases :: IO ()
waterCases = do
  regionWaterReachesTheScreen
  region <- load "test/fixtures/eep/modern_region.xml"

  -- What the reply leaves out stays as the viewer's default.
  equal "other numbers stay default" (Just defaultWaterParams { wpFogDensity = 4.0 })
    (snd <$> parseExtEnvironment region)

  -- The values a real region sends (its standard day, read 2026-07-13).
  let standard = water
        [ ("water_fog_color", reals [0.0156863, 0.14902, 0.25098]), ("water_fog_density", LLSDReal 10)
        , ("normal_scale", reals [2, 2, 2]), ("fresnel_scale", LLSDReal 0.4), ("fresnel_offset", LLSDReal 0.5)
        , ("blur_multiplier", LLSDReal 0.04), ("scale_above", LLSDReal 0.03), ("scale_below", LLSDReal 0.2)
        , ("underwater_fog_mod", LLSDReal 0.25)
        , ("wave1_direction", reals [1.05, -0.42]), ("wave2_direction", reals [1.11, -1.16]) ]
  equal "standard region water"
    (WaterParams 20 (0.0156863, 0.14902, 0.25098) 10 (2, 2, 2) 0.4 0.5 0 0.04
                 (1.05, -0.42) (1.11, -1.16) 0.03 0.2 0.25 nullUUID)
    (parseWaterSettings standard)

  -- Time of day: track 0 decides, not the first water frame by name.
  let thick d = water [("water_fog_density", LLSDReal d)]
      twoWaters = [("a-spare", thick 90), ("w-day", thick 2), ("w-night", thick 8)]
      day = reply (cycleOf twoWaters [key 0.75 "w-night", key 0.25 "w-day"] skyDay)
      at p = [ wpFogDensity (interpWaterAtPos dc p) | Just dc <- [parseDayCycleSky day] ]
  equal "two waters are kept, in time order" [0.25, 0.75] (map wkfTime (parseWaterDay day))
  forM_ [(0.25, 2), (0.5, 5), (0.75, 8), (0, 5), (1, 5), (0.875, 6.5)] $ \(p, d) ->
    equal ("water at " ++ show p) [d] (at p)
  equal "water follows the region clock" [2] -- (3600 + 57600) / 14400 = 4.25 days
    [ wpFogDensity (interpWaterAt dc 3600) | Just dc <- [parseDayCycleSky day] ]
  equal "changing water under one fixed sky is still a cycle" (Just 2)
    (length . dcWaterFrames <$> parseDayCycleSky
      (reply (cycleOf twoWaters [key 0.25 "w-day", key 0.75 "w-night"] [key 0 "sky-a"])))
  equal "one water under one sky is no cycle" Nothing
    (length . dcWaterFrames <$> parseDayCycleSky
      (reply (cycleOf twoWaters [key 0 "w-day"] [key 0 "sky-a"])))

  -- Missing or odd: today's default, never a guess.
  let only track frames = reply (cycleOf frames track skyDay)
      noWater = only [] []
  equal "no water at all" (Just defaultWaterParams) (snd <$> parseExtEnvironment noWater)
  equal "no water at all: nothing over the day" [] (parseWaterDay noWater)
  equal "track 0 names a sky" [] (parseWaterDay (only [key 0 "sky-a"] []))
  equal "track 0 names nothing that exists: first water frame" [2]
    (map (wpFogDensity . wkfWater) (parseWaterDay (only [key 0 "gone"] [("w-day", thick 2)])))
  forM_ [LLSDUndefined, LLSDString "water", LLSDReal 3, LLSDArray V.empty] $ \odd' ->
    equal "odd water map" defaultWaterParams (parseWaterSettings odd')
  equal "odd numbers inside"
    defaultWaterParams
    (parseWaterSettings (water
      [ ("water_fog_color", reals [0.1, 0.2]), ("water_fog_density", LLSDString "thick")
      , ("normal_scale", LLSDString "big"), ("fresnel_scale", LLSDReal (0 / 0))
      , ("fresnel_offset", LLSDUndefined), ("wave1_direction", reals [1]) ]))
  equal "absurd numbers are held to the setting's range"
    (Just (100, 1, (10, 0, 10)))
    (Just (let w = parseWaterSettings (water
                     [ ("water_fog_density", LLSDReal 1e30), ("fresnel_offset", LLSDReal 77)
                     , ("normal_scale", reals [1 / 0, -5, 99]) ])
           in (wpFogDensity w, wpFresnelOffset w, wpNormalScale w)))
  equal "black and flat water are a creator's choice"
    ((0, 0, 0), (0, 0, 0))
    (let w = parseWaterSettings (water [("water_fog_color", reals [0, 0, 0]), ("normal_scale", reals [0, 0, 0])])
     in (wpFogColor w, wpNormalScale w))

  -- Parcel: its own water wins; a parcel that sets only a sky keeps the region's.
  parcel <- load "test/fixtures/eep/modern_parcel.xml"
  unless (parseWaterDay parcel /= []) (fail "parcel fixture lost its water")
  let from (who, w) = (who, wpFogDensity w)
      parcelDensity = map (wpFogDensity . wkfWater) (parseWaterDay parcel)
  equal "parcel water wins" (map ((,) "own") parcelDensity) [from (waterInForce parcel (Just region) 0)]
  equal "parcel without water keeps the region's" ("region", 4) (from (waterInForce noWater (Just region) 0))
  equal "and at this hour of the region's day" ("region", 2) (from (waterInForce noWater (Just day) 3600))
  equal "neither has water" ("default", defaultWaterParams) (waterInForce noWater (Just noWater) 0)
  equal "no region reply yet" ("default", defaultWaterParams) (waterInForce noWater Nothing 0)

  -- The older one-map reply is read as before.
  legacy <- load "test/fixtures/eep/legacy_region.xml"
  unless (maybe False ((/= 0) . wpFogDensity . snd) (parseEnvironmentSettings legacy)) (fail "legacy water")
  handOverCases
  waterChangeCases
  waveClockCases
  answerLimitCases
  wavePictureCases
  putStrLn "water cases: all passed"
  where
    skyDay = [key 0 "sky-a", key 0.5 "sky-b"]

-- | The settings worker hands the day to the render thread. A number that is still
-- to be worked out then would be started by both. So an error planted in one number
-- of the only keyframe, or of the last of two, must come out at the hand-over,
-- whichever number it is.
handOverCases :: IO ()
handOverCases = do
  let late = error "worked out after the hand-over" :: Double
      lateAt n i = reals [ if j == i then late else 0.5 | j <- [0 .. n - 1 :: Int] ]
      comesOut label day = do
        handedOver <- try (evaluate (parseDayCycleSky day))
        case handedOver of
          Left (ErrorCall _) -> pure ()
          Right _            -> fail ("handed over before it was worked out: " ++ label)
      skies = [key 0 "sky-a", key 0.5 "sky-b"]
  forM_ ([ (name, n, i) | (name, n) <- [ ("water_fog_color", 3), ("normal_scale", 3)
                                       , ("wave1_direction", 2), ("wave2_direction", 2) ]
                        , i <- [0 .. n - 1] ]
         ++ [ (name, 1, 0) | name <- [ "water_fog_density", "fresnel_scale", "fresnel_offset"
                                     , "blur_multiplier", "scale_above", "scale_below"
                                     , "underwater_fog_mod" ] ]) $ \(name, n, i) ->
    forM_ [[key 0 "w-late"], [key 0.25 "w-day", key 0.75 "w-late"]] $ \track ->
      comesOut (name ++ " " ++ show i ++ ", keyframes: " ++ show (length track)) (reply (cycleOf
        [("w-day", water [("water_fog_density", LLSDReal 2)]), ("w-late", water [(name, lateAt n i)])]
        track skies))

  -- The sky: a track above the first one that changes, and the heights of the tracks.
  let plain = dict [("type", LLSDString "sky"), ("sun_rotation", reals [0, 0, 0, 1])]
      upperTrack frame = reply (dict
        [ ("frames", dict [("sky-a", plain), ("sky-b", plain), ("sky-late", frame)])
        , ("tracks", LLSDArray (V.fromList (map (LLSDArray . V.fromList)
            [[], skies, [], [key 0 "sky-a", key 0.5 "sky-late"]]))) ])
  forM_ [ (name, n, i) | (name, n) <- [ ("sun_rotation", 4), ("moon_rotation", 4), ("sunlight_color", 3)
                                      , ("ambient", 3), ("blue_density", 3), ("blue_horizon", 3)
                                      , ("cloud_color", 3), ("glow", 3), ("haze_density", 1) ]
                       , i <- [0 .. n - 1] ] $ \(name, n, i) ->
    comesOut ("sky " ++ name ++ " " ++ show i)
      (upperTrack (dict [("type", LLSDString "sky"), (name, lateAt n i)]))
  comesOut "track heights" (dict [("environment", dict
    [("day_cycle", cycleOf [] [] skies), ("track_altitudes", lateAt 3 2)])])

-- | What happens to the settings while the avatar moves.
data Event
  = Border                    -- a new region: its settings are asked for
  | FromRegion (Maybe LLSD)   -- the region's answer, or a failure
  | NewParcel                 -- another parcel: its settings are asked for
  | FromParcel (Maybe LLSD)
  | Limit Word64              -- the wait is over for the requests of this epoch

-- | The rule under test, and the one before it, which showed the region's or the
-- default water while an answer was on its way and swapped waters in one frame.
data Rule = Rule { keeps :: Bool, eases :: Bool }

-- | The water of every frame, 60 a second, for events at given seconds. Uses the
-- viewer's own functions for each decision.
play :: Rule -> Double -> [(Double, Event)] -> [WaterParams]
play rule seconds = go 0 (ReplyNone, ReplyNone, Nothing, defaultWaterParams) defaultWaterParams
  where
    go :: Int -> (EnvironmentReply, EnvironmentReply, Maybe DayCycle, WaterParams)
       -> WaterParams -> [(Double, Event)] -> [WaterParams]
    go n world shown events
      | now > seconds = []
      | otherwise = next : go (n + 1) world' next later
      where
        now = fromIntegral n / 60
        (due, later) = span ((<= now) . fst) events
        world'@(_, _, cycle', fixed) = foldl answer world (map snd due)
        wanted = case cycle' of
          Just dc | length (dcWaterFrames dc) > 1 -> interpWaterAt dc (realToFrac now)
          _ -> fixed
        next = if eases rule then easeWater (1 / 60) shown wanted else wanted

    answer (region, parcel, cycle', fixed) event =
      let (region', parcel') = case event of
            Border       -> (ReplyPending 1, ReplyNone)
            FromRegion r -> (maybe ReplyNone settings r, parcel)
            NewParcel    -> (region, ReplyPending 1)
            FromParcel p -> (region, maybe ReplyNone settings p)
            Limit epoch  -> (fst (giveUpOn epoch region), fst (giveUpOn epoch parcel))
          payload = esPayload <$> replySettings region'
      in if keeps rule && environmentPending region' parcel'
           then (region', parcel', cycle', fixed)
           else case selectEffectiveEnvironment (replySettings region') (replySettings parcel') of
             Nothing -> (region', parcel', Nothing, defaultWaterParams)
             Just s  -> ( region', parcel', parseDayCycleSky (esPayload s)
                        , snd (waterInForce (esPayload s) payload 0) )

    settings = either error ReplySettings . decodeEnvironmentSettings ExtEnvironmentCapability

-- | A border, a teleport or another parcel: no other water in between, no jump,
-- and never the old water for good.
waterChangeCases :: IO ()
waterChangeCases = do
  let thick d = water [("water_fog_density", LLSDReal d), ("water_fog_color", reals [0.1, 0.2, 0.3])]
      skies = [key 0 "sky-a", key 0.5 "sky-b"]
      one d = cycleOf [("w", thick d)] [key 0 "w"] skies
      region d = Just (replyFor (-1) (one d))
      parcel d = Just (replyFor 7 (one d))
      skyOnly = Just (replyFor 7 (cycleOf [] [] skies))
      twoWaters = Just (replyFor (-1)
        (cycleOf [("day", thick 3), ("night", thick 9)] [key 0.25 "day", key 0.75 "night"] skies))
      exactly d = parseWaterSettings (thick d)
      new = Rule True True
      before = Rule False True
      inA d = [(0, Border), (0, FromRegion (region d))]
      -- The frames from second 3 on: everything before has settled by then.
      densities rule events = drop 180 (map wpFogDensity (play rule 7 events))
      ends rule events = last (play rule 7 events)
      stays lo hi = all (\d -> d >= lo && d <= hi)
      biggestStep ds = maximum (zipWith (\a b -> abs (b - a)) ds (drop 1 ds))
      expect label ok = unless ok (fail (label ++ ": failed"))
      -- True: the check must hold for the new rule. False: it must fail for a broken one.
      check label rule wantOk events lo hi final = do
        let ds = densities rule events
            ok = stays lo hi ds && ends rule events == final
        expect (label ++ (if wantOk then "" else " (planted break must show)")) (ok == wantOk)

      border = inA 4 ++ [(3, Border), (3.6, FromRegion (region 8))]
      parcels = inA 2 ++ [(1, NewParcel), (1.2, FromParcel (parcel 6))
                         , (3, NewParcel), (3.5, FromParcel (parcel 8))]
      ontoParcel = inA 4 ++ [(3, Border), (3.1, NewParcel), (3.4, FromRegion (region 8))
                            , (3.8, FromParcel (parcel 5))]

  check "a border" new True border 4 8 (exactly 8)
  check "a border" before False border 4 8 (exactly 8)
  equal "a: the old water exactly, until the answer" (replicate 36 4) (take 36 (densities new border))
  expect "a: no jump" (biggestStep (densities new border) <= 0.4)
  expect "a: no jump (planted break must show)"
    (biggestStep (densities (Rule True False) border) > 0.4)

  check "b no answer" new True (inA 4 ++ [(3, Border), (3.6, FromRegion Nothing)])
    1.07 4 defaultWaterParams

  check "c parcel to parcel" new True parcels 6 8 (exactly 8)
  check "c parcel to parcel" before False parcels 6 8 (exactly 8)
  check "c parcel to the region's own" new True
    (inA 2 ++ [(1, NewParcel), (1.2, FromParcel (parcel 6)), (3, NewParcel), (3.5, FromParcel Nothing)])
    2 6 (exactly 2)

  check "d a day of water, then one water" new True
    [(0, Border), (0, FromRegion twoWaters), (3, Border), (3.6, FromRegion (region 8))]
    3 9 (exactly 8)

  check "e teleport onto a parcel" new True ontoParcel 4 5 (exactly 5)
  check "e teleport onto a parcel" before False ontoParcel 4 5 (exactly 5)

  check "f parcel with only a sky" new True
    (inA 4 ++ [(3, Border), (3.1, NewParcel), (3.2, FromParcel skyOnly), (3.8, FromRegion (region 8))])
    4 8 (exactly 8)

  -- i: an answer that never comes. The old water must not stay for good.
  let stalled = inA 4 ++ [(3, Border), (5, Limit 1)]
  check "i no answer: the default after the limit" new True stalled 1.07 4 defaultWaterParams
  check "i no answer, no limit" new False (inA 4 ++ [(3, Border)]) 1.07 4 defaultWaterParams
  check "i an answer after the limit still counts" new True
    (stalled ++ [(5.5, FromRegion (region 8))]) 1.07 8 (exactly 8)
  check "i an answer before the limit stays" new True (border ++ [(5, Limit 1)]) 4 8 (exactly 8)
  check "i a parcel without an answer: the region's" new True
    (inA 4 ++ [(3, NewParcel), (5, Limit 1)]) 4 4 (exactly 4)
  check "i a parcel with only a sky, the region without an answer" new True
    (inA 4 ++ [(3, Border), (3.1, NewParcel), (3.2, FromParcel skyOnly), (5, Limit 1)])
    1.07 4 defaultWaterParams
  equal "i the limit of an older request ends nothing" (replicate 36 4)
    (take 36 (densities new (inA 4 ++ [(3, Border), (3.2, Limit 0), (3.6, FromRegion (region 8))])))

  -- g: wave directions are never between two waters'. A wave stands at its speed
  -- (the length of its direction) times the whole wave time: a direction on its
  -- way would sweep that through hundreds of turns, and the waves would race.
  let heading d (x1, y1) (x2, y2) = water
        [ ("water_fog_density", LLSDReal d), ("water_fog_color", reals [0.1, 0.2, 0.3])
        , ("wave1_direction", reals [x1, y1]), ("wave2_direction", reals [x2, y2]) ]
      westLLSD = heading 4 (-1.6, 0.6) (1.1, -1.6)
      eastLLSD = heading 8 (1.0, 0.2) (0.3, 2.4)
      west = parseWaterSettings westLLSD
      east = parseWaterSettings eastLLSD
      headings w = (wpWaveDir1 w, wpWaveDir2 w)
      easing = take 180 (drop 1 (iterate (\was -> easeWater (1 / 60) was east) west))
      dayOfTwo = parseDayCycleSky (reply (cycleOf [("w", westLLSD), ("e", eastLLSD)]
                                                  [key 0 "w", key 0.5 "e"] skies))
      overTheDay = [ interpWaterAtPos dc (fromIntegral n / 200) | Just dc <- [dayOfTwo], n <- [0 .. 199 :: Int] ]
  expect "g: the two waters do differ" (headings west /= headings east)
  expect "g: easing takes the new directions at once" (all ((== headings east) . headings) easing)
  expect "g: and still ends on the new water" (last easing == east)
  expect "g: while the rest is on its way" (all ((< 5) . wpFogDensity) (take 1 easing))
  expect "g: over a day each hour has one water's directions"
    (length overTheDay == 200 && all ((`elem` [headings west, headings east]) . headings) overTheDay)
  expect "g: and both have their hours"
    (all (`elem` map headings overTheDay) [headings west, headings east])

-- | The wait beside a request, with a limit of a thousandth of a second.
answerLimitCases :: IO ()
answerLimitCases = do
  let after reply epoch = do
        replyRef <- newIORef reply
        shown <- newIORef (0 :: Int)
        watchForAnswer 1000 epoch replyRef (modifyIORef' shown (+ 1))
        (,) <$> readIORef replyRef <*> readIORef shown
  equal "j still open: failed, and shown once" (ReplyNone, 1) =<< after (ReplyPending 5) 5
  equal "j a newer request is left alone" (ReplyPending 6, 0) =<< after (ReplyPending 6) 5
  equal "j answered in time: nothing to do" (ReplyNone, 0) =<< after ReplyNone 5

-- | The wave clock: one speed at every frame rate, no jump after a hitch, and a
-- clean start-over.
waveClockCases :: IO ()
waveClockCases = do
  let expect label ok = unless ok (fail ("h " ++ label ++ ": failed"))
      near a b = abs (a - b) <= 0.001 * abs (b :: Double)
      run seconds fps t = iterate (stepWaveClock (1 / fromIntegral fps)) t !! (seconds * fps :: Int)
  expect "a second at 60 frames has the speed that is set" (near (run 1 60 0) waveClockSpeed)
  forM_ [20, 30, 144, 400] $ \fps ->
    expect ("the same speed at " ++ show fps ++ " frames per second") (near (run 10 fps 0) (10 * waveClockSpeed))
  expect "a hitch of 3 s counts for 0.1 s" (near (stepWaveClock 3 5) (5 + 0.1 * waveClockSpeed))
  equal "h time never runs backwards" 5 (stepWaveClock (-1) 5)
  let end = take 4000 (iterate (stepWaveClock (1 / 60)) (waveClockDay - 30))
  expect "never outside its length" (all (\t -> t >= 0 && t < waveClockDay) end)
  expect "starts over, keeping what is left" (near (last end) (3999 / 60 * waveClockSpeed - 30))
  -- The shaders turn the sea over the last seconds of the same length.
  forM_ ["water.vert", "water.frag"] $ \name -> do
    source <- BS.readFile ("engine/shaders/" ++ name)
    expect (name ++ " holds the same length")
      (("WAVE_DAY = " ++ show waveClockDay ++ ",") `isInfixOf` map (toEnum . fromIntegral) (BS.unpack source))

-- Small builders for replies.
-- | A region's own wave picture (normal_map) goes to the engine with the water
-- settings. The standard picture counts as none: our own waves stand in for it.
wavePictureCases :: IO ()
wavePictureCases = do
  let idFrom w = LLUUID (BS.pack [w .. w + 15])
      one = idFrom 1
      two = idFrom 101
      wears p = water [("normal_map", LLSDUUID p)]
      picture = wpWaveTextureId . parseWaterSettings
  equal "k own wave picture" one (picture (wears one))
  equal "k own wave picture, written as text" one
    (picture (water [("normal_map", LLSDString (uuidToString one))]))
  equal "k the standard wave picture is none" nullUUID (picture (wears defaultWaterNormal))
  equal "k a null wave picture is none" nullUUID (picture (wears nullUUID))
  equal "k no wave picture named" nullUUID (picture (water []))

  -- Two waters in a day, each with its own picture: at every hour one of the two, never a mix of their ids.
  let day = reply (cycleOf [("a", wears one), ("b", wears two)] [key 0.25 "a", key 0.75 "b"] [key 0 "sky-a"])
      hours = [ wpWaveTextureId (interpWaterAtPos dc (fromIntegral i / 96))
              | Just dc <- [parseDayCycleSky day], i <- [0 .. 95 :: Int] ]
  equal "k hours asked" 96 (length hours)
  unless (all (`elem` [one, two]) hours && one `elem` hours && two `elem` hours) $
    fail ("k wave picture through the day: " ++ show hours)

  -- Over a border into a region with another picture: the old one, then the new one, nothing between.
  -- The second region's water is thicker, so that easing takes a while.
  let region p d = Just (replyFor (-1) (cycleOf
        [("w", water [("normal_map", LLSDUUID p), ("water_fog_density", LLSDReal d)])] [key 0 "w"] [key 0 "sky-a"]))
      frames = drop 60 (map wpWaveTextureId (play (Rule True True) 7
        [(0, Border), (0, FromRegion (region one 1)), (3, Border), (3, FromRegion (region two 5))]))
      runs = foldr (\x rest -> if take 1 rest == [x] then rest else x : rest) [] frames
  equal "k wave picture over a border" [one, two] runs
  -- At once, not when the rest of the water has arrived: the engine fades the old picture out itself.
  equal "k the new wave picture comes at once" True (length (takeWhile (== one) frames) <= 121)

  -- Only a creator's own picture is fetched.
  let both = replyFor (-1) (cycleOf [("a", wears one), ("b", wears defaultWaterNormal)] [key 0 "a"] [key 0 "sky-a"])
  equal "k wave pictures to fetch" (Right [one])
    (environmentTextureIds <$> decodeEnvironmentSettings ExtEnvironmentCapability both)

  -- Its numbers are asked for together with its download, in every region and for every water of the day. Asked for
  -- later, it has arrived as colours already, and nothing in the world would fetch it again. The sun stays colours.
  let sun = idFrom 201
      sunny s = ("sky-sun", dict [("type", LLSDString "sky"), ("sun_rotation", reals [0, 0, 0, 1]), ("sun_id", LLSDUUID s)])
      regionOf waters = either (const Nothing) Just $ decodeEnvironmentSettings ExtEnvironmentCapability $
        replyFor (-1) (cycleOf (sunny sun : waters) [key 0 "w"] [key 0 "sky-sun"])
  asked <- newIORef []
  forM_ [[("w", wears one)], [("w", wears two)], [("w", wears one), ("x", wears two)], [("w", wears defaultWaterNormal)]] $ \waters ->
    activateEffectiveEnvironment (\waves assets -> modifyIORef' asked (++ [(waves, assets)])) (const (pure ()))
      (regionOf waters) Nothing
  equal "k wave pictures asked for as numbers, then everything to fetch"
    [([one], [one, sun]), ([two], [two, sun]), ([one, two], [one, two, sun]), ([], [sun])] =<< readIORef asked

  -- A parcel with a sky of its own only: the region's water stays, so its picture is asked for too. With water of its own: the parcel's alone.
  let sunHere = idFrom 202
      parcelOf waters track = either (const Nothing) Just $ decodeEnvironmentSettings ExtEnvironmentCapability $
        replyFor 7 (cycleOf (sunny sunHere : waters) track [key 0 "sky-sun"])
  onParcel <- newIORef []
  forM_ [parcelOf [] [], parcelOf [("w", wears two)] [key 0 "w"]] $ \parcel ->
    activateEffectiveEnvironment (\waves assets -> modifyIORef' onParcel (++ [(waves, assets)])) (const (pure ()))
      (regionOf [("w", wears one)]) parcel
  equal "k the region's wave picture on a parcel with a sky only" [([one], [one, sunHere]), ([two], [two, sunHere])] =<< readIORef onParcel

  -- A new environment: its pictures stand behind the queued ones, each once, with none of their failed tries counted any more
  -- (three of them, about 20 s, would keep a picture away until the next teleport), and nothing else is wanted now.
  queue <- newTVarIO [two]
  belongs <- newTVarIO (Set.fromList [two])
  tries <- newTVarIO (Map.fromList [(one, 3), (two, 3)])
  added <- atomically $ wantNow queue belongs tries [one, one]
  after <- (,,) <$> readTVarIO queue <*> readTVarIO belongs <*> readTVarIO tries
  equal "k a new environment asks for its pictures with fresh tries"
    (1 :: Int, ([two, one], Set.fromList [one], Map.fromList [(two, 3)])) (added, after)

  -- The put-back after a failed answer or a refused upload, by itself: once, after the wait, not for an environment that is gone by then.
  waiting <- newTVarIO [two]
  wanted <- newTVarIO True
  requeueAfter waiting (readTVar wanted) 0.01 one
  requeueAfter waiting (readTVar wanted) 0.02 one
  threadDelay 300000
  equal "k put back once after the wait" [two, one] =<< readTVarIO waiting
  atomically $ writeTVar waiting [] >> writeTVar wanted False
  requeueAfter waiting (readTVar wanted) 0.01 one
  threadDelay 300000
  equal "k not put back for an environment that is gone" [] =<< readTVarIO waiting

  -- What the engine reads: 96 bytes, the id in the last 16.
  let sent = (parseWaterSettings (wears one)) { wpScaleAbove = 0.25 }
  (bytes, back) <- alloca $ \p -> poke p sent >> ((,) <$> peekArray 96 (castPtr p) <*> peek p)
  equal "k size of the water settings" 96 (sizeOf sent)
  equal "k the id lies at byte 80" [1 .. 16] (drop 80 bytes :: [Word8])
  equal "k water settings there and back" sent back

reals :: [Double] -> LLSD
reals = LLSDArray . V.fromList . map LLSDReal

dict :: [(String, LLSD)] -> LLSD
dict = LLSDMap . Map.fromList

water :: [(String, LLSD)] -> LLSD
water kvs = mapInsert "type" (LLSDString "water") (dict kvs)

key :: Double -> String -> LLSD
key t name = dict [("key_keyframe", LLSDReal t), ("key_name", LLSDString name)]

cycleOf :: [(String, LLSD)] -> [LLSD] -> [LLSD] -> LLSD
cycleOf waters waterTrack skyTrack = dict
  [ ("frames", dict (waters ++ [("sky-a", sky), ("sky-b", sky)]))
  , ("tracks", LLSDArray (V.fromList (map (LLSDArray . V.fromList) [waterTrack, skyTrack, [], [], []]))) ]
  where sky = dict [("type", LLSDString "sky"), ("sun_rotation", reals [0, 0, 0, 1])]

reply :: LLSD -> LLSD
reply dayCycle = dict [("environment", dict
  [("day_cycle", dayCycle), ("day_length", LLSDInteger 14400), ("day_offset", LLSDInteger 57600)])]

-- | A reply with a day of this length and offset (seconds) over which the water changes evenly: its fresnel offset is
-- 0 at the start of the day and 1 at its end. For the day clock's test in Main.
evenWaterDay :: Float -> Float -> LLSD
evenWaterDay dayLength dayOffset = dict [("environment", dict
  [ ("day_length", LLSDReal (realToFrac dayLength)), ("day_offset", LLSDReal (realToFrac dayOffset))
  , ("day_cycle", cycleOf [("start", at 0), ("end", at 1)] [key 0 "start", key 1 "end"] [key 0 "sky-a"]) ])]
  where at x = water [("fresnel_offset", LLSDReal x)]

-- | The same for a region (-1) or a parcel's local number.
replyFor :: Integer -> LLSD -> LLSD
replyFor who dayCycle = dict [("environment", dict
  [ ("parcel_id", LLSDInteger (fromIntegral who)), ("day_cycle", dayCycle)
  , ("day_length", LLSDInteger 14400), ("day_offset", LLSDInteger 57600) ])]

load :: FilePath -> IO LLSD
load path = either (fail . ((path ++ ": ") ++)) pure . deserialize =<< BS.readFile path

equal :: (Eq a, Show a) => String -> a -> a -> IO ()
equal label expected actual = unless (expected == actual) $
  fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
