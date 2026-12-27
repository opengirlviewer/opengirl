-- | Renderer-independent decoding for region and parcel environment data.
--
-- This module is the EEP data boundary: capability responses become typed
-- metadata plus retained LLSD setting payloads.  A later rendering rung can
-- translate those payloads without coupling network/decode code to renderer
-- parameter types.
module Viewer.EnvironmentSettings
  ( EnvironmentCapability(..)
  , EnvironmentScope(..)
  , SettingsKind(..)
  , EnvironmentAsset(..)
  , EnvironmentKeyframe(..)
  , EnvironmentTrack(..)
  , EnvironmentSettings(..)
  , EnvironmentFetchState(..)
  , EnvironmentReply(..)
  , replySettings
  , environmentPending
  , answerLimit
  , giveUpOn
  , watchForAnswer
  , settingsAssetTypeId
  , defaultEnvironmentFetchState
  , decodeEnvironmentSettings
  , selectEffectiveEnvironment
  , activateEffectiveEnvironment
  , environmentTextureIds
  , environmentWaveIds
  , parcelEnvironmentUrl
  , summarizeEnvironmentState
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef')
import Data.List (find)
import Data.Maybe (mapMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector as V
import Data.Word (Word64)

import LLCommon.AssetType (LLAssetType, pattern AT_SETTINGS)
import LLCommon.LLSD
  ( LLSD(..), asBoolean, asInteger, asReal, asString, asUUID
  , mapGet, mapHas
  )
import LLCommon.UUID (LLUUID, defaultWaterNormal, isNull, uuidToString)

-- | Capability which supplied an environment response.
data EnvironmentCapability
  = ExtEnvironmentCapability
  | LegacyEnvironmentCapability
  deriving (Eq, Show)

-- | Scope declared by the response.  ExtEnvironment uses parcel_id=-1 for
-- the region environment and a non-negative local parcel ID for an override.
data EnvironmentScope
  = RegionEnvironment
  | ParcelEnvironment !Int
  | UnknownEnvironmentScope
  deriving (Eq, Show)

-- | The three setting payload kinds carried by EEP.
data SettingsKind
  = SkySettings
  | WaterSettings
  | DayCycleSettings
  | UnknownSettings !String
  deriving (Eq, Show)

-- | One named or embedded settings payload.  The LLSD is intentionally kept:
-- it is the clean handoff point for the future renderer translator.
data EnvironmentAsset = EnvironmentAsset
  { eaKey      :: !String
  , eaKind     :: !SettingsKind
  , eaName     :: !(Maybe String)
  , eaSettings :: !LLSD
  } deriving (Eq, Show)

-- | A normalized day-cycle position and its reference into the frame map.
data EnvironmentKeyframe = EnvironmentKeyframe
  { ekPosition :: !Double
  , ekAssetKey :: !String
  } deriving (Eq, Show)

-- | One EEP track.  Track zero is water; tracks one through four are skies.
data EnvironmentTrack = EnvironmentTrack
  { etIndex     :: !Int
  , etKind      :: !SettingsKind
  , etKeyframes :: ![EnvironmentKeyframe]
  } deriving (Eq, Show)

-- | Typed, renderer-independent environment state decoded from LLSD.
data EnvironmentSettings = EnvironmentSettings
  { esSource             :: !EnvironmentCapability
  , esScope              :: !EnvironmentScope
  , esName               :: !(Maybe String)
  , esRegionId           :: !(Maybe LLUUID)
  , esVersion            :: !(Maybe Int)
  , esDayHash            :: !(Maybe Int)
  , esDayLengthSeconds   :: !(Maybe Double)
  , esDayOffsetSeconds   :: !(Maybe Double)
  , esIsDefault          :: !(Maybe Bool)
  , esTrackAltitudes     :: ![Double]
  , esSkySettings        :: ![EnvironmentAsset]
  , esWaterSettings      :: ![EnvironmentAsset]
  , esDayCycleSettings   :: !(Maybe EnvironmentAsset)
  , esTracks             :: ![EnvironmentTrack]
  , esPayload            :: !LLSD
  } deriving (Eq, Show)

-- | Current fetch state stored beside the existing environment refs.
data EnvironmentFetchState
  = EnvironmentDefaults
      { efsRegionHint :: !String
      , efsReason     :: !String
      }
  | EnvironmentFetched
      { efsRegionHint :: !String
      , efsSettings   :: !EnvironmentSettings
      }
  deriving (Eq, Show)

-- | What is known right now about the region's or the parcel's own settings.
data EnvironmentReply
  = ReplyPending !Word64                  -- ^ asked for under this epoch, no answer yet
  | ReplyNone                             -- ^ no settings of its own, or the request failed
  | ReplySettings !EnvironmentSettings
  deriving (Eq, Show)

{-# INLINE replySettings #-}
replySettings :: EnvironmentReply -> Maybe EnvironmentSettings
replySettings (ReplySettings settings) = Just settings
replySettings _                        = Nothing

-- | Is an answer that decides the environment still on its way (region first,
-- then parcel)? Then the sky and water on the screen stay as they are, so nothing
-- else shows up for a moment between two regions or two parcels. A request whose
-- answer doesn't come counts as failed after 'answerLimit', so the old ones are
-- never kept for good. A parcel with water of its own needs nothing from its region.
{-# INLINE environmentPending #-}
environmentPending :: EnvironmentReply -> EnvironmentReply -> Bool
environmentPending region parcel = case (region, parcel) of
  (_, ReplyPending _)               -> True
  (ReplyPending _, ReplySettings p) -> null (esWaterSettings p)
  (ReplyPending _, ReplyNone)       -> True
  _                                 -> False

-- | How long the sky and water wait for an answer, in microseconds. The HTTP
-- client's own limit is no help on Windows: a read that has stalled there only
-- notices it once it returns.
answerLimit :: Int
answerLimit = 15 * 1000000

-- | The request of this epoch counts as failed, if it is still open. An answer
-- that came, or a newer request, stays as it is.
{-# INLINE giveUpOn #-}
giveUpOn :: Word64 -> EnvironmentReply -> (EnvironmentReply, Bool)
giveUpOn epoch reply = case reply of
  ReplyPending asked | asked == epoch -> (ReplyNone, True)
  _                                   -> (reply, False)

-- | Runs beside a request: waits, gives up on it if it is still open, and then
-- shows what there is without it. The request itself goes on, and a late answer
-- applies as long as its epoch is current.
{-# INLINE watchForAnswer #-}
watchForAnswer :: Int -> Word64 -> IORef EnvironmentReply -> IO () -> IO ()
watchForAnswer microseconds epoch replyRef showWithout = do
  threadDelay microseconds
  gaveUp <- atomicModifyIORef' replyRef (giveUpOn epoch)
  when gaveUp showWithout

-- | Inventory asset type for sky, water, and day-cycle setting objects.
{-# INLINE settingsAssetTypeId #-}
settingsAssetTypeId :: LLAssetType
settingsAssetTypeId = AT_SETTINGS

{-# INLINE defaultEnvironmentFetchState #-}
defaultEnvironmentFetchState :: String -> String -> EnvironmentFetchState
defaultEnvironmentFetchState = EnvironmentDefaults

-- | Decode either the modern ExtEnvironment envelope or the older
-- EnvironmentSettings sky/water wrapper.
{-# INLINE decodeEnvironmentSettings #-}
decodeEnvironmentSettings
  :: EnvironmentCapability -> LLSD -> Either String EnvironmentSettings
decodeEnvironmentSettings ExtEnvironmentCapability = decodeExtended
decodeEnvironmentSettings LegacyEnvironmentCapability = decodeLegacy

-- | Select the active environment in protocol priority order.  A parcel value
-- is accepted only when it declares parcel scope, which prevents a bare region
-- response returned to a parcel query from shadowing the region setting.
{-# INLINE selectEffectiveEnvironment #-}
selectEffectiveEnvironment
  :: Maybe EnvironmentSettings
  -> Maybe EnvironmentSettings
  -> Maybe EnvironmentSettings
selectEffectiveEnvironment regionSettings parcelSettings =
  case parcelSettings of
    Just settings@EnvironmentSettings{esScope = ParcelEnvironment _} -> Just settings
    _ -> regionSettings

-- | Apply one effective environment and request all of its texture references.
-- The callbacks make the policy independently testable without a renderer or
-- live texture service.  The first one gets the wave pictures, then everything
-- to fetch, those included.  A parcel with a sky only leaves the region's water in
-- force ('Viewer.EEPParser.waterInForce'), so the region's wave pictures are asked
-- for with it.
{-# INLINE activateEffectiveEnvironment #-}
activateEffectiveEnvironment
  :: Monad m
  => ([LLUUID] -> [LLUUID] -> m ())
  -> (EnvironmentSettings -> m ())
  -> Maybe EnvironmentSettings
  -> Maybe EnvironmentSettings
  -> m (Maybe EnvironmentSettings)
activateEffectiveEnvironment requestTextures applySettings regionSettings parcelSettings =
  case selectEffectiveEnvironment regionSettings parcelSettings of
    Nothing -> pure Nothing
    selected@(Just settings) -> do
      let regionWaves
            | null (esWaterSettings settings) = maybe [] environmentWaveIds regionSettings
            | otherwise                       = []
          withThose ids = Set.toList (Set.fromList (ids ++ regionWaves))
      requestTextures (withThose (environmentWaveIds settings)) (withThose (environmentTextureIds settings))
      applySettings settings
      pure selected

-- | Texture assets referenced by every retained sky/water frame.  Restricting
-- extraction to documented environment keys avoids accidentally treating
-- region IDs, frame IDs, or unrelated UUID-valued metadata as textures.
-- The standard wave picture is left out: our own waves stand in for it.
{-# INLINE environmentTextureIds #-}
environmentTextureIds :: EnvironmentSettings -> [LLUUID]
environmentTextureIds = assetIdsUnder
  [ "sun_id", "moon_id", "cloud_id", "bloom_id", "halo_id"
  , "rainbow_id", "normal_map"
  ]

-- | The wave pictures among them, of every water in the day.  They hold
-- directions, not colours, and the engine must know that before one arrives
-- ('Viewer.TextureCache.requestEnvironmentTextures').
{-# INLINE environmentWaveIds #-}
environmentWaveIds :: EnvironmentSettings -> [LLUUID]
environmentWaveIds = assetIdsUnder ["normal_map"]

assetIdsUnder :: [String] -> EnvironmentSettings -> [LLUUID]
assetIdsUnder keys = Set.toList . Set.fromList . collect . esPayload
  where
    textureKeys = Set.fromList keys
    collect (LLSDMap values) = concatMap collectEntry (Map.toList values)
    collect (LLSDArray values) = concatMap collect (V.toList values)
    collect _ = []
    collectEntry (key, value)
      | Set.member key textureKeys =
          let assetId = asUUID value
          in [assetId | not (isNull assetId), assetId /= defaultWaterNormal]
      | otherwise = collect value

-- | Add the ExtEnvironment parcel selector without disturbing any capability
-- query parameters already supplied by the simulator.
{-# INLINE parcelEnvironmentUrl #-}
parcelEnvironmentUrl :: String -> Int -> String
parcelEnvironmentUrl capUrl parcelId =
  capUrl ++ separator ++ "parcelid=" ++ show parcelId
  where
    separator
      | null capUrl = "?"
      | last capUrl == '?' || last capUrl == '&' = ""
      | '?' `elem` capUrl = "&"
      | otherwise = "?"

decodeExtended :: LLSD -> Either String EnvironmentSettings
decodeExtended supplied = do
  root <- requireMap "ExtEnvironment response" (unwrapFirst supplied)
  if mapHas "success" root && not (asBoolean (mapGet "success" root))
    then Left "ExtEnvironment reported success=false"
    else do
      let nested = mapGet "environment" root
          env = case nested of
            LLSDMap _ -> nested
            _         -> root
          dayCycle = firstMap [mapGet "day_cycle" env, mapGet "daycycle" env]
          frames = maybe LLSDUndefined (mapGet "frames") dayCycle
          frameAssets = assetsFromFrameMap frames
          directSky = assetAtKey SkySettings "sky" env
          directWater = assetAtKey WaterSettings "water" env
          skies = filter ((== SkySettings) . eaKind) frameAssets ++ directSky
          waters = filter ((== WaterSettings) . eaKind) frameAssets ++ directWater
          dayAsset = fmap (mkAsset "day_cycle" DayCycleSettings) dayCycle
      if null skies && null waters && dayAsset == Nothing
        then Left "ExtEnvironment response contains no environment settings"
        else Right EnvironmentSettings
          { esSource = ExtEnvironmentCapability
          , esScope = decodeScope env
          , esName = dayCycle >>= nonEmptyValue . mapGet "name"
          , esRegionId = optionalUUID "region_id" env
          , esVersion = optionalInt "env_version" env
          , esDayHash = optionalInt "day_hash" env
          , esDayLengthSeconds = optionalReal "day_length" env
          , esDayOffsetSeconds = optionalReal "day_offset" env
          , esIsDefault = optionalBool "is_default" env
          , esTrackAltitudes = arrayReals (firstDefined
              [mapGet "track_altitudes" env, mapGet "track_altitudes" root])
          , esSkySettings = skies
          , esWaterSettings = waters
          , esDayCycleSettings = dayAsset
          , esTracks = maybe [] decodeTracks dayCycle
          , esPayload = supplied
          }

decodeLegacy :: LLSD -> Either String EnvironmentSettings
decodeLegacy supplied = do
  outer <- requireMap "EnvironmentSettings response" (unwrapFirst supplied)
  let skies = legacyAssets SkySettings "skySettings" (mapGet "skySettings" outer)
      waters = legacyAssets WaterSettings "waterSettings" (mapGet "waterSettings" outer)
  if null skies && null waters
    then Left "EnvironmentSettings response contains no sky or water settings"
    else Right EnvironmentSettings
      { esSource = LegacyEnvironmentCapability
      , esScope = decodeScope outer
      , esName = nonEmptyValue (mapGet "name" outer)
      , esRegionId = optionalUUID "region_id" outer
      , esVersion = optionalInt "env_version" outer
      , esDayHash = Nothing
      , esDayLengthSeconds = optionalReal "day_length" outer
      , esDayOffsetSeconds = optionalReal "day_offset" outer
      , esIsDefault = optionalBool "is_default" outer
      , esTrackAltitudes = []
      , esSkySettings = skies
      , esWaterSettings = waters
      , esDayCycleSettings = Nothing
      , esTracks = []
      , esPayload = supplied
      }

requireMap :: String -> LLSD -> Either String LLSD
requireMap _ value@(LLSDMap _) = Right value
requireMap label _ = Left (label ++ " is not an LLSD map")

unwrapFirst :: LLSD -> LLSD
unwrapFirst (LLSDArray values)
  | not (V.null values) = V.head values
unwrapFirst value = value

firstMap :: [LLSD] -> Maybe LLSD
firstMap = find isMap
  where
    isMap (LLSDMap _) = True
    isMap _           = False

firstDefined :: [LLSD] -> LLSD
firstDefined values = case find isDefinedValue values of
  Just value -> value
  Nothing    -> LLSDUndefined
  where
    isDefinedValue LLSDUndefined = False
    isDefinedValue _             = True

assetsFromFrameMap :: LLSD -> [EnvironmentAsset]
assetsFromFrameMap (LLSDMap frames) =
  [ mkAsset key (settingsKind frame) frame
  | (key, frame@(LLSDMap _)) <- Map.toList frames
  ]
assetsFromFrameMap _ = []

assetAtKey :: SettingsKind -> String -> LLSD -> [EnvironmentAsset]
assetAtKey kind key parent = case mapGet key parent of
  value@(LLSDMap _) -> [mkAsset key kind value]
  LLSDArray values  ->
    [ mkAsset (key ++ ":" ++ show index) kind value
    | (index, value@(LLSDMap _)) <- zip [0 :: Int ..] (V.toList values)
    ]
  _ -> []

legacyAssets :: SettingsKind -> String -> LLSD -> [EnvironmentAsset]
legacyAssets = assetAtValue

assetAtValue :: SettingsKind -> String -> LLSD -> [EnvironmentAsset]
assetAtValue kind key value = case value of
  item@(LLSDMap _) -> [mkAsset key kind item]
  LLSDArray items  ->
    [ mkAsset (key ++ ":" ++ show index) kind item
    | (index, item@(LLSDMap _)) <- zip [0 :: Int ..] (V.toList items)
    ]
  _ -> []

mkAsset :: String -> SettingsKind -> LLSD -> EnvironmentAsset
mkAsset key kind payload = EnvironmentAsset
  { eaKey = key
  , eaKind = kind
  , eaName = nonEmptyValue (mapGet "name" payload)
  , eaSettings = payload
  }

settingsKind :: LLSD -> SettingsKind
settingsKind payload = case asString (mapGet "type" payload) of
  "sky"      -> SkySettings
  "water"    -> WaterSettings
  "daycycle" -> DayCycleSettings
  ""         -> UnknownSettings ""
  other      -> UnknownSettings other

decodeScope :: LLSD -> EnvironmentScope
decodeScope value
  | not (mapHas "parcel_id" value) = UnknownEnvironmentScope
  | parcelId == -1                 = RegionEnvironment
  | parcelId >= 0                  = ParcelEnvironment parcelId
  | otherwise                      = UnknownEnvironmentScope
  where
    parcelId = fromIntegral (asInteger (mapGet "parcel_id" value))

decodeTracks :: LLSD -> [EnvironmentTrack]
decodeTracks dayCycle = case mapGet "tracks" dayCycle of
  LLSDArray tracks -> zipWith decodeTrack [0..] (V.toList tracks)
  _                -> []

decodeTrack :: Int -> LLSD -> EnvironmentTrack
decodeTrack index entries = EnvironmentTrack
  { etIndex = index
  , etKind = if index == 0 then WaterSettings else SkySettings
  , etKeyframes = case entries of
      LLSDArray values -> mapMaybe decodeKeyframe (V.toList values)
      _                -> []
  }

decodeKeyframe :: LLSD -> Maybe EnvironmentKeyframe
decodeKeyframe entry@(LLSDMap _) =
  let keyValue = firstDefined [mapGet "key_keyframe" entry, mapGet "key" entry]
      nameValue = firstDefined [mapGet "key_name" entry, mapGet "name" entry]
      assetKey = asString nameValue
  in if null assetKey
       then Nothing
       else Just EnvironmentKeyframe
         { ekPosition = asReal keyValue
         , ekAssetKey = assetKey
         }
decodeKeyframe _ = Nothing

arrayReals :: LLSD -> [Double]
arrayReals (LLSDArray values) = map asReal (V.toList values)
arrayReals _ = []

optionalInt :: String -> LLSD -> Maybe Int
optionalInt key parent
  | mapHas key parent = Just (fromIntegral (asInteger (mapGet key parent)))
  | otherwise         = Nothing

optionalReal :: String -> LLSD -> Maybe Double
optionalReal key parent
  | mapHas key parent = Just (asReal (mapGet key parent))
  | otherwise         = Nothing

optionalBool :: String -> LLSD -> Maybe Bool
optionalBool key parent
  | mapHas key parent = Just (asBoolean (mapGet key parent))
  | otherwise         = Nothing

optionalUUID :: String -> LLSD -> Maybe LLUUID
optionalUUID key parent
  | not (mapHas key parent) = Nothing
  | isNull value            = Nothing
  | otherwise               = Just value
  where
    value = asUUID (mapGet key parent)

nonEmptyValue :: LLSD -> Maybe String
nonEmptyValue value = case asString value of
  ""   -> Nothing
  text -> Just text

-- | Stable, single-line evidence for both successful landing and fail-open.
{-# INLINE summarizeEnvironmentState #-}
summarizeEnvironmentState :: EnvironmentFetchState -> String
summarizeEnvironmentState state = case state of
  EnvironmentDefaults region reason ->
    "[EEP] region=" ++ field (knownOrUnknown region)
      ++ " scope=unknown source=none"
      ++ " sky=\"<default>\" water=\"<default>\" daycycle=\"<none>\""
      ++ " status=no-data reason=" ++ field reason
  EnvironmentFetched region settings ->
    "[EEP] region=" ++ field (environmentRegion region settings)
      ++ " scope=" ++ scopeLabel (esScope settings)
      ++ " source=" ++ capabilityLabel (esSource settings)
      ++ " sky=" ++ field (assetSummary "<none>" (esSkySettings settings))
      ++ " water=" ++ field (assetSummary "<none>" (esWaterSettings settings))
      ++ " daycycle=" ++ field (maybe "<none>" dayCycleSummary
                                      (esDayCycleSettings settings))
      ++ " status=loaded"

environmentRegion :: String -> EnvironmentSettings -> String
environmentRegion hint settings
  | Just regionId <- esRegionId settings = uuidToString regionId
  | not (null hint) = hint
  | otherwise = "<unknown>"

knownOrUnknown :: String -> String
knownOrUnknown "" = "<unknown>"
knownOrUnknown value = value

scopeLabel :: EnvironmentScope -> String
scopeLabel RegionEnvironment = "region"
scopeLabel (ParcelEnvironment parcelId) = "parcel:" ++ show parcelId
scopeLabel UnknownEnvironmentScope = "unknown"

capabilityLabel :: EnvironmentCapability -> String
capabilityLabel ExtEnvironmentCapability = "ExtEnvironment"
capabilityLabel LegacyEnvironmentCapability = "EnvironmentSettings"

assetSummary :: String -> [EnvironmentAsset] -> String
assetSummary fallback assets = case mapMaybe eaName assets of
  name:_ -> name
  [] | null assets -> fallback
     | otherwise   -> "<embedded:" ++ show (length assets) ++ ">"

dayCycleSummary :: EnvironmentAsset -> String
dayCycleSummary asset = maybe "<embedded>" id (eaName asset)

field :: String -> String
field = show . unwords . words
