{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
-- | Pure status view. Optional values are deliberately distinct from measured zero.
-- PIN_RENDER only: the caller supplies a snapshot; world buttons keep existing action IDs.
module Viewer.GUI.StatusBar
  ( StatusSnapshot(..), statusCommands, statusLegacyCommands, statusDockReserve, statusScale
  , workTopDeferLimit, workTopPlacementReady
  , statusSLT, sltLocalTime, statusCoordinates, statusMaturityTag
  , statusSessionKnown, statusNearbyCount, statusSessionLabel
  , statusGameMenuAction, statusNotificationsAction
  ) where

import Data.Char (isHexDigit)
import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Data.List (intersperse)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime(..), diffUTCTime)
import Data.Time.Calendar (toGregorian, fromGregorian, addDays)
import Data.Time.Calendar.WeekDate (toWeekDate)
import Data.Time.LocalTime (LocalTime, minutesToTimeZone, utcToLocalTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word32)
import Numeric (showFFloat)
import Viewer.GUI.Components (kit, secondary)
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.UITypes

-- Status opening actions occupy previously unused slots in the 7000-7099
-- console/status band. Manifest IDs 2029/2022 are WindowX close actions and
-- must never be emitted by these buttons. Repeated status clicks toggle closed.
statusGameMenuAction, statusNotificationsAction :: Word32
statusGameMenuAction = 7058
statusNotificationsAction = 7059

data StatusSnapshot = StatusSnapshot
  { statusHasSession :: !Bool
  , statusRegion :: !Text
  , statusParcel :: !Text
  , statusNow :: !UTCTime
  , statusStarted :: !(Maybe UTCTime)
  , statusFps :: !(Maybe Float)
  , statusFrameMs :: !(Maybe Float)
  , statusObjects :: !(Maybe Int)
  , statusNearby :: !(Maybe Int)
  , statusDrawDistance :: !(Maybe Float)
  , statusHudsHidden :: !Bool
  , statusTextHidden :: !Bool
  , statusPending :: !Int
  , statusHistory :: !Int
  , statusUnread :: !Int
  , statusPosition :: !(Maybe (Float,Float,Float))
  , statusMaturity :: !(Maybe Int)
  , statusBalance :: !(Maybe Int)
  , statusSimFps :: !(Maybe Float)
  , statusMusicMuted :: !(Maybe Bool)
    -- Just True = seated, or an object was granted animation this session: show "Get up" (7019).
    -- A Maybe, so a snapshot JSON written before this field still decodes (as Nothing = no button).
  , statusGetUp :: !(Maybe Bool)
  } deriving (Eq, Show, Generic)

instance ToJSON StatusSnapshot
instance FromJSON StatusSnapshot

finite :: Float -> Bool
finite x = not (isNaN x || isInfinite x)

-- Match the frozen kit's clamp, with a safe default for invalid preferences.
statusScale :: Float -> Float
statusScale s | finite s = max 0.5 (min 3 s)
              | otherwise = 1

-- SB1 fixes the bar height; stale native measurements cannot reserve a second row.
statusDockReserve :: Bool -> Float -> Float -> Float
statusDockReserve visible scale _measured
  | not visible = 0
  | otherwise = fromIntegral (ceiling (30 * statusScale scale) :: Int)

-- The engine publishes the work-area top (menu-bar bottom) from the PREVIOUS frame, so on the first
-- in-world frame it is still 0. A first-use window placement taken then sits a menu-bar height too
-- high, over the status bar (G5r 2026-10-20: 6 px at 1x, 25 px at 2x), and FirstUseEver never
-- re-applies it. Defer such a placement while the top reads 0, but only for a bounded number of UI
-- builds: a session that never publishes a menu bar still places the window, never "not yet" forever.
workTopDeferLimit :: Int
workTopDeferLimit = 5

-- | True when a first-use placement may be taken now: the top is published, or the deferral is spent.
{-# INLINE workTopPlacementReady #-}
workTopPlacementReady :: Float -> Int -> Bool
workTopPlacementReady workTop deferred = (finite workTop && workTop > 0) || deferred >= workTopDeferLimit

-- gsOurAgentId is populated by ViewerStateInit for an authenticated session.
-- Reject its empty/default value and nil UUID rather than treating location as login.
statusSessionKnown :: String -> Bool
statusSessionKnown agent =
  map T.length (T.splitOn "-" (T.pack agent)) == [8,4,4,4,12]
  && all isHexDigit digits && any (/= '0') digits
  where digits = filter (/= '-') agent

-- There is no "MapBlock reply received" flag. A nonempty list or a known self
-- index proves a sample; an empty initial list with index -1 does not prove zero.
statusNearbyCount :: Int -> Int -> Maybe Int
statusNearbyCount count selfIndex
  | count > 0 || selfIndex >= 0 = Just (max 0 count)
  | otherwise = Nothing

statusSessionLabel :: UTCTime -> UTCTime -> Maybe Text
statusSessionLabel now started
  | now < started = Nothing
  | otherwise =
      let minutes = floor (diffUTCTime now started / 60) :: Integer
          (hours, mins) = minutes `divMod` 60
      in Just ("Session " <> shown hours <> "h " <> shown mins <> "m")

shown :: Show a => a -> Text
shown = T.pack . show

positive :: Maybe Float -> Maybe Float
positive value = value >>= \x -> if finite x && x > 0 then Just x else Nothing

counted :: Maybe Int -> Maybe Int
counted value = value >>= \x -> if x >= 0 then Just x else Nothing

-- | Ordinary BeginWindow keeps the stable ##statsbar identity. KitStatus owns
-- font/material; retained as the frozen wire compatibility oracle.
-- 2026-11-04 (gate G1): the window comes from the manifest's StatsBar chrome row
-- (PanelSpec: PlainWindow "##statsbar"), the same BeginWindow "##statsbar" on the wire.
statusLegacyCommands :: Float -> Float -> Float -> StatusSnapshot -> [UICmd]
statusLegacyCommands rawScale width top snapshot
  | not (statusHasSession snapshot) || not (finite width) || width <= 0 = []
  | otherwise =
      [ Kit KitStatusBegin 0 "" scale 0 0
      , SetWindowPosAlways 0 top
      , SetWindowSizeAlways width 0
      , PanelSpec.panelWindowCommand "StatsBar"
      ] ++ concat (intersperse [kit KitStatusSeparator] (filter (not . null) groups))
        ++ [EndWindow, kit KitStatusEnd]
  where
    scale = statusScale rawScale
    clean = T.unwords . T.words
    region = clean (statusRegion snapshot)
    parcel = clean (statusParcel snapshot)
    locationKnown = not (T.null region)
    text value = [Kit KitStatusText 0 value 0 0 0]
    -- Tooltip is an older byte-bounded opcode, unlike Kit text. Budget it before
    -- serialization so a long multibyte location cannot be cut mid-codepoint.
    tip value = Tooltip $ case chunkForUI value of
      [] -> ""
      [part] -> part
      part:_ -> T.dropEnd 3 part <> "\x2026"
    -- Names alone may exceed the viewport or FFI text budget. Keep a conservative
    -- em-wide character bound; a longer original prefix is available in the tooltip.
    name value
      | T.null value = []
      | otherwise = text short ++ [tip value]
      where
        maxChars = max 1 (min 28 (floor (max 1 (width / scale - 40) / 17) :: Int))
        bounded = T.take maxChars value
        short = if T.length value > maxChars then T.take (max 0 (maxChars - 1)) bounded <> "\x2026" else bounded
    button :: Word32 -> Text -> Text -> [UICmd]
    button wid label hint =
      [Kit KitStatusButton wid label secondary 0 26, tip hint]
    metric suffix value = maybe [] (text . (<> suffix)) value
    notifications =
      button statusNotificationsAction
        ("Alerts" <> if statusPending snapshot > 0 then " " <> shown (statusPending snapshot) else "")
        (shown (max 0 (statusPending snapshot)) <> " pending; "
         <> shown (max 0 (statusHistory snapshot)) <> " in notification history")
    distance = case positive (statusDrawDistance snapshot) of
      Nothing -> []
      Just meters ->
        (if meters > 16 then button 7013 "-DD" "Decrease draw distance by 16 m" else [])
        ++ text ("DD " <> shown (round meters :: Integer) <> " m")
        ++ (if meters < 256 then button 7014 "+DD" "Increase draw distance by 16 m" else [])
    groups =
      [ button statusGameMenuAction "OpenGirl" "Show / hide game menu"
      , name region ++ name parcel
      , text (T.pack (formatTime defaultTimeLocale "%H:%M UTC" (statusNow snapshot)))
        ++ maybe [] text (statusStarted snapshot >>= statusSessionLabel (statusNow snapshot))
      , metric " fps" (shown . (round :: Float -> Integer) <$> positive (statusFps snapshot))
        ++ metric " ms" (T.pack . (\v -> showFFloat (Just 1) v "") <$> positive (statusFrameMs snapshot))
        ++ metric " obj" (shown <$> counted (statusObjects snapshot))
        ++ metric " nearby" (shown <$> counted (statusNearby snapshot))
      , distance
      , button 7017 (if statusHudsHidden snapshot then "HUDs off" else "HUDs on")
          "Show / hide HUD attachments (F9)"
        ++ button 7018 (if statusTextHidden snapshot then "Text off" else "Text on")
          "Show / hide floating object text (F8)"
        ++ if locationKnown
             then button 7016 "SLURL" "Put the current region SLURL in chat"
                  ++ button 7010 "Home" "Teleport home"
             else []
      , notifications ++ if statusUnread snapshot > 0
          then text ("IM " <> shown (statusUnread snapshot)) else []
      ]

{-# INLINE statusLegacyCommands #-}
{-# INLINE statusDockReserve #-}
{-# INLINE statusScale #-}
{-# INLINE statusSessionKnown #-}
{-# INLINE statusNearbyCount #-}
{-# INLINE statusSessionLabel #-}
{-# INLINE statusGameMenuAction #-}
{-# INLINE statusNotificationsAction #-}


-- Pacific civil time, including both DST transitions (current US rules since2007).
statusSLT :: UTCTime -> Text
statusSLT = T.pack . formatTime defaultTimeLocale "%H:%M SLT" . sltLocalTime

-- | The one Second Life clock: the top bar, chat and IM lines and /time all read it. Never the PC's own time zone.
sltLocalTime :: UTCTime -> LocalTime
sltLocalTime now = utcToLocalTime (minutesToTimeZone offset) now
  where
    (year,_,_) = toGregorian (utctDay now)
    firstSunday month =
      let first = fromGregorian year month 1
          (_,_,weekday) = toWeekDate first
      in addDays (fromIntegral ((7-weekday) `mod` 7)) first
    beginDST = UTCTime (addDays 7 (firstSunday 3)) (10*3600)
    endDST = UTCTime (firstSunday 11) (9*3600)
    offset = if now >= beginDST && now < endDST then -420 else -480

statusCoordinates :: Maybe (Float,Float,Float) -> Maybe Text
statusCoordinates value = value >>= \(x,y,z) ->
  if all finite [x,y,z] then Just (T.intercalate ", " (map (shown . (round :: Float -> Integer)) [x,y,z]))
  else Nothing

statusMaturityTag :: Maybe Int -> Maybe Text
statusMaturityTag (Just 13) = Just "G"
statusMaturityTag (Just 21) = Just "M"
statusMaturityTag (Just 42) = Just "A"
statusMaturityTag _ = Nothing

-- Status wire extension is opt-in: Begin.f[2]=1. Existing Kit opcode numbers
-- and the legacy zero-flag interpretation are unchanged. Native SB1 plans a
-- single fixed row from actual font metrics and prioritizes complete controls.
-- Text.f[1]: plain0, brand1, pin/region2, number+unit3, money4, maturity5.
-- Button.f[1]=active toggle; f[2]=icon; f[3]=unread badge count. All hit boxes
-- Separator.f[1]:0 hairline,1 measured keep-group(f[2] gap),2 end,3 flex spacer.
-- Controls retain normal26*scale height. Icons: home1,speaker2,muted3,IM4,menu5,bell6,-7,+8,
-- (pin9 = the region text's own glyph), bookmark10.
statusCommands :: Float -> Float -> Float -> StatusSnapshot -> [UICmd]
statusCommands rawScale width top snapshot
  | not (statusHasSession snapshot) || not (finite width) || width <= 0 = []
  | otherwise =
      [Kit KitStatusBegin 0 "" scale 1 0, SetWindowPosAlways 0 top,
       SetWindowSizeAlways width 0, PanelSpec.panelWindowCommand "StatsBar"]
      ++ joinGroups (take 3 groups) ++ [layout 3 0] ++ joinGroups (drop 3 groups)
      ++ [EndWindow, kit KitStatusEnd]
  where
    scale = statusScale rawScale
    clean = T.unwords . T.words
    region = clean (statusRegion snapshot)
    parcel = clean (statusParcel snapshot)
    locationKnown = not (T.null region)
    text role value = [Kit KitStatusText 0 value role 0 0]
    layout directive gap = Kit KitStatusSeparator 0 "" directive gap 0
    keep gap commands = if null commands then [] else [layout 1 gap] ++ commands ++ [layout 2 0]
    joinGroups = concat . intersperse [kit KitStatusSeparator] . filter (not . null)
    tip value = Tooltip $ case chunkForUI value of
      [] -> ""
      [part] -> part
      part:_ -> T.dropEnd 3 part <> "\x2026"
    regionChars = max 1 (min 24 (floor (max 1 (width / scale - 40) / 17) :: Int))
    shortName = if T.length region > regionChars then T.take (max 0 (regionChars-1)) region <> "\x2026" else region
    locationTip = region <> if T.null parcel then "" else " / " <> parcel
    button wid label active icon badge hint =
      [Kit KitStatusButton wid label (if active then 1 else 0) icon (fromIntegral (max 0 badge)), tip hint]
    metric unit value = maybe [] (text 3 . (<> ("\t" <> unit))) value
    frameValue = T.pack . (\v -> showFFloat (Just 1) v "")
    simValue = positive (statusSimFps snapshot)
    -- Preserve frame milliseconds in the FPS tooltip while matching the
    -- comp's four visible statistics; retain ms itself when FPS is unavailable.
    frameStats = case positive (statusFps snapshot) of
      Nothing -> metric "ms" (frameValue <$> positive (statusFrameMs snapshot))
      Just fps -> metric "fps" (Just (shown (round fps :: Integer)))
        ++ maybe [] (\ms -> [tip (frameValue ms <> " ms per frame")]) (positive (statusFrameMs snapshot))
    distance = case positive (statusDrawDistance snapshot) of
      Nothing -> []
      Just meters -> keep 3 $ text 0 "DD"
        ++ (if meters > 16 then button 7013 "" False 7 0 "Decrease draw distance by16m" else [])
        ++ metric "m" (Just (shown (round meters :: Integer)))
        ++ (if meters < 256 then button 7014 "" False 8 0 "Increase draw distance by16m" else [])
    -- G1 (owner 12-13, "I can't find a way to bookmark a location"): the save-a-landmark action is a
    -- BOOKMARK ICON only (icon 10, no text: his design keeps the bar uncrowded) right after the
    -- location name, with a hover tooltip. Same action id 7015 as the old "LM+" text button it replaces.
    landmarkHere = button 7015 "" False 10 0 "Add landmark here"
    locationActions = if locationKnown then
      button 7016 "SLURL" False 0 0 "Put the current region SLURL in chat"
      ++ button 7010 "Home" False 1 0 "Teleport home"
      else []
    groups =
      [ text 1 "OpenGirl"
      , (if locationKnown then text 2 shortName ++ [tip locationTip] ++ landmarkHere else [])
        ++ maybe [] (text 6) (statusCoordinates (statusPosition snapshot))
        ++ maybe [] (text 5) (statusMaturityTag (statusMaturity snapshot))
      , keep 14 $ maybe [] (text 4 . ("L$\t" <>) . shown) (statusBalance snapshot)
        ++ text 0 (statusSLT (statusNow snapshot))
        ++ maybe [] (text 7) (statusStarted snapshot >>= statusSessionLabel (statusNow snapshot))
      , frameStats
        ++ metric "sim" (shown . (round :: Float -> Integer) <$> simValue)
        ++ metric "obj" (shown <$> counted (statusObjects snapshot))
        ++ metric "nearby" (shown <$> counted (statusNearby snapshot))
        ++ distance
      , (if statusGetUp snapshot == Just True
           then button 7019 "Get up" False 0 0 "Stand up and stop all animations" else [])
        ++ button 7017 "HUDs" (not (statusHudsHidden snapshot)) 0 0 "Show / hide HUD attachments (F9)"
        ++ button 7018 "Text" (not (statusTextHidden snapshot)) 0 0 "Show / hide floating object text (F8)"
        ++ locationActions
        ++ maybe [] (\muted -> button 7012 "" False (if muted then 3 else 2) 0
            (if muted then "Parcel music muted; click to unmute; right-click for SOUND" else "Mute parcel music; right-click for SOUND")) (statusMusicMuted snapshot)
        ++ button 7023 "IM" False 4 (statusUnread snapshot) "Show / hide instant messages"
        ++ button statusNotificationsAction "" False 6 (statusPending snapshot)
            (shown (max 0 (statusPending snapshot)) <> " pending; " <> shown (max 0 (statusHistory snapshot)) <> " in notification history")
        ++ button statusGameMenuAction "" False 5 0 "Show / hide game menu"
      ]

{-# INLINE statusCommands #-}
{-# INLINE statusSLT #-}
{-# INLINE sltLocalTime #-}
{-# INLINE statusCoordinates #-}
{-# INLINE statusMaturityTag #-}
