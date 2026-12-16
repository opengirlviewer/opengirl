{-# LANGUAGE OverloadedStrings #-}
-- | Event Search panel — browse and search in-world events.
-- Uses DirFindQuery (Low 31) → DirEventsReply (Low 37) for search results,
-- and EventInfoRequest (Low 179) → EventInfoReply (Low 180) for event details.
module Viewer.GUI.EventSearch
  ( EventSearchState(..)
  , EventSearchResult(..)
  , EventDetail(..)
  , newEventSearchState
  , renderEventSearch
  , renderEventDetail
  , eventCategoryName
  , eventCategories
  ) where

import Data.IORef
import Data.Word
import Data.Bits ((.&.))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Sequence as Seq
import Data.Sequence (Seq)

import Viewer.UITypes
import Viewer.GUI.FilterBox (filterBoxCmd)
import Viewer.GUI.PanelSpec (panelWindowCommand, panelWindowWithTitle)

-- | Categories for event search (matches SL protocol values).
eventCategories :: [(Word32, Text)]
eventCategories =
  [ (0,  "Any")
  , (18, "Discussion")
  , (19, "Sports")
  , (20, "Live Music")
  , (22, "Commercial")
  , (23, "Nightlife")
  , (24, "Games/Contests")
  , (25, "Pageants")
  , (26, "Education")
  , (27, "Arts & Culture")
  , (28, "Charity")
  , (29, "Miscellaneous")
  , (30, "Live DJ")
  ]

eventCategoryName :: Word32 -> Text
eventCategoryName cat = case lookup cat eventCategories of
  Just n  -> n
  Nothing -> "Unknown"

-- | A single result from DirEventsReply.
data EventSearchResult = EventSearchResult
  { esrEventID    :: !Word32      -- ^ Unique event ID
  , esrName       :: !Text        -- ^ Event title
  , esrDate       :: !Text        -- ^ Date string from server
  , esrUnixTime   :: !Word32      -- ^ Unix timestamp
  , esrEventFlags :: !Word32      -- ^ Maturity flags (0=PG, 1=Mature, 2=Adult)
  , esrOwnerID    :: !Text        -- ^ Organizer UUID string
  } deriving (Show)

-- | Full event details from EventInfoReply.
data EventDetail = EventDetail
  { edEventID    :: !Word32
  , edCreator    :: !Text         -- ^ Creator name
  , edName       :: !Text         -- ^ Event title
  , edCategory   :: !Text         -- ^ Category name
  , edDesc       :: !Text         -- ^ Full description
  , edDate       :: !Text         -- ^ Date string
  , edDateUTC    :: !Word32       -- ^ Unix timestamp
  , edDuration   :: !Word32       -- ^ Duration in seconds
  , edCover      :: !Word32       -- ^ Cover charge L$ (0=free)
  , edAmount     :: !Word32       -- ^ Amount
  , edSimName    :: !Text         -- ^ Region name
  , edGlobalX    :: !Double       -- ^ Global X coordinate
  , edGlobalY    :: !Double       -- ^ Global Y coordinate
  , edGlobalZ    :: !Double       -- ^ Global Z coordinate
  , edEventFlags :: !Word32       -- ^ Maturity flags
  } deriving (Show)

-- | Mutable state for the event search panel.
data EventSearchState = EventSearchState
  { essSearchText    :: !(IORef Text)
  , essCategory      :: !(IORef Word32)            -- ^ Selected category ID (0=Any)
  , essResults       :: !(IORef (Seq EventSearchResult))
  , essSelectedEvent :: !(IORef (Maybe Word32))     -- ^ EventID of selected event
  , essEventDetail   :: !(IORef (Maybe EventDetail))  -- ^ Full details of selected event
  , essSearching     :: !(IORef Bool)               -- ^ True while waiting for results
  , essPageOffset    :: !(IORef Int)                -- ^ Pagination offset
  , essAutoTeleport  :: !(IORef Bool)               -- ^ Auto-teleport when detail arrives
  }

newEventSearchState :: IO EventSearchState
newEventSearchState = do
  search <- newIORef ""
  cat <- newIORef 0
  results <- newIORef Seq.empty
  selected <- newIORef Nothing
  detail <- newIORef Nothing
  searching <- newIORef False
  page <- newIORef 0
  autoTp <- newIORef False
  return EventSearchState
    { essSearchText    = search
    , essCategory      = cat
    , essResults       = results
    , essSelectedEvent = selected
    , essEventDetail   = detail
    , essSearching     = searching
    , essPageOffset    = page
    , essAutoTeleport  = autoTp
    }

-- | Maturity rating badge from event flags.
maturityBadge :: Word32 -> [UICmd]
maturityBadge flags
  | flags .&. 2 /= 0 = [ColorText " [A]" 1.0 0.3 0.3]   -- Adult
  | flags .&. 1 /= 0 = [ColorText " [M]" 1.0 0.8 0.2]   -- Mature
  | otherwise         = [ColorText " [G]" 0.3 1.0 0.3]   -- General/PG

-- | Render the event search panel.
renderEventSearch :: EventSearchState -> IO [UICmd]
renderEventSearch ess = do
  results <- readIORef (essResults ess)
  isSearching <- readIORef (essSearching ess)
  selectedId <- readIORef (essSelectedEvent ess)
  catId <- readIORef (essCategory ess)
  pageOff <- readIORef (essPageOffset ess)
  let resultList = foldr (:) [] results
      resultCount = length resultList
      -- Category selector buttons
      catBtns = concatMap (\(idx, (cid, cname)) ->
        let btnId = 15000 + fromIntegral idx :: Word32
            label = if catId == cid then "[" <> cname <> "]" else cname
        in [Button btnId label, SameLine]
        ) (zip [0::Int ..] (take 7 eventCategories))  -- first 7 fit on one line
      catBtns2 = concatMap (\(idx, (cid, cname)) ->
        let btnId = 15000 + fromIntegral idx :: Word32
            label = if catId == cid then "[" <> cname <> "]" else cname
        in [Button btnId label, SameLine]
        ) (zip [7::Int ..] (drop 7 eventCategories))
      -- Search button
      searchBtn = [ Button 15100 "Search"
                  , SameLine
                  , if isSearching
                    then ColorText " Searching..." 0.5 0.8 1.0
                    else ColorText (" " <> T.pack (show resultCount) <> " results") 0.5 0.5 0.5
                  ]
      -- Results list
      resultCmds = concatMap (\(idx, esr) ->
        let btnId = 15200 + fromIntegral idx :: Word32
            isSelected = selectedId == Just (esrEventID esr)
            name = esrName esr
            date = esrDate esr
            flags = esrEventFlags esr
        in [ TableNextCol
           , if isSelected
             then ColorText name 0.5 0.9 1.0
             else Button btnId (name <> "##ev" <> T.pack (show idx))
           ] ++ maturityBadge flags ++
           [ TableNextCol, ColorText date 0.6 0.6 0.6
           ]
        ) (zip [0::Int ..] resultList)
      -- Pagination
      pageBtns = if resultCount >= 100
                 then [ Separator
                      , Button 15102 "Next Page"
                      , SameLine
                      , ColorText (" Page " <> T.pack (show (pageOff `div` 100 + 1))) 0.5 0.5 0.5
                      ]
                 else []
      prevBtn = if pageOff > 0
                then [Button 15103 "Prev Page", SameLine]
                else []
  return $ [ SetWindowPos 200 80
           , SetWindowSize 500 420
           , panelWindowCommand "EventSearch"
           , filterBoxCmd 15050   -- [INVSEARCH] F1: keeps its text; Enter still searches
           , SameLine
           ] ++ searchBtn ++
           catBtns ++ [Separator] ++ catBtns2 ++
           [ Separator
           , BeginChild "##event_results" 0 0 False
           , TableBegin 0 "##events_tbl" 2
           , TableNextCol, ColorText "Event" 0.6 0.6 0.6
           , TableNextCol, ColorText "Date" 0.6 0.6 0.6
           ] ++ resultCmds ++
           [ TableEnd
           ] ++ prevBtn ++ pageBtns ++
           [ EndChild
           , EndWindow
           ]

-- | Render the event detail popup (shown when an event is selected).
renderEventDetail :: EventSearchState -> IO [UICmd]
renderEventDetail ess = do
  maybeDetail <- readIORef (essEventDetail ess)
  case maybeDetail of
    Nothing -> return []
    Just ed -> do
      let regionCoords = globalToRegion (edGlobalX ed) (edGlobalY ed) (edGlobalZ ed)
          (regionX, regionY, localZ) = regionCoords
          locStr = edSimName ed <> " (" <> T.pack (show (round regionX :: Int))
                <> ", " <> T.pack (show (round regionY :: Int))
                <> ", " <> T.pack (show (round localZ :: Int)) <> ")"
          durationStr = if edDuration ed >= 3600
                        then T.pack (show (edDuration ed `div` 3600)) <> "h "
                          <> T.pack (show ((edDuration ed `mod` 3600) `div` 60)) <> "m"
                        else T.pack (show (edDuration ed `div` 60)) <> " min"
          coverStr = if edCover ed > 0
                     then "L$" <> T.pack (show (edCover ed))
                     else "Free"
          -- Placeholder for future image display
          imagePlaceholder =
            [ DrawRectFilled 0 0 200 150 0.15 0.15 0.2
            , ColorText "(no preview)" 0.4 0.4 0.5
            ]
      return $ [ SetWindowPos 350 120
               , SetWindowSize 400 450
               , panelWindowWithTitle "EventDetail"
                   ("Event: " <> edName ed <> "##event_detail")
               , ColorText (edName ed) 0.9 0.8 0.3
               ] ++ maturityBadge (edEventFlags ed) ++
               [ Separator
               -- Image placeholder area
               ] ++ imagePlaceholder ++
               [ Separator
               -- Info table
               , TableBegin 0 "##evdetail_tbl" 2
               , TableNextCol, ColorText "By" 0.6 0.6 0.6
               , TableNextCol, UIText (edCreator ed)
               , TableNextCol, ColorText "Category" 0.6 0.6 0.6
               , TableNextCol, UIText (edCategory ed)
               , TableNextCol, ColorText "Date" 0.6 0.6 0.6
               , TableNextCol, UIText (edDate ed)
               , TableNextCol, ColorText "Duration" 0.6 0.6 0.6
               , TableNextCol, UIText durationStr
               , TableNextCol, ColorText "Cover" 0.6 0.6 0.6
               , TableNextCol, UIText coverStr
               , TableNextCol, ColorText "Location" 0.6 0.6 0.6
               , TableNextCol, ColorText locStr 0.4 0.8 1.0
               , TableEnd
               , Separator
               -- Description
               , ColorText "Description" 0.6 0.6 0.6
               , BeginChild "##evdesc" 0 120 True
               ] ++ uiTextFull (edDesc ed)  -- an event desc can be long; one UIText keeps 127 bytes
               ++ [ EndChild
               , Separator
               -- Action buttons
               , Button 15300 "Teleport"
               , Tooltip ("Teleport to " <> edSimName ed)
               , SameLine
               , Button 15301 "Close"
               , EndWindow
               ]

-- | Convert global coordinates to region-local coordinates.
-- SL grid: each region is 256x256m. Global coords encode grid position.
globalToRegion :: Double -> Double -> Double -> (Double, Double, Double)
globalToRegion gx gy gz =
  let regionX = gx - fromIntegral (floor (gx / 256) * 256 :: Int)
      regionY = gy - fromIntegral (floor (gy / 256) * 256 :: Int)
  in (regionX, regionY, gz)
