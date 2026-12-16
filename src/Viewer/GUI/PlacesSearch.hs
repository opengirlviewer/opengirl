{-# LANGUAGE OverloadedStrings #-}
-- | Places Search panel — search for parcels/locations by name.
-- Uses DirFindQuery (Low 31) with DFQ_DWELL_SORT flag -> DirPlacesReply (Low 33).
module Viewer.GUI.PlacesSearch
  ( PlacesSearchState(..)
  , PlacesSearchResult(..)
  , PlaceDetail(..)
  , newPlacesSearchState
  , renderPlacesSearch
  ) where

import Data.IORef
import Data.Word
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Sequence as Seq
import Data.Sequence (Seq)

import Viewer.UITypes
import Viewer.GUI.FilterBox (filterBoxCmd)
import Viewer.GUI.PanelSpec (panelWindowCommand)

-- | A single result from DirPlacesReply.
data PlacesSearchResult = PlacesSearchResult
  { plsrParcelID :: !Text        -- ^ Parcel UUID string
  , plsrName     :: !Text        -- ^ Parcel/place name
  , plsrDwell    :: !Float       -- ^ Traffic score (dwell)
  , plsrForSale  :: !Bool        -- ^ Land is for sale
  , plsrAuction  :: !Bool        -- ^ Land is at auction
  } deriving (Show)

-- | Full parcel details from ParcelInfoReply.
data PlaceDetail = PlaceDetail
  { pdParcelID   :: !Text        -- ^ Parcel UUID string
  , pdName       :: !Text        -- ^ Parcel name
  , pdDesc       :: !Text        -- ^ Parcel description
  , pdSimName    :: !Text        -- ^ Region name
  , pdSnapshotID :: !Text        -- ^ Snapshot texture UUID string
  , pdGlobalX    :: !Double      -- ^ Global X coordinate
  , pdGlobalY    :: !Double      -- ^ Global Y coordinate
  , pdGlobalZ    :: !Double      -- ^ Global Z coordinate
  , pdTraffic    :: !Float       -- ^ Traffic (dwell)
  , pdArea       :: !Int         -- ^ Parcel area in sq meters
  , pdSalePrice  :: !Int         -- ^ Sale price (0 = not for sale)
  , pdOwnerID    :: !Text        -- ^ Owner UUID string
  , pdFlags      :: !Word32      -- ^ Parcel flags
  } deriving (Show)

-- | Mutable state for the places search panel.
data PlacesSearchState = PlacesSearchState
  { plssSearchText  :: !(IORef Text)
  , plssResults     :: !(IORef (Seq PlacesSearchResult))
  , plssSearching   :: !(IORef Bool)
  , plssPageOffset  :: !(IORef Int)
  , plssSelectedIdx :: !(IORef (Maybe Int))  -- ^ Index of selected result
  , plssPlaceDetail :: !(IORef (Maybe PlaceDetail))  -- ^ Full parcel detail from ParcelInfoReply
  , plssAutoTeleport :: !(IORef Bool)  -- ^ Auto-teleport when detail arrives
  }

newPlacesSearchState :: IO PlacesSearchState
newPlacesSearchState = do
  search <- newIORef ""
  results <- newIORef Seq.empty
  searching <- newIORef False
  page <- newIORef 0
  selected <- newIORef Nothing
  detail <- newIORef Nothing
  autoTp <- newIORef False
  return PlacesSearchState
    { plssSearchText  = search
    , plssResults     = results
    , plssSearching   = searching
    , plssPageOffset  = page
    , plssSelectedIdx = selected
    , plssPlaceDetail = detail
    , plssAutoTeleport = autoTp
    }

-- | Render the places search panel.
-- Button IDs: 16700 search, 16702 next page, 16703 prev page,
--             16750 search text input,
--             16800-16899 result clicks,
--             16900 teleport, 16901 show on map, 16902 copy UUID.
renderPlacesSearch :: PlacesSearchState -> IO [UICmd]
renderPlacesSearch pls = do
  results <- readIORef (plssResults pls)
  isSearching <- readIORef (plssSearching pls)
  selectedIdx <- readIORef (plssSelectedIdx pls)
  pageOff <- readIORef (plssPageOffset pls)
  let resultList = foldr (:) [] results
      resultCount = length resultList
      -- Search button + status
      searchBtn = [ Button 16700 "Search"
                  , SameLine
                  , if isSearching
                    then ColorText " Searching..." 0.5 0.8 1.0
                    else ColorText (" " <> T.pack (show resultCount) <> " results") 0.5 0.5 0.5
                  ]
      -- Results table
      resultCmds = concatMap (\(idx, psr) ->
        let btnId = 16800 + fromIntegral idx :: Word32
            isSelected = selectedIdx == Just idx
            displayName = plsrName psr
            dwellStr = T.pack (show (round (plsrDwell psr) :: Int))
            saleTag = if plsrForSale psr
                      then ColorText " [SALE]" 0.2 0.9 0.2
                      else if plsrAuction psr
                           then ColorText " [AUC]" 0.9 0.7 0.2
                           else ColorText "" 0.5 0.5 0.5
        in [ TableNextCol
           , if isSelected
             then ColorText displayName 0.5 0.9 1.0
             else Button btnId (displayName <> "##pl" <> T.pack (show idx))
           ] ++ [saleTag]
           ++ [ TableNextCol
              , ColorText dwellStr 0.6 0.6 0.4
              ]
        ) (zip [0::Int ..] resultList)
      -- Actions for selected place
      actionCmds = case selectedIdx of
        Nothing -> []
        Just idx | idx < resultCount ->
          let psr = resultList !! idx
              name = plsrName psr
          in [ Separator
             , ColorText ("Selected: " <> name) 0.8 0.8 0.2
             , Button 16900 "Teleport"
             , SameLine
             , Button 16901 "Show on Map"
             ]
        _ -> []
      -- Pagination
      pageBtns = if resultCount >= 100
                 then [ Separator
                      , Button 16702 "Next Page"
                      , SameLine
                      , ColorText (" Page " <> T.pack (show (pageOff `div` 100 + 1))) 0.5 0.5 0.5
                      ]
                 else []
      prevBtn = if pageOff > 0
                then [Button 16703 "Prev Page", SameLine]
                else []
  return $ [ SetWindowPos 250 100
           , SetWindowSize 460 400
           , panelWindowCommand "PlacesSearch"
           , filterBoxCmd 16750   -- [INVSEARCH] F1: keeps its text; Enter still searches
           , SameLine
           ] ++ searchBtn ++
           [ Separator
           , BeginChild "##places_results" 0 0 False
           , TableBegin 0 "##places_tbl" 2
           , TableNextCol, ColorText "Name" 0.6 0.6 0.6
           , TableNextCol, ColorText "Traffic" 0.6 0.6 0.6
           ] ++ resultCmds ++
           [ TableEnd
           ] ++ actionCmds ++ prevBtn ++ pageBtns ++
           [ EndChild
           , EndWindow
           ]
