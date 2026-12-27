{-# LANGUAGE OverloadedStrings #-}
-- | Unified search panel — tabbed People/Groups/Places/Events search with
-- left-side results list and right-side detail pane, matching Firestorm's
-- "Firestorm Search" window layout.
module Viewer.GUI.UnifiedSearch
  ( renderUnifiedSearch
  , searchSplitterId, searchDetailDrag, searchListReserve
  ) where

import Viewer.GUI.PeopleSearch (syncPeopleLegacy)
import Data.IORef
import Data.Word (Word32)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import qualified Data.Sequence as Seq
import Data.Foldable (toList)
import Data.Bits ((.&.))

import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.GUI.PanelState

-- Button/widget IDs (23000-23999 range — 22xxx is taken by Quick Find)
idSearchInput, idSearchBtn :: Word32
idSearchInput   = 23000
idSearchBtn     = 23001

idFilterG, idFilterM, idFilterA :: Word32
idFilterG       = 23010
idFilterM       = 23011
idFilterA       = 23012

idTabBar :: Word32
idTabBar        = 23050

idResultBase :: Word32
idResultBase    = 23100   -- 23100-23199

idNextPage, idPrevPage :: Word32
idNextPage      = 23200
idPrevPage      = 23201

-- Detail pane action buttons
idAction1, idAction2, idAction3, idAction4, idAction5 :: Word32
idAction1       = 23300  -- View Profile / View Info
idAction2       = 23301  -- IM / Join Group
idAction3       = 23302  -- Add Friend / Teleport
idAction4       = 23303  -- Show on Map
idAction5       = 23304  -- Copy UUID

-- | G4 (owner 12-13, "the search panel ... needs a horizontal resizable slider so the left side can be
-- made larger to show longer names"): a vertical bar between the results list and the detail pane.
-- The state is the DETAIL pane's reserve (gsSearchDetailW, px); the list fills the rest of the window
-- (a negative child width), so the bar can never be dragged past the window edge and stays reachable.
-- Drag right (delta > 0) = a smaller detail reserve = a wider list. PIN class: PIN_RENDER (view + its
-- render-thread event handler; pure clamp).
searchSplitterId :: Word32
searchSplitterId = 16270

searchDetailMin, searchDetailMax :: Float
searchDetailMin = 160
searchDetailMax = 1200

{-# INLINE searchSplitterId #-}
{-# INLINE searchDetailDrag #-}
-- | New detail reserve after a drag of @delta@ px (MouseDelta.x), clamped.
searchDetailDrag :: Float -> Float -> Float
searchDetailDrag delta detailW
  | isNaN delta || isInfinite delta = clampD detailW
  | otherwise = clampD (detailW - delta)
  where clampD = max searchDetailMin . min searchDetailMax

{-# INLINE searchListReserve #-}
-- | The results list's child width: all but the detail reserve, the 6 px bar and two item gaps.
searchListReserve :: Float -> Float
searchListReserve detailW = negate (searchDetailDrag 0 detailW + 6 + 16)

{-# INLINE renderUnifiedSearch #-}
-- | Render the unified search panel.
renderUnifiedSearch :: GUIState -> IO [UICmd]
renderUnifiedSearch gs = do
  let uss = gsUnifiedSearch gs
  activeTab <- readIORef (ussActiveTab uss)
  bringForward <- atomicModifyIORef' (ussSelectTab uss) (\wanted -> (Nothing, wanted))
  filterG <- readIORef (ussFilterG uss)
  filterM <- readIORef (ussFilterM uss)
  filterA <- readIORef (ussFilterA uss)

  -- Read the search text for the active tab
  searchText <- readActiveSearchText gs activeTab

  -- Read results + selection for active tab
  (resultCount, resultCmds, pageOff, searching) <- readActiveResults gs activeTab
  detailCmds <- renderDetailPane gs activeTab
  detailW <- readIORef (gsSearchDetailW gs)

  let selected tab = bringForward == Just tab
      windowW = 700 :: Float
      windowH = 500 :: Float

  return $
    [ SetWindowSize windowW windowH
    , panelWindowCommand "Search"
    -- Tab bar
    , TabBarBegin idTabBar "##search_tabs"
    , TabItem (idTabBar + 1) "People"  (selected SearchPeople), TabItemEnd
    , TabItem (idTabBar + 2) "Groups"  (selected SearchGroups), TabItemEnd
    , TabItem (idTabBar + 3) "Places"  (selected SearchPlaces), TabItemEnd
    , TabItem (idTabBar + 4) "Events"  (selected SearchEvents), TabItemEnd
    , TabBarEnd
    -- Search bar row
    , InputTextPersist idSearchInput searchText 0
    , SameLine
    , Button idSearchBtn "Search"
    , SameLine
    , Checkbox idFilterG "G" filterG
    , SameLine
    , Checkbox idFilterM "M" filterM
    , SameLine
    , Checkbox idFilterA "A" filterA
    , Separator
    -- Left pane: results. G4 (owner 12-13): it fills all but the detail reserve the user drags
    -- (VSplitter 16270 between the panes; drag right = a wider list for long names).
    , BeginChild "##search_results" (searchListReserve detailW) 0 False
    ] ++ (if searching
          then [ColorText "Searching..." 0.7 0.7 0.3]
          else if resultCount == 0
               then [ColorText "No results" 0.5 0.5 0.5]
               else resultCmds)
    ++ renderPagination pageOff resultCount
    ++ [ EndChild
    , SameLine
    , VSplitter searchSplitterId 0 6
    , Tooltip "Drag to resize the list"
    -- Right pane: detail
    , SameLine
    , BeginChild "##search_detail" 0 0 False
    ] ++ detailCmds
    ++ [ EndChild
    , EndWindow
    ]

-- | Read the search text for whichever tab is active.
readActiveSearchText :: GUIState -> SearchTab -> IO Text
readActiveSearchText gs SearchPeople = readIORef (pssSearchText (gsPeopleSearch gs))
readActiveSearchText gs SearchGroups = readIORef (gssSearchText (gsGroupSearchSt gs))
readActiveSearchText gs SearchPlaces = readIORef (plssSearchText (gsPlacesSearch gs))
readActiveSearchText gs SearchEvents = readIORef (essSearchText (gsEventSearch gs))

-- | Read results for active tab; returns (count, [UICmd], pageOffset, searching).
readActiveResults :: GUIState -> SearchTab -> IO (Int, [UICmd], Int, Bool)
readActiveResults gs SearchPeople = do
  let pss = gsPeopleSearch gs
  syncPeopleLegacy pss
  results <- toList <$> readIORef (pssResults pss)
  sel     <- readIORef (pssSelectedIdx pss)
  page    <- readIORef (pssPageOffset pss)
  busy    <- readIORef (pssSearching pss)
  let cmds = renderPeopleResults results sel
  return (length results, cmds, page, busy)
readActiveResults gs SearchGroups = do
  let gss = gsGroupSearchSt gs
  results <- toList <$> readIORef (gssResults gss)
  sel     <- readIORef (gssSelectedIdx gss)
  page    <- readIORef (gssPageOffset gss)
  busy    <- readIORef (gssSearching gss)
  let cmds = renderGroupResults results sel
  return (length results, cmds, page, busy)
readActiveResults gs SearchPlaces = do
  let pls = gsPlacesSearch gs
  results <- toList <$> readIORef (plssResults pls)
  sel     <- readIORef (plssSelectedIdx pls)
  page    <- readIORef (plssPageOffset pls)
  busy    <- readIORef (plssSearching pls)
  let cmds = renderPlacesResults results sel
  return (length results, cmds, page, busy)
readActiveResults gs SearchEvents = do
  let ess = gsEventSearch gs
  results <- toList <$> readIORef (essResults ess)
  selEvt  <- readIORef (essSelectedEvent ess)
  page    <- readIORef (essPageOffset ess)
  busy    <- readIORef (essSearching ess)
  let cmds = renderEventResults results selEvt
  return (length results, cmds, page, busy)

-- | Build a button label that fits in 127 bytes after UTF-8 encoding.
-- The ##id suffix is always preserved; the display text gets trimmed.
btnLabel :: Text -> Text -> Text
btnLabel display idSuffix =
  let idPart = "##" <> idSuffix
      idBytes = BS.length (TE.encodeUtf8 idPart)
      maxBytes = 126 - idBytes  -- leave 1 byte for null
      -- Trim display text to fit byte budget
      trimDisplay t
        | BS.length (TE.encodeUtf8 t) <= maxBytes = t
        | T.null t = t
        | otherwise = trimDisplay (T.init t)
  in trimDisplay display <> idPart

-- | Format dwell/traffic as a clean string, handling NaN/overflow.
showTraffic :: Float -> Text
showTraffic d
  | isNaN d || isInfinite d || d < 0 = "0"
  | d > 1e9 = T.pack (show (round (d / 1e6) :: Int)) <> "M"
  | otherwise = T.pack (show (round d :: Int))

-- People results list
renderPeopleResults :: [PeopleSearchResult] -> Maybe Int -> [UICmd]
renderPeopleResults results sel =
  concatMap (\(idx, psr) ->
    let name = psrFirstName psr <> " " <> psrLastName psr
        btnId = idResultBase + fromIntegral idx
        isSel = sel == Just idx
        onTag = if psrOnline psr then " [ON]" else ""
        display = name <> onTag
    in if isSel
       then [ColorButton btnId ("> " <> display <> "##sp" <> T.pack (show idx)) 0.15 0.55 0.15]
       else [Button btnId (btnLabel display ("p" <> T.pack (show idx)))]
  ) (zip [0::Int ..] results)

-- Group results list
renderGroupResults :: [GroupSearchResult] -> Maybe Int -> [UICmd]
renderGroupResults results sel =
  concatMap (\(idx, gsr) ->
    let name = gsrName gsr
        btnId = idResultBase + fromIntegral idx
        isSel = sel == Just idx
        memTxt = " (" <> T.pack (show (gsrMembers gsr)) <> ")"
        display = name <> memTxt
    in if isSel
       then [ColorButton btnId ("> " <> display <> "##sg" <> T.pack (show idx)) 0.15 0.55 0.15]
       else [Button btnId (btnLabel display ("g" <> T.pack (show idx)))]
  ) (zip [0::Int ..] results)

-- Places results list
renderPlacesResults :: [PlacesSearchResult] -> Maybe Int -> [UICmd]
renderPlacesResults results sel =
  concatMap (\(idx, psr) ->
    let name = plsrName psr
        btnId = idResultBase + fromIntegral idx
        isSel = sel == Just idx
        saleTag = if plsrForSale psr then " [SALE]"
                  else if plsrAuction psr then " [AUC]"
                  else ""
        display = name <> saleTag
    in if isSel
       then [ColorButton btnId ("> " <> display <> "##sl" <> T.pack (show idx)) 0.15 0.55 0.15]
       else [Button btnId (btnLabel display ("l" <> T.pack (show idx)))]
  ) (zip [0::Int ..] results)

-- Event results list
renderEventResults :: [EventSearchResult] -> Maybe Word32 -> [UICmd]
renderEventResults results selEvt =
  concatMap (\(idx, esr) ->
    let name = esrName esr <> maturityStr (esrEventFlags esr)
        btnId = idResultBase + fromIntegral idx
        isSel = selEvt == Just (esrEventID esr)
        display = name
    in if isSel
       then [ColorButton btnId ("> " <> display <> "##se" <> T.pack (show idx)) 0.15 0.55 0.15]
       else [Button btnId (btnLabel display ("e" <> T.pack (show idx)))]
  ) (zip [0::Int ..] results)

maturityStr :: Word32 -> Text
maturityStr flags
  | flags .&. 2 /= 0 = " [A]"
  | flags .&. 1 /= 0 = " [M]"
  | otherwise         = " [G]"

-- Pagination buttons
renderPagination :: Int -> Int -> [UICmd]
renderPagination pageOff resultCount =
  let prevBtn = if pageOff > 0
                then [Separator, Button idPrevPage "< Back", SameLine]
                else [Separator]
      nextBtn = if resultCount >= 100
                then [Button idNextPage "Next >", SameLine
                     , ColorText (" Page " <> T.pack (show (pageOff `div` 100 + 1))) 0.5 0.5 0.5]
                else if pageOff > 0
                     then [ColorText (" Page " <> T.pack (show (pageOff `div` 100 + 1))) 0.5 0.5 0.5]
                     else []
  in prevBtn ++ nextBtn

-- | Render detail pane for the currently selected result.
renderDetailPane :: GUIState -> SearchTab -> IO [UICmd]
renderDetailPane gs SearchPeople = do
  let pss = gsPeopleSearch gs
  sel <- readIORef (pssSelectedIdx pss)
  results <- toList <$> readIORef (pssResults pss)
  case sel of
    Just idx | idx < length results -> do
      let psr = results !! idx
          name = psrFirstName psr <> " " <> psrLastName psr
          onTxt = if psrOnline psr then "Online" else "Offline"
          onClr = if psrOnline psr then (0.2, 0.9, 0.2) else (0.5, 0.5, 0.5)
          (r,g,b) = onClr
      -- Check if we have a loaded profile for this avatar
      mProf <- readIORef (gsProfile gs)
      let profCmds = case mProf of
            Just ap | apAvatarId ap == T.unpack (psrAgentID psr) ->
              let aboutTxt = T.pack (apAboutText ap)
                  bornTxt  = T.pack (apBornOn ap)
              in [ ColorText "Born:" 0.6 0.6 0.6, SameLine, UIText bornTxt ]
              ++ (if T.null aboutTxt then []
                  else [ Separator
                       , ColorText "About" 0.6 0.6 0.6
                       , BeginChild "##us_about" 0 100 True
                       , UIText aboutTxt
                       , EndChild
                       ])
            _ -> [ColorText "Loading profile..." 0.5 0.5 0.5]
      return $
        [ ColorText name 0.9 0.8 0.3
        , Separator
        , ColorText "Status:" 0.6 0.6 0.6, SameLine, ColorText onTxt r g b
        ] ++ profCmds ++
        [ UIText ""
        , Separator
        , Button idAction1 "View Profile"
        , SameLine
        , Button idAction2 "IM"
        , SameLine
        , Button idAction3 "Add Friend"
        ]
    _ -> return [ColorText "Select a person to view details" 0.5 0.5 0.5]

renderDetailPane gs SearchGroups = do
  let gss = gsGroupSearchSt gs
  sel <- readIORef (gssSelectedIdx gss)
  results <- toList <$> readIORef (gssResults gss)
  case sel of
    Just idx | idx < length results -> do
      let gsr = results !! idx
      -- Check for loaded group profile data
      mGpd <- readIORef (gsGroupProfile gs)
      let profileCmds = case mGpd of
            Just gpd | gpdGroupId gpd == T.unpack (gsrGroupID gsr) ->
              let charter = gpdCharter gpd
                  enrollTxt = if gpdOpenEnroll gpd then "Open" else "Closed"
                  feeTxt = if gpdMemberFee gpd > 0
                           then "L$" <> T.pack (show (gpdMemberFee gpd))
                           else "Free"
              in [ ColorText "Members:" 0.6 0.6 0.6, SameLine
                 , UIText (T.pack (show (gpdMemberCount gpd)))
                 , ColorText "Roles:" 0.6 0.6 0.6, SameLine
                 , UIText (T.pack (show (gpdRoleCount gpd)))
                 , ColorText "Enrollment:" 0.6 0.6 0.6, SameLine, UIText enrollTxt
                 , ColorText "Fee:" 0.6 0.6 0.6, SameLine, UIText feeTxt
                 , ColorText "Listed:" 0.6 0.6 0.6, SameLine
                 , UIText (if gpdShowInList gpd then "Yes" else "No")
                 ] ++ (if T.null charter then []
                       else [ Separator
                            , ColorText "Charter" 0.6 0.6 0.6
                            , BeginChild "##us_charter" 0 100 True
                            , UIText charter
                            , EndChild
                            ])
            _ -> [ ColorText "Members:" 0.6 0.6 0.6, SameLine
                 , UIText (T.pack (show (gsrMembers gsr)))
                 , ColorText "Loading group profile..." 0.5 0.5 0.5
                 ]
      return $
        [ ColorText (gsrName gsr) 0.9 0.8 0.3
        , Separator
        ] ++ profileCmds ++
        [ UIText ""
        , Separator
        , Button idAction1 "View Info"
        , SameLine
        , Button idAction2 "Join Group"
        ]
    _ -> return [ColorText "Select a group to view details" 0.5 0.5 0.5]

renderDetailPane gs SearchPlaces = do
  let pls = gsPlacesSearch gs
  sel <- readIORef (plssSelectedIdx pls)
  results <- toList <$> readIORef (plssResults pls)
  case sel of
    Just idx | idx < length results -> do
      let psr = results !! idx
      mDetail <- readIORef (plssPlaceDetail pls)
      let detailCmds = case mDetail of
            Just pd | pdParcelID pd == plsrParcelID psr ->
              let traffic = showTraffic (pdTraffic pd)
                  gx = pdGlobalX pd
                  gy = pdGlobalY pd
                  gz = pdGlobalZ pd
                  regionX = gx - fromIntegral (floor (gx / 256) * 256 :: Int)
                  regionY = gy - fromIntegral (floor (gy / 256) * 256 :: Int)
                  locTxt = pdSimName pd <> " ("
                         <> T.pack (show (round regionX :: Int)) <> ", "
                         <> T.pack (show (round regionY :: Int)) <> ", "
                         <> T.pack (show (round gz :: Int)) <> ")"
                  areaTxt = T.pack (show (pdArea pd)) <> " sq m"
                  saleInfo = if pdSalePrice pd > 0
                             then "L$" <> T.pack (show (pdSalePrice pd))
                             else if plsrForSale psr then "For Sale"
                             else if plsrAuction psr then "At Auction"
                             else "Not for sale"
                  desc = pdDesc pd
              in [ ColorText "Location:" 0.6 0.6 0.6, SameLine, UIText locTxt
                 , ColorText "Traffic:" 0.6 0.6 0.6, SameLine, UIText traffic
                 , ColorText "Area:" 0.6 0.6 0.6, SameLine, UIText areaTxt
                 , ColorText "Price:" 0.6 0.6 0.6, SameLine, UIText saleInfo
                 ] ++ (if T.null desc then []
                       else [ Separator
                            , ColorText "Description" 0.6 0.6 0.6
                            , BeginChild "##us_pdesc" 0 100 True ]
                            ++ uiTextFull desc  -- up to 255 bytes; one UIText keeps 127
                            ++ [ EndChild ])
            _ ->
              let traffic = showTraffic (plsrDwell psr)
                  saleInfo = if plsrForSale psr then "For Sale"
                             else if plsrAuction psr then "At Auction"
                             else "Not for sale"
              in [ ColorText "Traffic:" 0.6 0.6 0.6, SameLine, UIText traffic
                 , ColorText "Status:" 0.6 0.6 0.6, SameLine, UIText saleInfo
                 , ColorText "Loading parcel details..." 0.5 0.5 0.5
                 ]
      return $
        [ ColorText (plsrName psr) 0.9 0.8 0.3
        , Separator
        ] ++ detailCmds ++
        [ UIText ""
        , ColorText ("Parcel ID: " <> plsrParcelID psr) 0.4 0.4 0.4
        , Separator
        , Button idAction3 "Teleport"
        , Tooltip "Teleport to this parcel"
        , SameLine
        , Button idAction4 "Show on Map"
        ]
    _ -> return [ColorText "Select a place to view details" 0.5 0.5 0.5]

renderDetailPane gs SearchEvents = do
  let ess = gsEventSearch gs
  maybeDetail <- readIORef (essEventDetail ess)
  selEvt <- readIORef (essSelectedEvent ess)
  case maybeDetail of
    Just ed -> do
      let coverCmds = if edCover ed > 0
                      then [ColorText "Cover:" 0.6 0.6 0.6, SameLine
                           , UIText ("L$" <> T.pack (show (edCover ed)))]
                      else [ColorText "Cover:" 0.6 0.6 0.6, SameLine, UIText "Free"]
          gx = edGlobalX ed
          gy = edGlobalY ed
          gz = edGlobalZ ed
          regionX = gx - fromIntegral (floor (gx / 256) * 256 :: Int)
          regionY = gy - fromIntegral (floor (gy / 256) * 256 :: Int)
          locTxt = edSimName ed <> " ("
                 <> T.pack (show (round regionX :: Int)) <> ", "
                 <> T.pack (show (round regionY :: Int)) <> ", "
                 <> T.pack (show (round gz :: Int)) <> ")"
      return $
        [ ColorText (edName ed <> " " <> maturityStr (edEventFlags ed)) 0.9 0.8 0.3
        , Separator
        , ColorText "By:" 0.6 0.6 0.6, SameLine, UIText (edCreator ed)
        , ColorText "Category:" 0.6 0.6 0.6, SameLine, UIText (edCategory ed)
        , ColorText "Date:" 0.6 0.6 0.6, SameLine, UIText (edDate ed)
        , ColorText "Duration:" 0.6 0.6 0.6, SameLine
        , UIText (T.pack (show (edDuration ed `div` 60)) <> " min")
        , ColorText "Location:" 0.6 0.6 0.6, SameLine, UIText locTxt
        ] ++ coverCmds ++
        [ Separator
        , ColorText "Description" 0.6 0.6 0.6
        , BeginChild "##us_evdesc" 0 120 True
        ] ++ uiTextFull (edDesc ed)  -- an event desc can be long; one UIText keeps 127 bytes
        ++ [ EndChild
        , Separator
        , Button idAction3 "Teleport"
        , Tooltip ("Teleport to " <> locTxt)
        ]
    Nothing ->
      case selEvt of
        Just _  -> return [ColorText "Loading event details..." 0.7 0.7 0.3]
        Nothing -> return [ColorText "Select an event to view details" 0.5 0.5 0.5]
