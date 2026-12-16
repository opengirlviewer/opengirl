{-# LANGUAGE OverloadedStrings #-}
-- | Group Search panel — search for groups by name.
-- Uses DirFindQuery (Low 31) with DFQ_GROUPS flag -> DirGroupsReply (Low 36).
module Viewer.GUI.GroupSearch
  ( GroupSearchState(..)
  , GroupSearchResult(..)
  , newGroupSearchState
  , renderGroupSearch
  ) where

import Data.IORef
import Data.Word
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Sequence as Seq
import Data.Sequence (Seq)

import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand)

-- | A single result from DirGroupsReply.
data GroupSearchResult = GroupSearchResult
  { gsrGroupID    :: !Text        -- ^ Group UUID string
  , gsrName       :: !Text        -- ^ Group name
  , gsrMembers    :: !Int         -- ^ Member count
  , gsrSearchOrder :: !Float      -- ^ Search relevance order
  } deriving (Show)

-- | Mutable state for the group search panel.
data GroupSearchState = GroupSearchState
  { gssSearchText   :: !(IORef Text)
  , gssResults      :: !(IORef (Seq GroupSearchResult))
  , gssSearching    :: !(IORef Bool)
  , gssPageOffset   :: !(IORef Int)
  , gssSelectedIdx  :: !(IORef (Maybe Int))  -- ^ Index of selected result
  }

newGroupSearchState :: IO GroupSearchState
newGroupSearchState = do
  search <- newIORef ""
  results <- newIORef Seq.empty
  searching <- newIORef False
  page <- newIORef 0
  selected <- newIORef Nothing
  return GroupSearchState
    { gssSearchText  = search
    , gssResults     = results
    , gssSearching   = searching
    , gssPageOffset  = page
    , gssSelectedIdx = selected
    }

-- | Render the group search panel.
-- Button IDs: 21000 search, 21002 next page, 21003 prev page,
--             21061 search text input (was 21050: buffer slot 10, shared with chat input 1002),
--             21100-21199 result clicks,
--             21200-21204 action buttons (Info, Join, Copy UUID).
renderGroupSearch :: GroupSearchState -> IO [UICmd]
renderGroupSearch gss = do
  searchText <- readIORef (gssSearchText gss)
  results <- readIORef (gssResults gss)
  isSearching <- readIORef (gssSearching gss)
  selectedIdx <- readIORef (gssSelectedIdx gss)
  pageOff <- readIORef (gssPageOffset gss)
  let resultList = foldr (:) [] results
      resultCount = length resultList
      -- The status goes on its own line (SameLine'd after the full-width field it wrapped a few characters per
      -- line, as in People Search).
      searchBtn = [ Button 21000 "Search" ]
      statusLine = [ if isSearching
                     then ColorText "Searching..." 0.5 0.8 1.0
                     else ColorText (T.pack (show resultCount) <> " results") 0.5 0.5 0.5
                   ]
      resultCmds = concatMap (\(idx, gsr) ->
        let btnId = 21100 + fromIntegral idx :: Word32
            isSelected = selectedIdx == Just idx
            memberStr = T.pack (show (gsrMembers gsr))
        in [ TableNextCol
           , if isSelected
             then ColorText (gsrName gsr) 0.5 0.9 1.0
             else Button btnId (gsrName gsr <> "##gs" <> T.pack (show idx))
           , TableNextCol
           , UIText memberStr
           ]
        ) (zip [0::Int ..] resultList)
      actionCmds = case selectedIdx of
        Nothing -> []
        Just idx | idx < resultCount ->
          let gsr = resultList !! idx
          in [ Separator
             , ColorText ("Selected: " <> gsrName gsr) 0.8 0.8 0.2
             , SameLine
             , ColorText (" (" <> T.pack (show (gsrMembers gsr)) <> " members)") 0.5 0.5 0.5
             , Button 21200 "View Info"
             , SameLine
             , Button 21201 "Join Group"
             ]
        _ -> []
      pageBtns = if resultCount >= 100
                 then [ Separator
                      , Button 21002 "Next Page"
                      , SameLine
                      , ColorText (" Page " <> T.pack (show (pageOff `div` 100 + 1))) 0.5 0.5 0.5
                      ]
                 else []
      prevBtn = if pageOff > 0
                then [Button 21003 "Prev Page", SameLine]
                else []
  return $ [ SetWindowPos 220 100
           , SetWindowSize 460 400
           , panelWindowCommand "GroupSearch"
           , InputText 21061 searchText   -- buffer slot 5 (id % 16); 21050 shared slot 10 with chat input 1002
           , SameLine
           ] ++ searchBtn ++ statusLine ++
           [ Separator
           , BeginChild "##group_results" 0 0 False
           , TableBegin 0 "##groups_search_tbl" 2
           , TableNextCol, ColorText "Name" 0.6 0.6 0.6
           , TableNextCol, ColorText "Members" 0.6 0.6 0.6
           ] ++ resultCmds ++
           [ TableEnd
           ] ++ actionCmds ++ prevBtn ++ pageBtns ++
           [ EndChild
           , EndWindow
           ]
