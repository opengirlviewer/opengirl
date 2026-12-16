{-# LANGUAGE OverloadedStrings #-}
-- B1 §10.1: duplicate literal widget-ID patterns are a hard error here.
{-# OPTIONS_GHC -Werror=overlapping-patterns #-}
-- | Area Search panel — search and filter nearby objects.
-- Firestorm's #1 feature gap vs official viewer (69 replies, 4.2K views).
module Viewer.GUI.AreaSearch
  ( AreaSearchState(..)
  , SearchResult(..)
  , newAreaSearchState
  , renderAreaSearch
  , processAreaSearchEvents
  , processAreaSearchEventsExt
  ) where

import Data.IORef
import Data.Word
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (sortBy)
import Data.Ord (comparing)
import Control.Monad (when)

import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.GUI.FilterBox (filterBoxCmd, readFilterBox, rowsOrNoMatches)
import qualified Viewer.GUI.WidgetIds as W
import Viewer.SceneTypes (SceneObject(..))
import LLCommon.UUID (uuidToString, LLUUID)

data SortColumn = SortDist | SortType | SortName
  deriving (Eq)

data AreaSearchState = AreaSearchState
  { asSearchText    :: !(IORef Text)
  , asMaxDist       :: !(IORef Float)
  , asSortCol       :: !(IORef SortColumn)
  , asResults       :: !(IORef [SearchResult])
  , asFrameCounter  :: !(IORef Int)
  , asRequestedNames :: !(IORef (Set.Set String))  -- ^ UUIDs we've already requested names for
  , asNeedNameReq   :: !(IORef [LLUUID])           -- ^ UUIDs needing name requests this frame
  }

data SearchResult = SearchResult
  { srLocalID  :: !Word32
  , srFullID   :: !Text
  , srFullUUID :: !LLUUID   -- ^ raw UUID for name request
  , srDist     :: !Float
  , srObjType  :: !Text
  , srName     :: !Text     -- ^ object name (from cache) or "(unknown)"
  , srPosX     :: !Float
  , srPosY     :: !Float
  , srPosZ     :: !Float
  } deriving (Show)

newAreaSearchState :: IO AreaSearchState
newAreaSearchState = do
  st <- newIORef ""
  md <- newIORef 128.0
  sc <- newIORef SortDist
  rs <- newIORef []
  fc <- newIORef (0 :: Int)
  rn <- newIORef Set.empty
  nn <- newIORef []
  return AreaSearchState
    { asSearchText = st
    , asMaxDist = md
    , asSortCol = sc
    , asResults = rs
    , asFrameCounter = fc
    , asRequestedNames = rn
    , asNeedNameReq = nn
    }

-- | Update search results from current scene objects.
-- nameCache: UUID string → object name (from ObjectPropertiesFamily).
updateSearch :: AreaSearchState -> [SceneObject] -> (Float, Float, Float)
             -> Map.Map String Text -> IO ()
updateSearch as objects camPos nameCache = do
  searchText <- readIORef (asSearchText as)
  maxDist <- readIORef (asMaxDist as)
  sortCol <- readIORef (asSortCol as)
  requested <- readIORef (asRequestedNames as)
  let (cx, cy, cz) = camPos
      -- Candidates stay light (distance + lazy name/uid): the SearchResult record (with its
      -- T.pack'd UUID) is built only for the rows kept below, not for every in-range object.
      -- nearbyAll is the whole scene (~17k objects) and this runs on the render thread.
      cands = [ (dist, so, name, uid)
              | so <- objects
              , soPCode so == 9  -- prims only
              , soParentID so == 0  -- root prims only
              , let dx = soPosX so - cx
                    dy = soPosY so - cy
                    dz = soPosZ so - cz
                    dist = sqrt (dx*dx + dy*dy + dz*dz)
                    uid = uuidToString (soFullID so)
                    name = Map.findWithDefault "" uid nameCache
              , dist <= maxDist
              , matchesFilter searchText name uid
              ]
      sortedC = case sortCol of
        SortDist -> sortBy (comparing (\(d, _, _, _) -> d)) cands
        SortType -> sortBy (comparing (\(_, so, _, _) -> classifyObject so)) cands
        SortName -> sortBy (comparing (\(_, _, n, _) -> n)) cands
      -- Keep resultCap + 1 so the panel can say "200+" instead of a false "200".
      capped = [ SearchResult
                   { srLocalID = soLocalID so
                   , srFullID = T.pack uid
                   , srFullUUID = soFullID so
                   , srDist = dist
                   , srObjType = classifyObject so
                   , srName = name
                   , srPosX = soPosX so
                   , srPosY = soPosY so
                   , srPosZ = soPosZ so
                   }
               | (dist, so, name, uid) <- take (resultCap + 1) sortedC ]
      -- Find objects in top results that need name requests
      needReq = [ srFullUUID r
                | r <- take 100 capped
                , T.null (srName r)
                , not (Set.member (T.unpack (srFullID r)) requested)
                ]
      -- Track requested UUIDs (limit batch to 10 per update)
      batch = take 10 needReq
      newRequested = foldl (\s r -> Set.insert (uuidToString r) s) requested batch
  writeIORef (asResults as) capped
  writeIORef (asNeedNameReq as) batch
  when (not (null batch)) $
    writeIORef (asRequestedNames as) newRequested

-- | Rows kept per search. updateSearch keeps one extra so the count can read "200+".
resultCap :: Int
resultCap = 200

-- | Check if object matches search filter by name or UUID.
matchesFilter :: Text -> Text -> String -> Bool
matchesFilter needle name uid
  | T.null needle = True
  | otherwise = let lower = T.toLower needle
                    nameLower = T.toLower name
                    uidLower = T.toLower (T.pack uid)
                in T.isInfixOf lower nameLower || T.isInfixOf lower uidLower

classifyObject :: SceneObject -> Text
classifyObject so
  | Just _ <- soMeshID so = "Mesh"
  | soIsSculpt so         = "Sculpt"
  | otherwise             = "Prim"

-- | Render the area search panel. Updates search every 10 calls.
-- nameCache: object UUID string → name (from GUIState.gsObjectNames).
-- After calling, read asNeedNameReq for UUIDs needing ObjectPropertiesFamily requests.
renderAreaSearch :: AreaSearchState -> [SceneObject] -> (Float, Float, Float)
                 -> Map.Map String Text -> IO [UICmd]
renderAreaSearch as objects camPos nameCache = do
  modifyIORef' (asFrameCounter as) (+1)
  fc <- readIORef (asFrameCounter as)
  -- fc == 1 on the first render and after any filter/sort change (processAreaSearchEvents
  -- resets the counter), so the panel never shows the empty pre-search list for 9 frames.
  when (fc `mod` 10 == 1) $ updateSearch as objects camPos nameCache
  results <- readIORef (asResults as)
  searchText <- readIORef (asSearchText as)
  maxDist <- readIORef (asMaxDist as)
  sortCol <- readIORef (asSortCol as)
  let resultCmds = concatMap (\(i,r) -> renderResult i r) (zip [0..] (take 100 results))
      nRes = length results
      countText = T.pack $ (if nRes > resultCap then show resultCap ++ "+" else show nRes) ++ " objects found"
      sortBtn bid label col =
        let lbl = if sortCol == col then "[" <> label <> "]" else label
        in Button bid lbl
  return $ [ SetWindowPos 200 50
           , SetWindowSize 550 350
           , panelWindowCommand "AreaSearch"
           , filterBoxCmd 3001   -- [INVSEARCH] keeps its text; live (every edit re-searches)
           , SameLine
           , UIText countText
           , SliderFloat 3002 "Range" maxDist 10 256
           , Separator
           , BeginChild "##area_scroll" 0 0 False
           , TableBegin 0 "##area_tbl" 5
           -- Clickable column headers for sorting
           , TableNextCol, sortBtn 3010 "Dist" SortDist
           , TableNextCol, sortBtn 3011 "Type" SortType
           , TableNextCol, UIText "Position"
           , TableNextCol, sortBtn 3012 "Name" SortName
           , TableNextCol, UIText ""
           ]
        ++ resultCmds
        ++ [ TableEnd ]
        ++ rowsOrNoMatches searchText (null results) []   -- [INVSEARCH] F3
        ++ [ EndChild
           , EndWindow ]

renderResult :: Int -> SearchResult -> [UICmd]
renderResult idx sr =
  let distStr = T.pack $ show (round (srDist sr) :: Int) ++ "m"
      -- no parentheses: "(132,100,32)" was one glyph too wide for the column and wrapped its ")" (09-27 AS_4s.png)
      posStr  = T.pack $ show (round (srPosX sr) :: Int) ++ ","
                      ++ show (round (srPosY sr) :: Int) ++ ","
                      ++ show (round (srPosZ sr) :: Int)
      nameStr = if T.null (srName sr) then "(unknown)" else T.take 30 (srName sr)
      derenderBtnId = fromIntegral (W.asDerender idx) :: Word32
      inspectBtnId = fromIntegral (W.asInspect idx) :: Word32   -- B1: 5100 -> 5200 (off BuildTools land-tools 5100-5105)
  in [ TableNextCol, UIText distStr
     , TableNextCol, UIText (srObjType sr)
     , TableNextCol, UIText posStr
     , TableNextCol, UIText nameStr
     , TableNextCol, Button inspectBtnId ("?##as" <> T.pack (show idx))
     , SameLine, Button derenderBtnId ("X##as" <> T.pack (show idx))
     ]

-- | Events that change what the search returns (text, range, sort column).
isFilterEvent :: UIEvent -> Bool
isFilterEvent (TextChanged 3001)     = True
isFilterEvent (SliderChanged 3002 _) = True
isFilterEvent (ButtonClicked b)      = b >= 3010 && b <= 3012
isFilterEvent _                      = False

-- | Process area search events (search text change, range slider, derender, inspect).
-- Callbacks are provided by caller to avoid circular deps with PanelState.
processAreaSearchEvents :: AreaSearchState -> [UIEvent] -> String
                        -> (Word32 -> IO ())        -- ^ onDerender(localId)
                        -> (SearchResult -> IO ())   -- ^ onInspect(result)
                        -> IO ()
-- [INVSEARCH] The search text comes from box 3001 itself (a live filter box: TextChanged on every
-- edit, g_last_input_text untouched), so the last-input argument is no longer read.
processAreaSearchEvents as events _lastInputText onDerender onInspect = do
  results <- readIORef (asResults as)
  mapM_ (handleEvent results) events
  when (any isFilterEvent events) $ writeIORef (asFrameCounter as) 0   -- re-search on the next render
  where
    handleEvent _ (TextChanged 3001) =
      readFilterBox 3001 >>= writeIORef (asSearchText as)
    handleEvent _ (SliderChanged 3002 val) =
      writeIORef (asMaxDist as) val
    handleEvent _ (ButtonClicked 3010) = writeIORef (asSortCol as) SortDist
    handleEvent _ (ButtonClicked 3011) = writeIORef (asSortCol as) SortType
    handleEvent _ (ButtonClicked 3012) = writeIORef (asSortCol as) SortName
    handleEvent results (ButtonClicked eid)
      | eid >= 5000 && eid < 5100 = do
          let idx = fromIntegral (eid - 5000) :: Int
          if idx < length results
            then onDerender (srLocalID (results !! idx))
            else pure ()
      | eid >= 5200 && eid < 5300 = do   -- B1: inspect 5100->5200 (off BuildTools land-tools)
          let idx = fromIntegral (eid - 5200) :: Int
          if idx < length results
            then onInspect (results !! idx)
            else pure ()
    handleEvent _ _ = pure ()

-- | Extended event processor: passes full SearchResult to derender callback
-- so the caller gets localID, fullID, and name for persistent derender.
{-# INLINE processAreaSearchEventsExt #-}
processAreaSearchEventsExt :: AreaSearchState -> [UIEvent] -> String
                           -> (SearchResult -> IO ())   -- ^ onDerender(result) with full info
                           -> (SearchResult -> IO ())   -- ^ onInspect(result)
                           -> IO ()
processAreaSearchEventsExt as events _lastInputText onDerenderExt onInspectExt = do
  results <- readIORef (asResults as)
  mapM_ (handleEvt results) events
  when (any isFilterEvent events) $ writeIORef (asFrameCounter as) 0   -- re-search on the next render
  where
    handleEvt _ (TextChanged 3001) =
      readFilterBox 3001 >>= writeIORef (asSearchText as)   -- [INVSEARCH] the box itself
    handleEvt _ (SliderChanged 3002 val) =
      writeIORef (asMaxDist as) val
    handleEvt _ (ButtonClicked 3010) = writeIORef (asSortCol as) SortDist
    handleEvt _ (ButtonClicked 3011) = writeIORef (asSortCol as) SortType
    handleEvt _ (ButtonClicked 3012) = writeIORef (asSortCol as) SortName
    handleEvt results (ButtonClicked eid)
      | eid >= 5000 && eid < 5100 = do
          let idx = fromIntegral (eid - 5000) :: Int
          if idx < length results
            then onDerenderExt (results !! idx)
            else pure ()
      | eid >= 5200 && eid < 5300 = do   -- B1: inspect 5100->5200 (off BuildTools land-tools)
          let idx = fromIntegral (eid - 5200) :: Int
          if idx < length results
            then onInspectExt (results !! idx)
            else pure ()
    handleEvt _ _ = pure ()
