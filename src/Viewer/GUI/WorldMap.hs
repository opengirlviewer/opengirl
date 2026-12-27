{-# LANGUAGE OverloadedStrings, BangPatterns #-}
-- | World Map panel — zoomable 2D region grid with search and click-to-teleport.
--
-- Features:
--   * Zoomable region grid (256m per tile), zoom levels 4-128px (default 64)
--   * Region color by access level (PG/Mature/Adult) with population brightness
--   * Region name labels on the map at 64 px and up
--   * Current-region highlight and "you are here" marker (our avatar's position)
--   * Nearby avatar radar dots on current region
--   * Where you are (region + position) and what the map is looking at
--   * Region name search (text input, local + server-side), found / not-found said in the panel
--   * Double-click to teleport (via MapClickArea)
--
-- Button IDs: 18000-18006 (zoom/pan), 18010-18011 (search), 18100 (map click area)
-- These events are handled in EventHandlers.hs.
module Viewer.GUI.WorldMap
  ( renderWorldMapPanel
  , panelZoomToApiZoom
  , mapViewOrigin
  , mapZoomLevels
  , mapZoomMax
  , mapDefaultCanvas
  , mapSearchTimeoutSecs
  , worldMapCanvasFor
  , mapTilesToFree
  , worldMapTrimTiles
  , worldMapDropTiles
  , mapTargetOf
  ) where

import Control.Monad (when, unless)
import Data.IORef
import Data.Word
import Data.List (foldl', sortOn)
import Data.Ord (Down(..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Clock (getMonotonicTime)

import Viewer.UITypes
import Viewer.GUI.FilterBox (filterBoxCmd)
import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.GUI.PanelState
import LLMessage.RegionHandle (fromRegionHandle)

-- | G5 M1 (2026-12-13): the canvas is no longer a fixed 500 x 500. The panel is placed in the
-- viewport at a size taken from the screen ('Viewer.GUI.Panels.renderWorldMap'), and the canvas fills
-- that window; this is the fallback when the panel sits in a dock (the dock owns the size).
{-# INLINE mapDefaultCanvas #-}
mapDefaultCanvas :: (Float, Float)
mapDefaultCanvas = (500, 500)

-- | G5 M1: the canvas for a placed window of (w, h) pixels at UI scale s. The chrome is the title bar,
-- three header rows and the separator (measured at 1x on the 12-13 leg: ~150 px; a 10 px margin keeps
-- the canvas inside the window so it never grows a scrollbar).
{-# INLINE worldMapCanvasFor #-}
worldMapCanvasFor :: Float -> Float -> Float -> (Float, Float)
worldMapCanvasFor s w h = (max 200 (w - 32 * s), max 200 (h - 160 * s))

-- | G5 M5b: a global position in metres (a place's or event's global x, y) -> the region's grid
-- (x, y) and the region-local (x, y), the arguments of 'Viewer.GUI.PanelState.worldMapShowAt'.
{-# INLINE mapTargetOf #-}
mapTargetOf :: Double -> Double -> (Int, Int, (Float, Float))
mapTargetOf globalX globalY =
  let gx = floor (globalX / 256) :: Int
      gy = floor (globalY / 256) :: Int
  in ( gx, gy
     , ( realToFrac (globalX - 256 * fromIntegral gx)
       , realToFrac (globalY - 256 * fromIntegral gy) ) )

-- | Zoom steps in pixels per region. G5 M3: 128 added (a region tile is a 256 px image, so it stays sharp).
{-# INLINE mapZoomLevels #-}
mapZoomLevels :: [Int]
mapZoomLevels = [4, 8, 16, 32, 64, 128]

{-# INLINE mapZoomMax #-}
mapZoomMax :: Int
mapZoomMax = 128

-- | G5 M5: a grid name search that has had no matching reply in this many seconds says "not found".
{-# INLINE mapSearchTimeoutSecs #-}
mapSearchTimeoutSecs :: Double
mapSearchTimeoutSecs = 8

-- | Map panel zoom (px per region) to SL map API zoom level.
-- API zoom 1 = 1 region per tile, 2 = 2x2, 3 = 4x4, etc.; a tile is always a picture of 256 x 256.
-- Chosen so that a tile is drawn pixel for pixel: about 25 of them fill the map at any panel zoom.
{-# INLINE panelZoomToApiZoom #-}
panelZoomToApiZoom :: Int -> Int
panelZoomToApiZoom pz
  | pz >= 256 = 1
  | pz >= 128 = 2
  | pz >= 64  = 3
  | pz >= 32  = 4
  | pz >= 16  = 5
  | pz >= 8   = 6
  | otherwise = 7

-- | Grid coordinates, in regions, of the left and the lower edge of the map. The region that the map is centred on is in the
-- middle of the canvas, on whole pixels, so that a tile is drawn pixel for pixel. The drawing and the double click
-- ("Viewer.GUI.EventHandlers", 18100) both start here.
{-# INLINE mapViewOrigin #-}
mapViewOrigin :: (Float, Float) -> Int -> Int -> Int -> (Float, Float)
mapViewOrigin (mapW, mapH) zoom centerX centerY =
  (fromIntegral centerX - before mapW / cell, fromIntegral centerY + 1 - (mapH - before mapH) / cell)
  where
    cell = fromIntegral zoom
    before size = fromIntegral (floor ((size - cell) / 2) :: Int)   -- pixels from the left or upper edge to that region

-- | Render the full world map panel.
-- Reads WorldMapState from GUIState; all interaction events are handled
-- in EventHandlers.hs (button IDs 18000-18100).
--
-- G5 (owner 12-13 "world map seems wonky"; audit M1-M5, branch lanegui-g5):
--   M1 the canvas is the size it is given (the placed window), not a fixed 500 x 500;
--   M2 no "N regions" count (it counted what had arrived, not what is drawn: "0 regions" over 90 tiles);
--   M3 region blocks are requested for the view (nothing requested them, so there were no names), the
--      default zoom is 64 px and region names are drawn ON the map, not listed under it;
--   M4 "You:" is the region name + our avatar's position (the status bar's source), printed once;
--   M5 a search always ends in words: found (map centred, region outlined) or not found.
-- PIN class: PIN_RENDER (view code). The one network call (MapBlockRequest for the view) is made only
-- when the view range changes, never per frame.
{-# INLINE renderWorldMapPanel #-}
renderWorldMapPanel :: GUIState
                    -> Float           -- ^ UI scale (label width)
                    -> (Float, Float)  -- ^ canvas size in pixels
                    -> Word64          -- ^ current region handle
                    -> Text            -- ^ current region name
                    -> (Float, Float, Float) -- ^ our avatar's position in the region (the status bar's source)
                    -> [NearbyAvatar]  -- ^ nearby avatars for radar
                    -> Int             -- ^ youIdx (our avatar index in nearby list)
                    -> IO [UICmd]
renderWorldMapPanel gs uiS (mapW, mapH) regionHandle regionName avPos avatars youIdx = do
  let wms = gsWorldMap gs
  -- The double-click handler converts a click with the SAME canvas size (EventHandlers 18100).
  writeIORef (wmsCanvasSize wms) (mapW, mapH)
  -- G5 M5b: the map was just opened -> centre on our region, once (a stale search outline goes with
  -- it). Every other centre is an explicit target ('worldMapCentreOn') and stays put.
  centreOnSelf <- readIORef (wmsCentreOnSelf wms)
  when (centreOnSelf && regionHandle > 0) $ do
    let (gxW, gyW) = fromRegionHandle regionHandle
    writeIORef (wmsCentreOnSelf wms) False
    writeIORef (wmsCenterX wms) (fromIntegral (gxW `div` 256))
    writeIORef (wmsCenterY wms) (fromIntegral (gyW `div` 256))
    writeIORef (wmsFoundRegion wms) Nothing
    writeIORef (wmsTargetPos wms) Nothing
  regions   <- readIORef (wmsRegions wms)
  centerX   <- readIORef (wmsCenterX wms)
  centerY   <- readIORef (wmsCenterY wms)
  zoom      <- readIORef (wmsZoom wms)

  let cellSize = fromIntegral zoom :: Float  -- pixels per region
      -- Grid range visible on screen, and at least one region more on every side
      halfCellsX = ceiling (mapW / cellSize / 2) + 1 :: Int
      halfCellsY = ceiling (mapH / cellSize / 2) + 1 :: Int
      minGX = centerX - halfCellsX
      maxGX = centerX + halfCellsX
      minGY = centerY - halfCellsY
      maxGY = centerY + halfCellsY
      (viewGX, viewGY) = mapViewOrigin (mapW, mapH) zoom centerX centerY

  -- Our grid position from region handle
  let (ourGX, ourGY) = if regionHandle > 0
        then let (gxW, gyW) = fromRegionHandle regionHandle
             in (fromIntegral (gxW `div` 256) :: Int,
                 fromIntegral (gyW `div` 256) :: Int)
        else (centerX, centerY)
  -- Cache our grid position for center button (EventHandlers.hs 18002)
  writeIORef (wmsOurGridX wms) ourGX
  writeIORef (wmsOurGridY wms) ourGY

  -- Map tile images: fetch and render JPEG tiles from SL map server
  let apiZoom   = panelZoomToApiZoom zoom
      rpt       = 2 ^ (apiZoom - 1) :: Int  -- regions per tile side
      tileMinX  = max 0 minGX `div` rpt
      tileMaxX  = maxGX `div` rpt
      tileMinY  = max 0 minGY `div` rpt
      tileMaxY  = maxGY `div` rpt
  writeIORef (wmsTileView wms) (tileMinX, tileMaxX, tileMinY, tileMaxY, apiZoom)
  tileCache <- readIORef (wmsTileCache wms)
  fetcher   <- readIORef (wmsTileFetcher wms)
  let tilePairs = [(tx, ty) | tx <- [tileMinX..tileMaxX]
                            , ty <- [tileMinY..tileMaxY]]
      tileScreenSz = fromIntegral rpt * cellSize
      -- Build DrawImage commands for ready tiles, collect missing ones
      (tileImageCmds, neededTiles) = foldl' (\(!imgs, !need) (tx, ty) ->
        let key = (tx, ty, apiZoom)
            originGX = tx * rpt
            originGY = ty * rpt
            px = (fromIntegral originGX - viewGX) * cellSize
            py = mapH - (fromIntegral (originGY + rpt) - viewGY) * cellSize
        in case Map.lookup key tileCache of
          Just (MTEReady texId _) ->
            (DrawImage texId px py tileScreenSz tileScreenSz : imgs, need)
          Just _ -> (imgs, need)           -- fetching or failed
          Nothing -> (imgs, key : need)    -- need to request
        ) ([], []) tilePairs
  -- Request missing tiles (mark as fetching to avoid re-requests)
  -- Throttle: fetch at most 8 tiles per frame to avoid HTTP request storm
  let maxFetchPerFrame = 8 :: Int
      toFetch = take maxFetchPerFrame neededTiles
  case toFetch of
    [] -> return ()
    _  -> do
      atomicModifyIORef' (wmsTileCache wms)
        (\m -> (foldl' (\m' k -> Map.insert k MTEFetching m') m toFetch, ()))
      mapM_ (\(tx, ty, az) -> fetcher tx ty az) toFetch

  -- G5 M2/M3: region blocks (name, access) for the view. MAP-5 set wmsNeedsFetch on every open, pan
  -- and zoom; its only reader (the UI-event dispatch) first reset the centre to OUR region and fetched
  -- around that, so names came only near home and a pan or search hit snapped back (M5b: deleted).
  -- This is now the one reader.
  -- One MapBlockRequest per NEW view range (a pan/zoom/open), only where names are drawn (>= 32 px,
  -- at most 41 x 41 regions), never per frame: the covered range is remembered in wmsLastFetch.
  needs <- readIORef (wmsNeedsFetch wms)
  (lx0, lx1, ly0, ly1) <- readIORef (wmsLastFetch wms)
  let fx0 = max 0 minGX
      fx1 = max fx0 (min 65535 maxGX)
      fy0 = max 0 minGY
      fy1 = max fy0 (min 65535 maxGY)
      covered = lx0 <= fx0 && lx1 >= fx1 && ly0 <= fy0 && ly1 >= fy1
      wantBlocks = zoom >= 32 && fx1 - fx0 <= 40 && fy1 - fy0 <= 40
  when (wantBlocks && (needs || not covered)) $ do
    writeIORef (wmsLastFetch wms) (fx0, fx1, fy0, fy1)
    writeIORef (wmsNeedsFetch wms) False
    fetchBlocks <- readIORef (wmsBlockFetcher wms)
    fetchBlocks (fromIntegral fx0) (fromIntegral fx1) (fromIntegral fy0) (fromIntegral fy1)

  -- G5 M5: a grid search with no matching reply in mapSearchTimeoutSecs says so in the panel.
  pending <- readIORef (wmsPendingSearch wms)
  started <- readIORef (wmsSearchStarted wms)
  now <- getMonotonicTime
  case pending of
    Just needle | now - started > mapSearchTimeoutSecs -> do
      writeIORef (wmsPendingSearch wms) Nothing
      writeIORef (wmsSearchNote wms) ("No region named \"" <> needle <> "\" found")
    _ -> pure ()
  note  <- readIORef (wmsSearchNote wms)
  found <- readIORef (wmsFoundRegion wms)
  target <- readIORef (wmsTargetPos wms)

  -- Build draw commands
  let bgCmds     = [DrawRectFilled 0 0 mapW mapH 0.04 0.06 0.09]
      gridCmds   = renderGridLines mapW mapH cellSize viewGX viewGY minGX maxGX minGY maxGY
      tileCmds   = renderRegionTiles mapW mapH regions cellSize viewGX viewGY
      highlightCmds = renderRegionOutline mapW mapH ourGX ourGY cellSize viewGX viewGY (0.2, 1.0, 0.2)
      foundCmds  = case found of
        Just (fgx, fgy) ->
          (if (fgx, fgy) /= (ourGX, ourGY)
             then renderRegionOutline mapW mapH fgx fgy cellSize viewGX viewGY (1.0, 0.85, 0.2) else [])
          ++ maybe [] (\p -> renderRegionDot mapW mapH fgx fgy cellSize viewGX viewGY p (1.0, 0.85, 0.2)) target
        _ -> []
      youCmds    = renderYouMarker mapW mapH ourGX ourGY cellSize viewGX viewGY avPos
      radarCmds  = renderRadarDots mapW mapH avatars youIdx ourGX ourGY cellSize viewGX viewGY
      labelCmds  = renderRegionLabels uiS mapW mapH regions cellSize viewGX viewGY zoom
      -- Info row (M4): where we are, once; where the map is looking when that is somewhere else.
      (avX, avY, avZ) = avPos
      rnd :: Float -> Text
      rnd v = T.pack (show (round v :: Int))
      youText = "You: " <> (if T.null regionName then "" else regionName <> " ")
                <> "(" <> rnd avX <> ", " <> rnd avY <> ", " <> rnd avZ <> ")"
      viewText
        | (centerX, centerY) == (ourGX, ourGY) = ""
        | otherwise = case Map.lookup (fromIntegral centerX, fromIntegral centerY) regions of
            Just ri | not (T.null (mriName ri)) -> "   Viewing: " <> mriName ri
            _ -> "   Viewing grid " <> T.pack (show centerX) <> ", " <> T.pack (show centerY)
      fetchingCount = Map.size (Map.filter (== MTEFetching) tileCache)
      zoomLabel   = "Zoom " <> T.pack (show zoom) <> " px"

  return $ [ SetWindowSize 900 860
           , panelWindowCommand "WorldMap"
           -- Row 1: zoom, centre, pan
           , Button 18000 "+"
           , Tooltip "Zoom in"
           , SameLine, Button 18001 "-"
           , Tooltip "Zoom out"
           , SameLine, Button 18002 "Center"
           , Tooltip "Center on your region"
           , SameLine, Button 18003 "^"
           , Tooltip "Pan north"
           , SameLine, Button 18004 "v"
           , Tooltip "Pan south"
           , SameLine, Button 18005 "<"
           , Tooltip "Pan west"
           , SameLine, Button 18006 ">"
           , Tooltip "Pan east"
           , SameLine, ColorText ("  " <> zoomLabel) 0.5 0.5 0.5
           , SameLine, ColorText "   Double-click a region to teleport" 0.45 0.45 0.55
           -- Row 2: search; the result is said here (M5)
           , filterBoxCmd 18010   -- [INVSEARCH] F1: keeps its text; Enter still searches
           , SameLine, Button 18011 "Search"
           , Tooltip "Find a region by name"
           , SameLine, Button 18012 "Reload"
           , Tooltip "Reload map tiles (clears failed/cached tiles)"
           ] ++ (if T.null note then [] else [SameLine, ColorText ("  " <> note) 0.85 0.8 0.5])
        ++ [ -- Row 3: where we are (M4). ABOVE the canvas (S3 GUI review 4).
             ColorText youText 0.4 0.75 0.4 ]
        ++ (if T.null viewText then [] else [SameLine, ColorText viewText 0.55 0.55 0.55])
        ++ (if fetchingCount > 0 then [SameLine, ColorText "   Loading map..." 0.4 0.4 0.55] else [])
        ++ [ Separator
           -- MAP-1 FIX: emit the MapClickArea FIRST so it reserves the canvas at the post-toolbar
           -- cursor and the engine records THAT rect as the map draw origin (renderer_c_api
           -- UI_MAP_CLICK_AREA); the absolute map draws that follow anchor to the same origin.
           -- MAP-CLIP (BH2-F4, 2026-11-04): the canvas is its own child window of exactly the canvas
           -- size, so ImGui clips every map draw (whole server tiles reach past the view) to it.
           , BeginChild "##worldmapcanvas" mapW mapH False
           , MapClickArea 18100 mapW mapH
           ]
        -- Map canvas overlay: background, grid, colored tiles, JPEG tiles on top.
        -- These are draw-list primitives (no layout advance) so they overlay the
        -- click area that was just reserved.
        ++ bgCmds ++ gridCmds ++ tileCmds ++ tileImageCmds
        ++ highlightCmds ++ foundCmds ++ radarCmds ++ youCmds
        -- G5 M3: region names ON the map. Text items placed with SetCursorPos inside the canvas
        -- child, each kept wholly inside it (no scrollbar); text is not an input item, so the click
        -- area under it still gets hover, double-click and wheel.
        ++ labelCmds
        ++ [ EndChild
           , EndWindow ]

-- | Grid lines at region boundaries (only drawn at zoom >= 8).
{-# INLINE renderGridLines #-}
renderGridLines :: Float -> Float -> Float -> Float -> Float -> Int -> Int -> Int -> Int -> [UICmd]
renderGridLines mapW mapH cellSize viewGX viewGY minGX maxGX minGY maxGY
  | cellSize < 8 = []
  | otherwise =
      -- Vertical lines
      concatMap (\gx ->
        let px = (fromIntegral gx - viewGX) * cellSize
        in if px >= 0 && px <= mapW
           then [DrawLine px 0 px mapH 0.08 0.10 0.13]
           else []
      ) [minGX..maxGX]
      ++
      -- Horizontal lines
      concatMap (\gy ->
        let py = mapH - (fromIntegral gy - viewGY) * cellSize
        in if py >= 0 && py <= mapH
           then [DrawLine 0 py mapW py 0.08 0.10 0.13]
           else []
      ) [minGY..maxGY]

-- | Draw filled region tiles colored by access level and population.
{-# INLINE renderRegionTiles #-}
renderRegionTiles :: Float -> Float -> Map.Map (Word16, Word16) MapRegionInfo
                  -> Float -> Float -> Float -> [UICmd]
renderRegionTiles mapW mapH regions cellSize viewGX viewGY
  -- Skip individual region tiles at very low zoom (too many draw commands)
  | cellSize < 4 = []
  | otherwise = take 2000 $ concatMap (\((gx, gy), ri) ->
    let px = (fromIntegral gx - viewGX) * cellSize
        py = mapH - (fromIntegral gy + 1 - viewGY) * cellSize
        agents = mriAgents ri
        -- Color by access level
        (r, g, b) = accessColor (mriAccess ri)
        -- Brighten based on population
        brightness = min 1.0 (0.5 + fromIntegral agents * 0.05)
        tileGap = max 1 (cellSize * 0.05)
        (x0, y0) = (max 0 px, max 0 py)   -- of a region at the edge only the part inside the map
        (x1, y1) = (min mapW (px + cellSize - tileGap), min mapH (py + cellSize - tileGap))
    in if x1 > x0 && y1 > y0
       then [DrawRectFilled x0 y0 (x1 - x0) (y1 - y0) (r * brightness) (g * brightness) (b * brightness)]
       else []
  ) (Map.toList regions)

-- | G5 M3: region names drawn ON the map at 64 px and up (at 32 px a name is ~3 letters). Each label
-- is cut to its own cell's width and kept wholly inside the canvas, with a 1 px dark shadow so it
-- reads over any tile image.
{-# INLINE renderRegionLabels #-}
renderRegionLabels :: Float -> Float -> Float -> Map.Map (Word16, Word16) MapRegionInfo
                   -> Float -> Float -> Float -> Int -> [UICmd]
renderRegionLabels uiS mapW mapH regions cellSize viewGX viewGY zoom
  | zoom < 64 = []
  | otherwise =
      concatMap (\((gx, gy), ri) ->
        let px = (fromIntegral gx - viewGX) * cellSize
            py = mapH - (fromIntegral gy + 1 - viewGY) * cellSize
            charW = 7.5 * uiS
            lineH = 22 * uiS
            maxChars = max 0 (floor ((cellSize - 8) / charW)) :: Int
            full = T.strip (mriName ri)
            name | T.length full <= maxChars = full
                 | maxChars > 3 = T.stripEnd (T.take (maxChars - 2) full) <> ".."
                 | otherwise = ""
            textW = fromIntegral (T.length name) * charW
            x = px + 4
            y = py + 3
        in if not (T.null name) && x >= 0 && y >= 0
              && x + textW + 2 <= mapW && y + lineH + 2 <= mapH
           then [ SetCursorPos (x + 1) (y + 1), ColorTextAtomic name 0 0 0
                , SetCursorPos x y, ColorTextAtomic name 0.95 0.95 0.95 ]
           else []
      ) (Map.toList regions)

-- | Outline one region (ours in green; a search result in gold).
{-# INLINE renderRegionOutline #-}
renderRegionOutline :: Float -> Float -> Int -> Int -> Float -> Float -> Float -> (Float, Float, Float) -> [UICmd]
renderRegionOutline mapW mapH gx gy cellSize viewGX viewGY (cr, cg, cb) =
  let px = (fromIntegral gx - viewGX) * cellSize
      py = mapH - (fromIntegral gy + 1 - viewGY) * cellSize
      bw = 2.0  -- border width
  in if px >= (-cellSize) && px < mapW + cellSize
        && py >= (-cellSize) && py < mapH + cellSize
     then [ DrawRectFilled px py cellSize bw cr cg cb                    -- top
          , DrawRectFilled px (py + cellSize - bw) cellSize bw cr cg cb  -- bottom
          , DrawRectFilled px py bw cellSize cr cg cb                    -- left
          , DrawRectFilled (px + cellSize - bw) py bw cellSize cr cg cb  -- right
          ]
     else []

-- | Green "you are here" dot at our avatar's position in the region (G5 M4: the avatar, not the camera).
{-# INLINE renderYouMarker #-}
renderYouMarker :: Float -> Float -> Int -> Int -> Float -> Float -> Float
                -> (Float, Float, Float) -> [UICmd]
renderYouMarker mapW mapH ourGX ourGY cellSize viewGX viewGY (avX, avY, _avZ) =
  renderRegionDot mapW mapH ourGX ourGY cellSize viewGX viewGY (avX, avY) (0.2, 1.0, 0.2)

-- | A dot at a region-local (x, y) of region (gx, gy): our avatar (green) or a "Show on map" target
-- (gold, G5 M5b). Nothing when it falls outside the canvas.
{-# INLINE renderRegionDot #-}
renderRegionDot :: Float -> Float -> Int -> Int -> Float -> Float -> Float
                -> (Float, Float) -> (Float, Float, Float) -> [UICmd]
renderRegionDot mapW mapH gx gy cellSize viewGX viewGY (lx, ly) (cr, cg, cb) =
  let intraX = lx / 256.0  -- fraction within region (0..1)
      intraY = ly / 256.0
      tileBaseX = (fromIntegral gx - viewGX) * cellSize
      tileBaseY = mapH - (fromIntegral gy + 1 - viewGY) * cellSize
      px = tileBaseX + intraX * cellSize
      py = tileBaseY + (1.0 - intraY) * cellSize  -- flip Y
  in if px >= 0 && px < mapW && py >= 0 && py < mapH
     then [DrawCircleFilled px py 5.0 cr cg cb]
     else []

-- | Nearby avatar radar dots on the current region tile.
-- Each avatar is shown as a colored dot at their position within the region.
{-# INLINE renderRadarDots #-}
renderRadarDots :: Float -> Float -> [NearbyAvatar] -> Int -> Int -> Int
                -> Float -> Float -> Float -> [UICmd]
renderRadarDots mapW mapH avatars youIdx ourGX ourGY cellSize viewGX viewGY =
  let tileBaseX = (fromIntegral ourGX - viewGX) * cellSize
      tileBaseY = mapH - (fromIntegral ourGY + 1 - viewGY) * cellSize
  in if cellSize < 8  -- too small to show dots
     then []
     else concatMap (\(i, av) ->
       if i == youIdx then [] else  -- skip ourselves (rendered separately)
       let fx = naX av / 256.0 * cellSize
           fy = (1.0 - naY av / 256.0) * cellSize  -- flip Y
           px = tileBaseX + fx
           py = tileBaseY + fy
           rad = max 2.0 (min 4.0 (cellSize / 16.0))
       in if px >= 0 && px < mapW && py >= 0 && py < mapH
          then [DrawCircleFilled px py rad 1.0 0.7 0.2]  -- orange dots
          else []
     ) (zip [0..] avatars)

-- | Map access level to a base color.
{-# INLINE accessColor #-}
accessColor :: Word8 -> (Float, Float, Float)
accessColor 13 = (0.2, 0.6, 0.2)   -- PG (green)
accessColor 21 = (0.6, 0.5, 0.2)   -- Mature (yellow)
accessColor 42 = (0.6, 0.2, 0.2)   -- Adult (red)
accessColor _  = (0.3, 0.3, 0.3)   -- Unknown (grey)

-- | Loaded tiles to free: none while at most 300 of them are off screen, else the 200 farthest ones (tiles of other
-- zoom levels first). A tile on screen is never freed. View = (minX, maxX, minY, maxY, apiZoom).
mapTilesToFree :: (Int, Int, Int, Int, Int) -> [(Int, Int, Int)] -> [(Int, Int, Int)]
mapTilesToFree (x0, x1, y0, y1, z) loaded
  | length hidden <= 300 = []
  | otherwise            = take 200 (sortOn (Down . far) hidden)
  where
    hidden = filter (\(x, y, tz) -> tz /= z || x < x0 || x > x1 || y < y0 || y > y1) loaded
    far (x, y, tz) = (tz /= z, max (abs (2 * x - x0 - x1)) (abs (2 * y - y0 - y1)))

-- | Take the tiles nobody looks at out of the cache. Each loaded tile holds a texture and one of the UI's descriptor
-- sets: without a limit a long browse fills the video memory and the pool (a driver crash at 1024 on AMD).
worldMapTrimTiles :: WorldMapState -> IO ()
worldMapTrimTiles wms = do
  view <- readIORef (wmsTileView wms)
  freed <- atomicModifyIORef' (wmsTileCache wms) $ \m ->
    let ready = [(k, h) | (k, MTEReady _ h) <- Map.toList m]
        gone  = Set.fromList (mapTilesToFree view (map fst ready))
    in (Map.withoutKeys m gone, [h | (k, h) <- ready, Set.member k gone])
  unless (null freed) $ modifyIORef' (wmsTileRetire wms) (freed ++)

-- | Empty the tile cache (Reload). The textures go to the render thread, which destroys them.
worldMapDropTiles :: WorldMapState -> IO ()
worldMapDropTiles wms = do
  old <- atomicModifyIORef' (wmsTileCache wms) (\m -> (Map.empty, m))
  modifyIORef' (wmsTileRetire wms) ([h | MTEReady _ h <- Map.elems old] ++)
