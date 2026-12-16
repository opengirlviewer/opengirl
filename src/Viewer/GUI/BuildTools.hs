{-# LANGUAGE OverloadedStrings #-}
-- | Build tools panel: object property editing, texture picker, color picker,
-- link/unlink, object contents, land tools, and measurement display.
module Viewer.GUI.BuildTools
  ( renderBuildTools
  , renderLandTools
  , renderBuildScriptEditor
  ) where

import Data.IORef
import Data.Bits ((.&.))
import Data.Char (toLower)
import Data.Word (Word32)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showFFloat)

import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.GUI.PanelState
import LLCommon.UUID (LLUUID, uuidToString)
import qualified Viewer.ParcelMusicCore as PMC

-- ---------------------------------------------------------------------------
-- ID ranges:
--   Build panel      5000-5099
--   Create Cube      5300       (off the AreaSearch per-row 5000-5099 band, WidgetIds.hs)
--   Land tools       5100-5149
--   Script editor    5500-5549
-- ---------------------------------------------------------------------------

-- ===================================================================
-- Build tools panel
-- ===================================================================

-- | Render the Build Tools panel.
--   Takes the build state IORef and GUIState (for parcel info), returns UICmd list.
{-# INLINE renderBuildTools #-}
renderBuildTools :: IORef BuildState -> GUIState -> IO [UICmd]
renderBuildTools bsRef gs = do
  bs <- readIORef bsRef
  general <- readIORef (gsParcelGeneral gs)
  me <- readIORef (gsOurAgentId gs)
  let cube = createCubeRow (parcelRefusesBuild general me)
      sel = bsSelectedObjects bs
  if null sel
    then renderNoSelection cube
    else renderObjectEditor cube bs

-- | Shown when nothing is selected.
{-# INLINE renderNoSelection #-}
renderNoSelection :: [UICmd] -> IO [UICmd]
renderNoSelection cube = return $
  [ SetWindowPos 420 100
  , SetWindowSize 340 0
  , panelWindowCommand "BuildTools"
  , ColorText "No object selected" 0.6 0.6 0.6
  ] ++ cube ++
  [ Separator
  , UIText "Click an object to select it."
  , UIText "Shift-click to add to selection."
  , EndWindow
  ]

-- | True only when the parcel we last heard about is KNOWN to refuse our objects: neither
-- "anyone may create" (ParcelFlags 0x40) nor "group members may create" (0x04000000) is set,
-- and the land is not ours. Unknown parcel = False (the region decides). Group-only land shows
-- the button: we may be in that group.
{-# INLINE parcelRefusesBuild #-}
parcelRefusesBuild :: PMC.ParcelGeneral -> String -> Bool
parcelRefusesBuild g me = case PMC.pgFlags g of
  Nothing -> False
  Just f  -> f .&. 0x40 == 0 && f .&. 0x04000000 == 0 && not ownLand
  where
    ownLand = not (null me)
              && maybe False (\o -> map toLower (uuidToString o) == map toLower me) (PMC.pgOwner g)

-- | "Create Cube": a 0.3 m wooden cube 2 m ahead of us (EventHandlers: ButtonClicked 5300 ->
-- vaCreateCube -> ObjectAdd). Shown under the header in both views of the panel; on a parcel
-- known to refuse building it is a grey line instead of a button that cannot work.
{-# INLINE createCubeRow #-}
createCubeRow :: Bool -> [UICmd]
createCubeRow refuses
  | refuses   = [ Separator
                , ColorText "Building is off on this parcel" 0.6 0.6 0.6 ]
  | otherwise = [ Separator
                , Button 5300 "Create Cube"
                , Tooltip "Make a 0.3 m wooden cube 2 m ahead of your avatar, at hip height. The land can still refuse it."
                ]

-- | Main object editor when one or more objects are selected.
{-# INLINE renderObjectEditor #-}
renderObjectEditor :: [UICmd] -> BuildState -> IO [UICmd]
renderObjectEditor cube bs = do
  let numSel = length (bsSelectedObjects bs)
      tabId  = 5001 :: Word32
      activeTab = bsActiveTab bs

      -- Position fields
      posX = bsPosX bs; posY = bsPosY bs; posZ = bsPosZ bs
      -- Rotation fields (Euler degrees for display)
      rotX = bsRotX bs; rotY = bsRotY bs; rotZ = bsRotZ bs
      -- Scale fields
      scX = bsScaleX bs; scY = bsScaleY bs; scZ = bsScaleZ bs

      canModify = bsPermModify bs
      applyBtn bid label = if canModify
                           then [Button bid label]
                           else [ColorText "(no modify)" 0.5 0.4 0.4]

  return $
    [ SetWindowPos 420 100
    , SetWindowSize 340 0
    , panelWindowCommand "BuildTools"
    , ColorText (T.pack $ show numSel ++ " object(s) selected") 0.4 0.8 1.0
    ] ++ (if not canModify
          then [ColorText "(No modify permission)" 0.8 0.3 0.3]
          else []) ++ cube ++
    [ Separator
    -- Tab bar: General | Texture | Contents
    , TabBarBegin tabId "##build_tabs"
    , TabItem 5002 "General" False
    ] ++ (if activeTab == 0 then renderGeneralTab bs else []) ++
    [ TabItemEnd
    , TabItem 5003 "Texture" False
    ] ++ (if activeTab == 1 then renderTextureTab bs else []) ++
    [ TabItemEnd
    , TabItem 5004 "Contents" False
    ] ++ (if activeTab == 2 then renderContentsTab bs else []) ++
    [ TabItemEnd
    , TabBarEnd
    , Separator
    -- Position
    , ColorText "Position" 0.8 0.8 0.4
    , SliderFloat 5010 "X##pos" posX (-256) 512
    , SliderFloat 5011 "Y##pos" posY (-256) 512
    , SliderFloat 5012 "Z##pos" posZ 0 4096
    , Button 5013 "Copy Pos##cp"
    , SameLine
    ] ++ applyBtn 5014 "Apply##pos" ++
    [ Separator
    -- Rotation (Euler degrees)
    , ColorText "Rotation" 0.8 0.8 0.4
    , SliderFloat 5020 "X##rot" rotX (-180) 180
    , SliderFloat 5021 "Y##rot" rotY (-180) 180
    , SliderFloat 5022 "Z##rot" rotZ (-180) 180
    , Button 5023 "Copy Rot##cr"
    , SameLine
    ] ++ applyBtn 5024 "Apply##rot" ++
    [ Separator
    -- Scale
    , ColorText "Scale" 0.8 0.8 0.4
    , SliderFloat 5030 "X##sc" scX 0.01 64
    , SliderFloat 5031 "Y##sc" scY 0.01 64
    , SliderFloat 5032 "Z##sc" scZ 0.01 64
    ] ++ applyBtn 5033 "Apply##sc" ++
    [ Separator
    -- Link/Unlink
    , ColorText "Link" 0.8 0.8 0.4
    , Button 5040 "Link"
    , SameLine
    , Button 5041 "Unlink"
    , Separator
    -- Ruler / measurement
    ] ++ renderRuler bs ++
    [ EndWindow
    ]

-- | General tab: object name, description, permissions summary.
{-# INLINE renderGeneralTab #-}
renderGeneralTab :: BuildState -> [UICmd]
renderGeneralTab bs =
  let name = bsObjName bs
      desc = bsObjDesc bs
      owner = bsOwnerName bs
  in [ UIText ("Name: " <> name)
     , UIText ("Desc: " <> desc)
     ] ++ (if T.null owner then []
           else [UIText ("Owner: " <> owner)])
     ++ [ Separator
     , ColorText "Permissions" 0.6 0.6 0.6
     , UIText (if bsPermCopy bs then "  Copy: Yes" else "  Copy: No")
     , UIText (if bsPermModify bs then "  Modify: Yes" else "  Modify: No")
     , UIText (if bsPermTransfer bs then "  Transfer: Yes" else "  Transfer: No")
     ]

-- | Texture tab: per-face texture UUID, color picker, material display.
{-# INLINE renderTextureTab #-}
renderTextureTab :: BuildState -> [UICmd]
renderTextureTab bs =
  let faces = bsFaceTextures bs
      selFace = bsSelectedFace bs
      colR = bsColorR bs
      colG = bsColorG bs
      colB = bsColorB bs
  in [ ColorText "Texture / Material" 0.6 0.8 1.0
     , Separator
     -- Face selector
     , UIText (T.pack $ "Faces: " ++ show (length faces))
     ] ++ concatMap (renderFaceEntry selFace) (zip [0..] faces) ++
     [ Separator
     -- Color picker (RGB sliders + preview swatch)
     , ColorText "Color" 0.8 0.8 0.4
     , SliderFloat 5050 "R##col" colR 0 1
     , SliderFloat 5051 "G##col" colG 0 1
     , SliderFloat 5052 "B##col" colB 0 1
     , DrawRectFilled 10 0 60 20 colR colG colB
     , Button 5053 "Apply Color"
     , Separator
     -- Paste texture UUID
     , InputText 5054 "Texture UUID##paste"
     , Button 5055 "Apply Texture"
     ]

-- | Render a single face entry in the texture tab.
{-# INLINE renderFaceEntry #-}
renderFaceEntry :: Int -> (Int, LLUUID) -> [UICmd]
renderFaceEntry selFace (idx, texId) =
  let label = T.pack $ "Face " ++ show idx ++ ": "
      uuidStr = T.pack (take 8 (uuidToString texId)) <> "..."
      isSel = idx == selFace
      baseId = 5060 + fromIntegral idx :: Word32
  in [ Button baseId (label <> uuidStr)
     ] ++ (if isSel
           then [ColorText " <selected>" 0.3 1.0 0.3]
           else [])

-- | Contents tab: inventory items inside the selected object.
{-# INLINE renderContentsTab #-}
renderContentsTab :: BuildState -> [UICmd]
renderContentsTab bs =
  let items = bsObjContents bs
  in [ ColorText "Object Contents" 0.6 0.8 1.0
     , Separator
     ] ++ if null items
          then [UIText "(empty)"]
          else concatMap renderContentItem items

-- | Render a single item in object contents.
{-# INLINE renderContentItem #-}
renderContentItem :: (Text, Text) -> [UICmd]
renderContentItem (itemName, itemType) =
  [ ColorText ("[" <> itemType <> "]") 0.5 0.5 0.5
  , SameLine
  , UIText (" " <> itemName)
  ]

-- | Ruler / measurement display between two selected points.
{-# INLINE renderRuler #-}
renderRuler :: BuildState -> [UICmd]
renderRuler bs =
  case bsRulerPoints bs of
    Just (x1, y1, z1, x2, y2, z2) ->
      let dx = x2 - x1; dy = y2 - y1; dz = z2 - z1
          dist = sqrt (dx*dx + dy*dy + dz*dz) :: Float
          fmt v = T.pack (showFFloat (Just 2) v "")
      in [ ColorText "Ruler" 0.8 0.8 0.4
         , UIText ("P1: " <> fmt x1 <> ", " <> fmt y1 <> ", " <> fmt z1)
         , UIText ("P2: " <> fmt x2 <> ", " <> fmt y2 <> ", " <> fmt z2)
         , ColorText ("Distance: " <> fmt dist <> " m") 0.3 1.0 0.3
         , Button 5070 "Clear Ruler"
         ]
    Nothing ->
      [ ColorText "Ruler" 0.6 0.6 0.6
      , UIText "Select two objects to measure."
      , Button 5071 "Set Point 1"
      , SameLine
      , Button 5072 "Set Point 2"
      ]

-- ===================================================================
-- Land tools panel
-- ===================================================================

-- | Render land tools panel: terraform actions + parcel info display.
{-# INLINE renderLandTools #-}
renderLandTools :: IORef BuildState -> GUIState -> IO [UICmd]
renderLandTools bsRef gs = do
  bs <- readIORef bsRef
  let brushSize = bsTerrainBrushSize bs
      brushStr  = bsTerrainStrength bs

  -- Parcel info from GUIState
  parcelName <- readIORef (gsParcelName gs)
  general <- readIORef (gsParcelGeneral gs)
  let known f = maybe "(unknown)" f

  return
    [ SetWindowPos 420 350
    , SetWindowSize 300 0
    , panelWindowCommand "LandTools"
    -- Terraform section
    , ColorText "Terraform" 0.8 0.8 0.4
    , Separator
    , Button 5100 "Raise"
    , SameLine
    , Button 5101 "Lower"
    , SameLine
    , Button 5102 "Flatten"
    , Button 5103 "Smooth"
    , SameLine
    , Button 5104 "Noise"
    , SameLine
    , Button 5105 "Revert"
    , Separator
    , SliderFloat 5106 "Brush Size" brushSize 1 20
    , SliderFloat 5107 "Strength" brushStr 0.1 10
    , Separator
    -- Parcel info display
    , ColorText "Parcel Info" 0.8 0.8 0.4
    , Separator
    , UIText ("Name: " <> parcelName)
    , UIText (T.pack $ "Area: " ++ known (\a -> show a ++ " sqm") (PMC.pgArea general))
    , UIText (T.pack $ "Flags: " ++ known (\f -> "0x" ++ showHex32 f) (PMC.pgFlags general))
    , ColorText "Owner:" 0.6 0.6 0.6
    , SameLine
    , UIText (T.pack (" " ++ known uuidToString (PMC.pgOwner general)))
    , EndWindow
    ]

-- | Show a Word32 as hex.
{-# INLINE showHex32 #-}
showHex32 :: Word32 -> String
showHex32 w = go 8 w ""
  where
    go 0 _ acc = acc
    go n v acc =
      let (q, r) = v `divMod` 16
          c = "0123456789ABCDEF" !! fromIntegral r
      in go (n - 1 :: Int) q (c : acc)

-- ===================================================================
-- Script editor (read-only viewer)
-- ===================================================================

-- | Render a read-only script viewer panel.
{-# INLINE renderBuildScriptEditor #-}
renderBuildScriptEditor :: IORef BuildState -> IO [UICmd]
renderBuildScriptEditor bsRef = do
  bs <- readIORef bsRef
  let scriptName = bsScriptName bs
      scriptText = bsScriptText bs
      lineCount  = length (T.lines scriptText)

  if T.null scriptName
    then return []
    else return
      [ SetWindowPos 200 150
      , SetWindowSize 500 400
      , panelWindowCommand "BuildScriptEditor"
      , ColorText ("Script: " <> scriptName) 0.4 0.8 1.0
      , Separator
      , ColorText "(Read-Only)" 0.7 0.5 0.5
      , Separator
      -- Line count
      , ColorText (T.pack $ show lineCount ++ " lines") 0.5 0.5 0.5
      , Separator
      -- Script content in scrollable child
      , BeginChild "##script_content" 0 340 True
      , SelectableText 5500 scriptText 0 0
      , EndChild
      , Separator
      , Button 5501 "Close##script"
      , EndWindow
      ]
