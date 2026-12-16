{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Avatar shape/appearance editor with slider-based customization.
-- Reads visual params, presents categorized sliders, and produces
-- UICmd lists for rendering. Slider changes produce param byte arrays
-- suitable for AgentSetAppearance.
module Viewer.GUI.AvatarEditor
  ( renderAvatarEditor
  , handleAvatarEditorEvent
  , AvatarEditorState(..)
  , AOEntry(..)
  , newAvatarEditorState
  , aeGetModifiedParams
  , aeResetToDefaults
  , aeSetFromBytes
  ) where

import Data.IORef
import Data.Word (Word8, Word32)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.IntMap.Strict as IM

import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.VisualParamData (VisualParamDef(..), wireVisualParams)

-- ---------------------------------------------------------------------------
-- Avatar Editor State
-- ---------------------------------------------------------------------------

-- | An animation override entry (stand/walk/sit/fly).
data AOEntry = AOEntry
  { aoCategory :: !Text    -- ^ "Stand", "Walk", "Sit", "Fly"
  , aoAnimUUID :: !Text    -- ^ Animation asset UUID (empty = default)
  , aoAnimName :: !Text    -- ^ Human-readable name
  , aoEnabled  :: !Bool    -- ^ Whether this override is active
  } deriving (Show)

-- | Mutable state for the avatar editor panel.
data AvatarEditorState = AvatarEditorState
  { aeParamValues :: !(IORef (Map.Map Int Float))
    -- ^ Visual param ID -> current slider value (0.0-1.0 normalized)
  , aeActiveTab   :: !(IORef Int)
    -- ^ Currently selected body region tab index
  , aeTabForceSelect :: !(IORef Bool)
    -- ^ One-shot: force ImGui to select aeActiveTab for one frame; avoids the every-frame SetSelected blink (mirrors NAMED-1)
  , aeDirty       :: !(IORef Bool)
    -- ^ True when sliders have been changed but not yet applied
  , aeAOEntries   :: !(IORef [AOEntry])
    -- ^ Animation override entries
  , aeAOEnabled   :: !(IORef Bool)
    -- ^ Master AO on/off toggle
  , aeSkinR       :: !(IORef Float)
    -- ^ Skin tone red component (0.0-1.0)
  , aeSkinG       :: !(IORef Float)
    -- ^ Skin tone green component (0.0-1.0)
  , aeSkinB       :: !(IORef Float)
    -- ^ Skin tone blue component (0.0-1.0)
  }

-- | Create a fresh editor state with all params at defaults.
{-# INLINE newAvatarEditorState #-}
newAvatarEditorState :: IO AvatarEditorState
newAvatarEditorState = do
  let defaultMap = Map.fromList
        [(vpId p, vpDefW p) | p <- wireVisualParams]
  params <- newIORef defaultMap
  tab <- newIORef 0
  tabForce <- newIORef True
  dirty <- newIORef False
  aoEntries <- newIORef defaultAOEntries
  aoOn <- newIORef False
  skinR <- newIORef 0.8
  skinG <- newIORef 0.65
  skinB <- newIORef 0.55
  return AvatarEditorState
    { aeParamValues = params
    , aeActiveTab   = tab
    , aeTabForceSelect = tabForce
    , aeDirty       = dirty
    , aeAOEntries   = aoEntries
    , aeAOEnabled   = aoOn
    , aeSkinR       = skinR
    , aeSkinG       = skinG
    , aeSkinB       = skinB
    }

-- | Default AO entries (no overrides set).
defaultAOEntries :: [AOEntry]
defaultAOEntries =
  [ AOEntry "Stand"  "" "Default Stand"  False
  , AOEntry "Walk"   "" "Default Walk"   False
  , AOEntry "Sit"    "" "Default Sit"    False
  , AOEntry "Fly"    "" "Default Fly"    False
  , AOEntry "Ground Sit" "" "Default Ground Sit" False
  , AOEntry "Crouch" "" "Default Crouch" False
  ]

-- ---------------------------------------------------------------------------
-- Parameter categorization
-- ---------------------------------------------------------------------------

-- | Category for organizing visual param sliders.
data ParamCategory
  = CatBody
  | CatHead
  | CatEyes
  | CatNose
  | CatMouth
  | CatChin
  | CatTorso
  | CatLegs
  | CatSkin
  | CatHair
  | CatPhysics
  | CatClothing
  deriving (Eq, Ord, Show)

-- | Map a visual param name to its editor category.
categorizeParam :: VisualParamDef -> ParamCategory
categorizeParam vpd = case vpName vpd of
  -- Body shape
  "Height"        -> CatBody
  "Thickness"     -> CatBody
  "Body Fat"      -> CatBody
  "Body Definition" -> CatBody
  "Shoulders"     -> CatBody
  "Hip Width"     -> CatBody
  "male"          -> CatBody
  "Male_Skeleton" -> CatBody
  "Hover"         -> CatBody
  "Hand Size"     -> CatBody
  "Arm Length"    -> CatBody
  "Neck Thickness" -> CatBody
  "Neck Length"   -> CatBody

  -- Head
  "Head Shape"    -> CatHead
  "Head Size"     -> CatHead
  "Head Length"   -> CatHead
  "Egg_Head"      -> CatHead
  "Squash_Stretch_Head" -> CatHead
  "Face Shear"    -> CatHead
  "Forehead Angle" -> CatHead
  "Big_Brow"      -> CatHead
  "Puffy_Upper_Cheeks" -> CatHead
  "Sunken_Cheeks" -> CatHead
  "High_Cheek_Bones" -> CatHead
  "Facial Definition" -> CatHead
  "Wrinkles"      -> CatHead
  "Square_Jaw"    -> CatHead
  "Jaw_Jut"       -> CatHead
  "Jaw_Angle"     -> CatHead
  "Jowls"         -> CatHead
  "Double_Chin"   -> CatHead
  "Ears_Out"      -> CatHead
  "Big_Ears"      -> CatHead
  "Attached_Earlobes" -> CatHead
  "Pointy_Ears"   -> CatHead
  "EyeBone_Spread" -> CatHead
  "EyeBone_Head_Shear" -> CatHead
  "EyeBone_Head_Elongate" -> CatHead
  "EyeBone_Bug"   -> CatHead

  -- Eyes
  "Eye Size"      -> CatEyes
  "Eye Spacing"   -> CatEyes
  "Eye Depth"     -> CatEyes
  "Wide_Eyes"     -> CatEyes
  "Pop_Eye"       -> CatEyes
  "Eyelid_Corner_Up" -> CatEyes
  "Eyelid_Inner_Corner_Up" -> CatEyes
  "Upper_Eyelid_Fold" -> CatEyes
  "Baggy_Eyes"    -> CatEyes
  "Puffy_Lower_Lids" -> CatEyes
  "Eyelashes_Long" -> CatEyes
  "Eye Lightness" -> CatEyes
  "Eye Color"     -> CatEyes

  -- Nose
  "Nose_Big_Out"  -> CatNose
  "Wide_Nose"     -> CatNose
  "Broad_Nostrils" -> CatNose
  "Bulbous_Nose"  -> CatNose
  "Bulbous_Nose_Tip" -> CatNose
  "Noble_Nose_Bridge" -> CatNose
  "Lower_Bridge_Nose" -> CatNose
  "Upturned_Nose_Tip" -> CatNose
  "Crooked_Nose"  -> CatNose
  "Low_Septum_Nose" -> CatNose

  -- Mouth
  "Lip Width"     -> CatMouth
  "Lip Thickness" -> CatMouth
  "Lip Ratio"     -> CatMouth
  "Wide_Lip_Cleft" -> CatMouth
  "Lip_Cleft_Deep" -> CatMouth
  "Shift_Mouth"   -> CatMouth
  "Mouth_Height"  -> CatMouth
  "Mouth Corner"  -> CatMouth
  "Tall_Lips"     -> CatMouth
  "Lip Pinkness"  -> CatMouth

  -- Chin
  "Cleft_Chin"    -> CatChin
  "Cleft_Chin_Upper" -> CatChin
  "Weak_Chin"     -> CatChin
  "Deep_Chin"     -> CatChin

  -- Torso
  "Torso Length"  -> CatTorso
  "Torso Muscles" -> CatTorso
  "Breast Size"   -> CatTorso
  "Breast_Gravity" -> CatTorso
  "Breast_Female_Cleavage" -> CatTorso
  "Chest_Male_No_Pecs" -> CatTorso
  "Love_Handles"  -> CatTorso
  "Belly Size"    -> CatTorso
  "Saddlebags"    -> CatTorso
  "Butt Size"     -> CatTorso
  "Male_Package"  -> CatTorso
  "Waist Height"  -> CatTorso

  -- Legs
  "Leg Length"    -> CatLegs
  "Leg Muscles"   -> CatLegs
  "Bowed_Legs"    -> CatLegs
  "Low_Crotch"    -> CatLegs
  "Hip Length"    -> CatLegs
  "Foot_Size"     -> CatLegs
  "Heel Height"   -> CatLegs
  "Platform Height" -> CatLegs
  "Heel Shape"    -> CatLegs
  "Toe Shape"     -> CatLegs

  -- Skin/complexion
  "Pigment"       -> CatSkin
  "Red Skin"      -> CatSkin
  "Rosy Complexion" -> CatSkin
  "Freckles"      -> CatSkin
  "Body Freckles" -> CatSkin
  "Rainbow Color" -> CatSkin

  -- Hair
  n | T.isPrefixOf "Hair" (T.pack n) -> CatHair
  "Front Fringe"  -> CatHair
  "Side Fringe"   -> CatHair
  "Back Fringe"   -> CatHair
  "Pigtails"      -> CatHair
  "Ponytail"      -> CatHair
  "Bangs_Part_Middle" -> CatHair
  "Red Hair"      -> CatHair
  "Blonde Hair"   -> CatHair
  "White Hair"    -> CatHair
  "Eyebrow Density" -> CatHair
  "Eyebrow Size"  -> CatHair
  "Pointy_Eyebrows" -> CatHair
  "Lower_Eyebrows" -> CatHair
  "Arced_Eyebrows" -> CatHair
  "Sideburns"     -> CatHair
  "Moustache"     -> CatHair
  "Soulpatch"     -> CatHair
  "Chin Curtains" -> CatHair

  -- Physics
  n | T.isPrefixOf "Breast_Physics" (T.pack n) -> CatPhysics
  n | T.isPrefixOf "Belly_Physics" (T.pack n)  -> CatPhysics
  n | T.isPrefixOf "Butt_Physics" (T.pack n)   -> CatPhysics

  -- Clothing
  n | T.isSuffixOf "_red" (T.pack n)   -> CatClothing
  n | T.isSuffixOf "_green" (T.pack n) -> CatClothing
  n | T.isSuffixOf "_blue" (T.pack n)  -> CatClothing
  "Glove Length"  -> CatClothing
  "Glove Fingers" -> CatClothing
  "Sleeve Length" -> CatClothing
  "Bottom"        -> CatClothing
  "Collar Front"  -> CatClothing
  "Collar Back"   -> CatClothing
  "Shoe Height"   -> CatClothing
  "Socks Length"  -> CatClothing
  "Pants Length"  -> CatClothing
  "Pants Waist"   -> CatClothing
  "Leg_Pantflair" -> CatClothing
  "Shirt Bottom"  -> CatClothing
  "Shirt Wrinkles" -> CatClothing
  "Pants Wrinkles" -> CatClothing
  "Jacket Wrinkles" -> CatClothing
  "Shirtsleeve_flair" -> CatClothing
  "Skirt Length"  -> CatClothing
  "Slit Front"    -> CatClothing
  "Slit Back"     -> CatClothing
  "Slit Left"     -> CatClothing
  "Slit Right"    -> CatClothing
  "open jacket"   -> CatClothing
  "Loose Upper Clothing" -> CatClothing
  "Loose Lower Clothing" -> CatClothing
  "bottom length lower" -> CatClothing
  "Shoe_Platform_Width" -> CatClothing
  "Shoe_Toe_Thick" -> CatClothing

  -- Fallback
  _ -> CatBody

-- | Human-readable category name.
categoryName :: ParamCategory -> Text
categoryName CatBody     = "Body"
categoryName CatHead     = "Head"
categoryName CatEyes     = "Eyes"
categoryName CatNose     = "Nose"
categoryName CatMouth    = "Mouth"
categoryName CatChin     = "Chin"
categoryName CatTorso    = "Torso"
categoryName CatLegs     = "Legs"
categoryName CatSkin     = "Skin"
categoryName CatHair     = "Hair"
categoryName CatPhysics  = "Physics"
categoryName CatClothing = "Clothing"

-- | Tab index for each category.
categoryIndex :: ParamCategory -> Int
categoryIndex CatBody     = 0
categoryIndex CatHead     = 1
categoryIndex CatEyes     = 2
categoryIndex CatNose     = 3
categoryIndex CatMouth    = 4
categoryIndex CatChin     = 5
categoryIndex CatTorso    = 6
categoryIndex CatLegs     = 7
categoryIndex CatSkin     = 8
categoryIndex CatHair     = 9
categoryIndex CatPhysics  = 10
categoryIndex CatClothing = 11

-- | All tab categories in display order.
allCategories :: [ParamCategory]
allCategories =
  [ CatBody, CatHead, CatEyes, CatNose, CatMouth, CatChin
  , CatTorso, CatLegs, CatSkin, CatHair, CatPhysics, CatClothing
  ]

-- | Plain-language tooltip for a slider based on param name.
tooltipForParam :: String -> Text
tooltipForParam n = case n of
  "Height"        -> "How tall the avatar is"
  "Thickness"     -> "Overall body width/bulk"
  "Body Fat"      -> "Amount of body softness"
  "Body Definition" -> "Muscle visibility/tone"
  "Shoulders"     -> "How broad the shoulders are"
  "Hip Width"     -> "Width of the hips"
  "Head Shape"    -> "Overall roundness vs. squareness of head"
  "Head Size"     -> "Size of the head relative to body"
  "Head Length"   -> "Length of the head from top to chin"
  "Eye Size"      -> "How large the eyes appear"
  "Eye Spacing"   -> "Distance between the eyes"
  "Eye Depth"     -> "How deep-set the eyes are"
  "Nose_Big_Out"  -> "How far the nose protrudes outward"
  "Wide_Nose"     -> "Nose width at the nostrils"
  "Broad_Nostrils" -> "How wide the nostrils flare"
  "Lip Width"     -> "Width of the lips"
  "Lip Thickness" -> "How full/thick the lips are"
  "Mouth Corner"  -> "Angle of the mouth corners (smile vs frown)"
  "Cleft_Chin"    -> "Depth of the chin cleft"
  "Weak_Chin"     -> "How receding the chin is"
  "Torso Length"  -> "Length of the torso/upper body"
  "Torso Muscles" -> "Upper body muscle definition"
  "Breast Size"   -> "Chest/breast size"
  "Belly Size"    -> "Stomach protrusion"
  "Leg Length"    -> "Length of the legs"
  "Leg Muscles"   -> "Leg muscle definition"
  "Foot_Size"     -> "Size of the feet"
  "Arm Length"    -> "Length of the arms"
  "Hand Size"     -> "Size of the hands"
  "Neck Thickness" -> "How thick the neck is"
  "Neck Length"   -> "Length of the neck"
  "Butt Size"     -> "Rear end size"
  "Forehead Angle" -> "Slope of the forehead"
  "Big_Brow"      -> "Brow ridge prominence"
  "Ears_Out"      -> "How far the ears stick out"
  "Big_Ears"      -> "Overall ear size"
  "Pigment"       -> "Overall skin lightness/darkness"
  "Red Skin"      -> "Reddish skin undertone"
  "Rosy Complexion" -> "Pink tint on cheeks"
  "Freckles"      -> "Facial freckle intensity"
  "Hover"         -> "Avatar hover height offset"
  "male"          -> "Male vs female body shape"
  _               -> T.pack (humanize n)

-- | Convert SL param name to human-readable label.
humanize :: String -> String
humanize = map fixChar
  where
    fixChar '_' = ' '
    fixChar c   = c

-- ---------------------------------------------------------------------------
-- Slider ID management
-- ---------------------------------------------------------------------------

-- | Base ID for avatar editor slider widgets.
aeSliderBase :: Word32
aeSliderBase = 50000

-- | Convert a visual param ID to a slider widget ID.
paramToSliderId :: Int -> Word32
paramToSliderId pid = aeSliderBase + fromIntegral pid

-- | Convert a slider widget ID back to a visual param ID.
sliderToParamId :: Word32 -> Maybe Int
sliderToParamId sid
  | sid >= aeSliderBase && sid < aeSliderBase + 10000
  = Just (fromIntegral (sid - aeSliderBase))
  | otherwise = Nothing

-- | Button IDs for the avatar editor.
aeBtnApply, aeBtnRevert, aeBtnRandomize :: Word32
aeBtnApply     = 49900
aeBtnRevert    = 49901
aeBtnRandomize = 49902

aeBtnAOToggle :: Word32
aeBtnAOToggle  = 49903

aeTabBarId :: Word32
aeTabBarId     = 49910

aeSkinRSlider, aeSkinGSlider, aeSkinBSlider :: Word32
aeSkinRSlider  = 49920
aeSkinGSlider  = 49921
aeSkinBSlider  = 49922

-- | ID offset for the AO category tab.
aeAOTabId :: Word32
aeAOTabId = 49950

-- ---------------------------------------------------------------------------
-- Rendering
-- ---------------------------------------------------------------------------

-- | Render the avatar editor panel as a list of UI commands.
{-# INLINE renderAvatarEditor #-}
renderAvatarEditor :: AvatarEditorState -> IO [UICmd]
renderAvatarEditor ae = do
  paramVals <- readIORef (aeParamValues ae)
  activeTab <- readIORef (aeActiveTab ae)
  forceSelect <- readIORef (aeTabForceSelect ae)  -- NAMED-1 one-shot: use this frame, then clear so ImGui owns the selection (no every-frame SetSelected fighting clicks → no tab oscillation)
  writeIORef (aeTabForceSelect ae) False
  dirty     <- readIORef (aeDirty ae)
  aoOn      <- readIORef (aeAOEnabled ae)
  aoList    <- readIORef (aeAOEntries ae)
  skinR     <- readIORef (aeSkinR ae)
  skinG     <- readIORef (aeSkinG ae)
  skinB     <- readIORef (aeSkinB ae)

  let -- Filter wire params to those in the active category
      activeCat = if activeTab >= 0 && activeTab < length allCategories
                  then allCategories !! activeTab
                  else CatBody

      -- Build param sliders for the active category
      catParams = [p | p <- wireVisualParams
                     , categorizeParam p == activeCat
                     , not (isInternalParam (vpName p))]

      sliderCmds = concatMap (mkSlider paramVals) catParams

      -- Category tabs
      tabCmds = [TabBarBegin aeTabBarId "##ae_tabs"]
             ++ concatMap (\cat ->
                  let idx = categoryIndex cat
                      sel = forceSelect && idx == activeTab
                  in [ TabItem (aeTabBarId + 1 + fromIntegral idx)
                               (categoryName cat) sel
                     , TabItemEnd
                     ]
                ) allCategories
             ++ [ TabItem aeAOTabId "Animation" (forceSelect && activeTab == 12)
                , TabItemEnd
                , TabItem (aeAOTabId + 1) "Skin" (forceSelect && activeTab == 13)
                , TabItemEnd
                , TabBarEnd
                ]

      -- Dirty indicator + action buttons
      actionCmds =
        [ Separator
        ] ++ (if dirty
              then [ ColorText "* Unsaved changes" 1.0 0.8 0.2
                   , SameLine
                   , Button aeBtnApply "Apply"
                   , SameLine
                   , Button aeBtnRevert "Revert"
                   ]
              else [ ColorText "Shape is up to date" 0.5 0.8 0.5 ])
        ++ [ SameLine, Button aeBtnRandomize "Randomize" ]

      -- Content area depends on active tab
      contentCmds
        | activeTab == 12 = renderAOSection aoOn aoList
        | activeTab == 13 = renderSkinSection skinR skinG skinB
        | otherwise       = sliderCmds

  return $ [ SetWindowSize 400 0
           , panelWindowCommand "AvatarEditor"
           ]
        ++ tabCmds
        ++ contentCmds
        ++ actionCmds
        ++ [ EndWindow ]

-- | Render a single param as a slider.
mkSlider :: Map.Map Int Float -> VisualParamDef -> [UICmd]
mkSlider vals vpd =
  let pid   = vpId vpd
      label = T.pack (humanize (vpName vpd))
      val   = Map.findWithDefault (vpDefW vpd) pid vals
      lo    = vpMinW vpd
      hi    = vpMaxW vpd
      sid   = paramToSliderId pid
      tip   = tooltipForParam (vpName vpd)
  in [ SliderFloat sid label val lo hi
     , Tooltip tip
     ]

-- | Check if a param is internal/version and should be hidden from the editor.
isInternalParam :: String -> Bool
isInternalParam "AppearanceMessage_Version" = True
isInternalParam _ = False

-- | Render the Animation Override section.
renderAOSection :: Bool -> [AOEntry] -> [UICmd]
renderAOSection aoOn entries =
  [ Checkbox aeBtnAOToggle "Enable Animation Override" aoOn
  , Separator
  , ColorText "Override default animations with custom ones." 0.5 0.5 0.5
  , ColorText "Paste animation UUID or leave empty for default." 0.5 0.5 0.5
  , Separator
  ] ++ concatMap renderAOEntry (zip [0..] entries)

-- | Render a single AO entry.
renderAOEntry :: (Int, AOEntry) -> [UICmd]
renderAOEntry (idx, ao) =
  let catLabel = aoCategory ao
      nameLabel = if T.null (aoAnimName ao) then "(default)" else aoAnimName ao
      baseId = 49960 + fromIntegral idx * 2
  in [ UIText (catLabel <> ": " <> nameLabel)
     , Checkbox (baseId + 1) ("Active##ao" <> T.pack (show idx)) (aoEnabled ao)
     ]

-- | Render the skin tone section.
renderSkinSection :: Float -> Float -> Float -> [UICmd]
renderSkinSection r g b =
  [ UIText "Skin Tone"
  , Separator
  , SliderFloat aeSkinRSlider "Warmth" r 0.0 1.0
  , Tooltip "Warm (red) undertone of the skin"
  , SliderFloat aeSkinGSlider "Tone" g 0.0 1.0
  , Tooltip "Mid-tone (green channel) of the skin"
  , SliderFloat aeSkinBSlider "Coolness" b 0.0 1.0
  , Tooltip "Cool (blue) undertone of the skin"
  , Separator
  , DrawRectFilled 10 10 80 40 r g b
  , ColorText "  Preview" 0.7 0.7 0.7
  ]

-- ---------------------------------------------------------------------------
-- Event handling
-- ---------------------------------------------------------------------------

-- | Handle UI events relevant to the avatar editor.
-- Returns True if an event was consumed.
{-# INLINE handleAvatarEditorEvent #-}
handleAvatarEditorEvent :: AvatarEditorState -> UIEvent -> IO Bool
handleAvatarEditorEvent ae evt = case evt of
  SliderChanged sid val
    | Just pid <- sliderToParamId sid -> do
        modifyIORef' (aeParamValues ae) (Map.insert pid val)
        writeIORef (aeDirty ae) True
        return True
    | sid == aeSkinRSlider -> do
        writeIORef (aeSkinR ae) val
        writeIORef (aeDirty ae) True
        return True
    | sid == aeSkinGSlider -> do
        writeIORef (aeSkinG ae) val
        writeIORef (aeDirty ae) True
        return True
    | sid == aeSkinBSlider -> do
        writeIORef (aeSkinB ae) val
        writeIORef (aeDirty ae) True
        return True

  ButtonClicked bid
    | bid == aeBtnRevert -> do
        aeResetToDefaults ae
        return True
    | bid == aeBtnRandomize -> do
        randomizeParams ae
        return True
    | bid == aeBtnApply -> do
        writeIORef (aeDirty ae) False
        return True

  CheckboxToggled bid _val
    | bid == aeBtnAOToggle -> do
        modifyIORef' (aeAOEnabled ae) not
        return True
    | bid >= 49961 && bid <= 49980 -> do
        let idx = fromIntegral ((bid - 49961) `div` 2)
        entries <- readIORef (aeAOEntries ae)
        if idx < length entries
          then do
            let (before, this:after) = splitAt idx entries
                toggled = this { aoEnabled = not (aoEnabled this) }
            writeIORef (aeAOEntries ae) (before ++ toggled : after)
            return True
          else return False

  -- AVB-2: the engine fires TabChanged with the *TabItem* id (not the TabBar id
  -- aeTabBarId, which is never emitted). Category tabs are emitted as
  -- aeTabBarId+1+idx (49911..49922 for the 12 categories), the AO "Animation"
  -- tab as aeAOTabId (49950 -> activeTab 12) and "Skin" as aeAOTabId+1
  -- (49951 -> activeTab 13). Map the clicked TabItem id back to the active index.
  TabChanged tid _tabIdx
    | tid >= aeTabBarId + 1 && tid <= aeTabBarId + fromIntegral (length allCategories) -> do
        writeIORef (aeActiveTab ae) (fromIntegral tid - fromIntegral aeTabBarId - 1)
        return True
    | tid == aeAOTabId -> do
        writeIORef (aeActiveTab ae) 12
        return True
    | tid == aeAOTabId + 1 -> do
        writeIORef (aeActiveTab ae) 13
        return True

  _ -> return False

-- | Simple deterministic "randomize" using a basic step from defaults.
randomizeParams :: AvatarEditorState -> IO ()
randomizeParams ae = do
  let randomized = Map.fromList
        [(vpId p, randomVal p) | p <- wireVisualParams]
  writeIORef (aeParamValues ae) randomized
  writeIORef (aeDirty ae) True
  where
    -- Pick a value between min and max using param ID as seed
    randomVal p =
      let mn = vpMinW p
          mx = vpMaxW p
          -- Use golden ratio-based quasi-random offset from default
          t = fracPart (fromIntegral (vpId p) * 0.6180339887)
      in mn + t * (mx - mn)
    fracPart x = x - fromIntegral (floor x :: Int)

-- ---------------------------------------------------------------------------
-- Parameter export
-- ---------------------------------------------------------------------------

-- | Get the current param values as a 253-byte array suitable for
-- AgentSetAppearance. Each byte encodes the param weight as
-- U8 = round((weight - min) / (max - min) * 255).
{-# INLINE aeGetModifiedParams #-}
aeGetModifiedParams :: AvatarEditorState -> IO [Word8]
aeGetModifiedParams ae = do
  vals <- readIORef (aeParamValues ae)
  let sorted = [p | p <- wireVisualParams]
      encode p =
        let w  = Map.findWithDefault (vpDefW p) (vpId p) vals
            mn = vpMinW p
            mx = vpMaxW p
            t  = if mx /= mn then (w - mn) / (mx - mn) else 0
            clamped = max 0 (min 1 t)
        in round (clamped * 255) :: Word8
  return (map encode sorted)

-- | Reset all params to their default values.
{-# INLINE aeResetToDefaults #-}
aeResetToDefaults :: AvatarEditorState -> IO ()
aeResetToDefaults ae = do
  let defaultMap = Map.fromList
        [(vpId p, vpDefW p) | p <- wireVisualParams]
  writeIORef (aeParamValues ae) defaultMap
  writeIORef (aeDirty ae) True

-- | Load param values from a 253-byte U8 array (e.g., from AvatarAppearance).
{-# INLINE aeSetFromBytes #-}
aeSetFromBytes :: AvatarEditorState -> [Word8] -> IO ()
aeSetFromBytes ae bytes = do
  let sorted = wireVisualParams
      paired = zip sorted (map Just bytes ++ repeat Nothing)
      decoded = Map.fromList
        [ (vpId p, decodeW p mu8) | (p, mu8) <- paired ]
  writeIORef (aeParamValues ae) decoded
  writeIORef (aeDirty ae) False
  where
    decodeW p Nothing  = vpDefW p
    decodeW p (Just u) =
      let mn = vpMinW p
          mx = vpMaxW p
      in mn + (fromIntegral u / 255.0) * (mx - mn)
