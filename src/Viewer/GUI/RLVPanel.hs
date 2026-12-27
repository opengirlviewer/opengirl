{-# LANGUAGE OverloadedStrings #-}
-- | RLV Status Panel — displays active RLV restrictions with source objects,
-- allows clearing restrictions, toggling RLV on/off, and shows exception lists.
module Viewer.GUI.RLVPanel
  ( renderRLVPanel
  , processRLVEvents
  , rlvPanelToggleId
    -- * Button IDs for event routing
  , rlvClearAllBtnId
  , rlvToggleEnabledBtnId
  , rlvClearSourceBtnBase
  ) where

import Data.IORef
import Data.Word (Word32)
import Data.Text (Text)
import qualified Data.Text as T
import Control.Monad (forM_)
import Data.List (nub, partition)

import Viewer.UITypes
import Viewer.Config (ViewerConfig(..), PrivacyConfig(..), CrashConsent(..))
import Viewer.ConfigOwner (getConfigOwner, configUpdate)
import Viewer.GUI.PanelSpec (panelWindowCommand)
import Viewer.RLVState
import qualified Viewer.GUI.WidgetIds as W

-- | Panel toggle checkbox ID (must not conflict with other panels).
{-# INLINE rlvPanelToggleId #-}
rlvPanelToggleId :: Word32
rlvPanelToggleId = 2036

-- | Button ID for "Clear All Restrictions". B1 §10.1: relocated 9100 -> 33001
-- (WidgetIds.rlvClearAll) to stop the cross-fire into the Groups-chat handler.
{-# INLINE rlvClearAllBtnId #-}
rlvClearAllBtnId :: Word32
rlvClearAllBtnId = fromIntegral W.rlvClearAll

-- | Button ID for "Toggle RLV Enabled". B1 §10.1: relocated 9101 -> 33000
-- (WidgetIds.rlvToggle).
{-# INLINE rlvToggleEnabledBtnId #-}
rlvToggleEnabledBtnId :: Word32
rlvToggleEnabledBtnId = fromIntegral W.rlvToggle

-- | Base button ID for per-source "Clear" buttons.
-- Actual ID = base + index (supports up to 100 sources).
-- B1 §10.1: relocated 9200 -> 33100 (WidgetIds.rlvClearSourceBase) to stop the
-- cross-fire into the Nearby-avatar-IM handler (9200-9299).
{-# INLINE rlvClearSourceBtnBase #-}
rlvClearSourceBtnBase :: Word32
rlvClearSourceBtnBase = fromIntegral W.rlvClearSourceBase

-- | Render the RLV Status panel.
-- Shows:
--   1. RLV enabled/disabled toggle
--   2. Active restriction count
--   3. List of restrictions grouped by source object
--   4. Exception list
--   5. Clear-all button
{-# INLINE renderRLVPanel #-}
renderRLVPanel :: RLVStateData -> IO [UICmd]
renderRLVPanel st = do
  enabled     <- readIORef (rlvEnabled st)
  restrictions <- rlvGetRestrictions st
  exceptions  <- rlvGetExceptions st
  sources     <- rlvGetSourceObjects st

  let -- [RLV-PANEL] a rule this viewer only stores is not an active restriction: it is counted and listed apart
      (applied, asked)  = partition (rlvIsApplied . fst) restrictions
      count             = sum . map (length . snd)
      totalRestrictions = count restrictions
      totalExceptions   = length exceptions

  return $
    -- S3 (2026-11-04): a declared size (it had none) + a 0.75x minimum, so a narrow size the layout
    -- file already saved grows and a wider one stands (same rule as Panels.hs renderFriends).
    [ SetWindowSize 380 360, SetWindowMinSize 285 270
    , panelWindowCommand "RLV"
    -- Header
    , ColorText "Restrained Love Viewer" 1.0 0.6 0.8
    , Separator
    -- Enable/disable toggle
    , Checkbox rlvToggleEnabledBtnId "RLV Enabled" enabled
    , SameLine
    , if enabled
      then ColorText "ACTIVE" 0.2 1.0 0.2
      else ColorText "DISABLED" 1.0 0.3 0.3
    , Separator
    ]
    ++
    -- Summary
    [ UIText $ "Active restrictions: " <> T.pack (show (count applied)) ]
    ++
    [ UIText $ "Asked for, not applied: " <> T.pack (show (count asked)) | not (null asked) ]
    ++
    [ UIText $ "Exceptions: " <> T.pack (show totalExceptions)
    , UIText $ "Source objects: " <> T.pack (show (length sources))
    , Separator
    ]
    ++
    -- Restrictions by command
    (if null applied
     then [ColorText "No active restrictions" 0.5 0.5 0.5]
     else
       [ ColorText "Active Restrictions" 0.8 0.8 1.0 ]
       ++ concatMap renderRestrictionGroup (concatMap keyGroups applied)
    )
    ++
    (if null asked
     then []
     else
       [ ColorText "Asked For, Not Applied" 0.7 0.7 0.7 ]
       ++ concatMap renderRestrictionGroup (concatMap keyGroups asked)
    )
    ++
    [ Separator ]
    ++
    -- Source objects with per-source clear buttons
    (if null sources
     then []
     else
       [ ColorText "Source Objects" 0.8 1.0 0.8 ]
       ++ concatMap (renderSource restrictions) (zip [0..] sources)
    )
    ++
    [ Separator ]
    ++
    -- Exceptions
    (if null exceptions
     then []
     else
       [ ColorText "Exceptions" 1.0 1.0 0.6 ]
       ++ map renderException exceptions
       ++ [ Separator ]
    )
    ++
    -- Clear all button
    (if totalRestrictions > 0
     then [ Button rlvClearAllBtnId "Clear All Restrictions" ]
     else []
    )
    ++
    [ EndWindow ]

-- | B1 §10.1: RLV panel consumer (dead -> live). The panel previously had NO
-- dispatcher; its buttons (now relocated to the 33000 band) are consumed here —
-- toggle RLV on/off, clear all restrictions, or clear restrictions from one
-- source object. The per-source idx maps to its source UUID via the same
-- deterministic rlvGetSourceObjects list the render used this frame.
{-# INLINE processRLVEvents #-}
processRLVEvents :: RLVStateData -> [UIEvent] -> IO ()
processRLVEvents st events = do
  sources <- rlvGetSourceObjects st
  forM_ events $ \ev -> case ev of
    -- [TPV-FIX2 item 4] (TPV 2.j) The toggle IS the person's answer to "Turn on RLV?": it is saved
    -- (privacy.rlv), so the next start begins where they left it (Viewer.GUI.FirstRunConsent).
    CheckboxToggled bid newVal
      | bid == rlvToggleEnabledBtnId -> do
          writeIORef (rlvEnabled st) newVal
          o <- getConfigOwner
          let answer = if newVal then ConsentAllowed else ConsentDeclined
          configUpdate o (\cfg -> cfg { vcPrivacy = (vcPrivacy cfg) { pcRlv = answer } })
          putStrLn ("[RLV] answer=" ++ show answer ++ " (user, RLV Status panel)")
    ButtonClicked bid
      | bid == rlvClearAllBtnId -> rlvClearAllRestrictions st
      | bid >= rlvClearSourceBtnBase && bid < rlvClearSourceBtnBase + 100 ->
          case drop (fromIntegral (bid - rlvClearSourceBtnBase)) sources of
            ((uuid, _) : _) -> rlvClearRestrictionsFrom st uuid
            []              -> pure ()
    _ -> pure ()

-- | Split one command's restrictions by shown key ("name" or "name:option"), so
-- @detach:spine=n and @detach:skull=n are listed as two rows. First-seen order.
keyGroups :: (Text, [RLVRestriction]) -> [(Text, Text, [RLVRestriction])]
keyGroups (cmd, rs) =
  [ (cmd, k, [ r | r <- rs, rlvRestrictionKey r == k ]) | k <- nub (map rlvRestrictionKey rs) ]

-- | Render a group of restrictions for a single (command, option). [RLV-PANEL] Plain lines, as in 'renderSource': these were
-- trees, and TreePop closed one that the user had never opened (ImGui's error box over the window).
renderRestrictionGroup :: (Text, Text, [RLVRestriction]) -> [UICmd]
renderRestrictionGroup (cmd, key, rs) =
  let desc = rlvCommandDesc cmd
      sourceCount = length rs
      sourceList = T.intercalate ", " (map (truncateName . rrSourceName) rs)
  in [ UIText (key <> " (" <> T.pack (show sourceCount) <> ")")
     , UIText $ "  " <> desc
     , ColorText ("  Sources: " <> sourceList) 0.7 0.7 0.7
     ]

-- | Render a source object entry with clear button.
renderSource :: [(Text, [RLVRestriction])] -> (Int, (Text, Text)) -> [UICmd]
renderSource restrictions (idx, (uuid, name)) =
  let cmds = [ rlvRestrictionKey r | (_, rs) <- restrictions, r <- rs, rrSourceUUID r == uuid ]
      cmdList = T.intercalate ", " cmds
      btnId = rlvClearSourceBtnBase + fromIntegral idx
      displayName = if T.null name then truncateUUID uuid else name
  in [ UIText displayName
     , ColorText ("  UUID: " <> truncateUUID uuid) 0.6 0.6 0.6
     , UIText $ "  Commands: " <> cmdList
     , Button btnId ("Clear##src" <> T.pack (show idx))
     ]

-- | Render a single exception entry.
renderException :: RLVException -> UICmd
renderException e =
  UIText $ "  " <> reCommand e <> " -> " <> truncateUUID (reOption e)
    <> " (from " <> truncateUUID (reSourceUUID e) <> ")"

-- | What a held rule does, in a few words. [RLV-PANEL] A rule this viewer does not apply ('rlvRules') says so,
-- whatever its name: until 12-22 the panel told the user "Teleport by location blocked" while it was not. Its
-- own words below wait for the day it is applied.
rlvCommandDesc :: Text -> Text
rlvCommandDesc cmd | not (rlvIsApplied cmd) = "Asked for by an object, not applied in this version"
rlvCommandDesc "sit"        = "Sitting down blocked"
rlvCommandDesc "detach"     = "Taking off blocked"
rlvCommandDesc "tploc"      = "Teleport by location blocked"
rlvCommandDesc "tplure"     = "Teleport lures blocked"
rlvCommandDesc "tplm"       = "Teleport to landmark blocked"
rlvCommandDesc "chatshout"  = "Shouting blocked"
rlvCommandDesc "chatnormal" = "Normal chat blocked"
rlvCommandDesc "chatwhisper" = "Whispering blocked"
rlvCommandDesc "sendim"     = "Sending IMs blocked"
rlvCommandDesc "recvim"     = "Receiving IMs blocked"
rlvCommandDesc "shownames"  = "Avatar names hidden"
rlvCommandDesc "showloc"    = "Location hidden"
rlvCommandDesc "sittp"      = "Sit-TP blocked"
rlvCommandDesc "unsit"      = "Standing blocked"
rlvCommandDesc "fartouch"   = "Touch range limited"
rlvCommandDesc "showinv"    = "Inventory hidden"
rlvCommandDesc "fly"        = "Flying blocked"
rlvCommandDesc "sendchat"   = "All chat blocked"
rlvCommandDesc "recvchat"   = "Receiving chat blocked"
rlvCommandDesc "edit"       = "Editing blocked"
rlvCommandDesc "rez"        = "Rezzing blocked"
rlvCommandDesc "showworldmap" = "World map blocked"
rlvCommandDesc "showminimap"  = "Minimap blocked"
rlvCommandDesc "addattach"  = "Adding attachments blocked"
rlvCommandDesc "remattach"  = "Removing attachments blocked"
rlvCommandDesc "addoutfit"  = "Adding clothes blocked"
rlvCommandDesc "remoutfit"  = "Removing clothes blocked"
rlvCommandDesc cmd          = "Restricted: " <> cmd

-- | Truncate a UUID for display (first 8 chars + "...").
truncateUUID :: Text -> Text
truncateUUID t
  | T.length t > 12 = T.take 8 t <> "..."
  | otherwise = t

-- | Truncate a name for display.
truncateName :: Text -> Text
truncateName t
  | T.null t  = "(unknown)"
  | T.length t > 24 = T.take 21 t <> "..."
  | otherwise = t
