{-# LANGUAGE OverloadedStrings #-}
-- | Shared product geometry and semantic components. PIN_RENDER at submission.
module Viewer.GUI.Components
  ( kit, sharedWindow, placeWindow, searchToolbar, countedTabs, identityRow
  , detailIdentity, metadata, actionButton, componentText
  , choice, disabledButton, listHeading, resultsHeader, paging
  , primary, secondary, link, danger
  ) where
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word
import Viewer.UITypes

primary, secondary, link, danger :: Float
primary=0
secondary=1
link=2
danger=3

{-# INLINE kit #-}
kit :: KitOp -> UICmd
kit op = Kit op 0 "" 0 0 0

{-# INLINE sharedWindow #-}
sharedWindow :: Float -> UICmd -> [UICmd] -> [UICmd]
sharedWindow scale window body =
  [Kit KitStyleBegin 0 "" scale 0 0, window] ++ body ++ [EndWindow,kit KitStyleEnd]

{-# INLINE searchToolbar #-}
searchToolbar :: Word32 -> Text -> Word32 -> Word32 -> [UICmd]
-- The hint is not editor state; callers use the existing setInputBuf/getInputBuf path.
searchToolbar input hint filters submit =
  [ kit KitToolbarBegin
  , Kit KitSearchField input hint 200 0 0
  , SameLine, actionButton filters "Filters" secondary 94 40
  , SameLine, actionButton submit "Search" primary 86 40
  , kit KitToolbarEnd ]

{-# INLINE countedTabs #-}
countedTabs :: [(Word32,Text,Maybe Int,Bool)] -> [UICmd]
countedTabs tabs = [kit KitTabsBegin] ++ concatMap tab tabs ++ [kit KitTabsEnd]
 where
  tab (wid,label,count,selected) =
    [Kit KitTab wid (label <> maybe "" (\n -> "  " <> T.pack (show n)) count) (if selected then 1 else 0) 0 0]

{-# INLINE identityRow #-}
identityRow :: Word32 -> Text -> Text -> Text -> Maybe Bool -> Bool -> [UICmd]
identityRow wid name username initials online selected =
  [Kit KitRow wid name (if selected then 1 else 0) (maybe (-1) (\v -> if v then 1 else 0) online) 0
  ,Kit KitIdentityUsername 0 username 0 0 0
  ,Kit KitIdentityInitials 0 initials 0 0 0]

{-# INLINE detailIdentity #-}
detailIdentity :: Text -> Text -> Text -> Maybe Bool -> [UICmd]
detailIdentity name username initials online =
  [Kit KitDetailIdentity 0 name 0 (maybe (-1) (\v -> if v then 1 else 0) online) 0
  ,Kit KitIdentityUsername 0 username 0 0 0
  ,Kit KitIdentityInitials 0 initials 0 0 0]

{-# INLINE metadata #-}
metadata :: Text -> Text -> [UICmd]
metadata label value
 | T.null value = []
 | otherwise = [Kit KitMetaLabel 0 label 0 0 0] ++
     [Kit KitMetaValue 0 part 0 0 0 | part <- chunkForUI value]

{-# INLINE actionButton #-}
actionButton :: Word32 -> Text -> Float -> Float -> Float -> UICmd
actionButton wid label role width height = Kit KitButton wid label role width height

{-# INLINE componentText #-}
componentText :: Bool -> Text -> [UICmd]
componentText muted value =
  [Kit KitText 0 part (if muted then 1 else 0) 0 0 | part <- chunkForUI value]


{-# INLINE choice #-}
choice :: Word32 -> Text -> [(Int,Text,Bool)] -> [UICmd]
choice wid selected options =
 [Kit KitChoiceBegin wid selected 160 0 0] ++
 [Kit KitChoiceItem wid label (fromIntegral idx) (if active then 1 else 0) 0
 |(idx,label,active)<-options] ++ [kit KitChoiceEnd]

{-# INLINE disabledButton #-}
disabledButton :: Text -> Float -> Float -> UICmd
disabledButton label width height = Kit KitDisabledButton 0 label secondary width height

{-# INLINE listHeading #-}
listHeading :: Text -> Bool -> UICmd
listHeading label showStatus = Kit KitListHeading 0 label (if showStatus then 1 else -1) 0 0


-- | The count and sort share the tabs row at normal widths and wrap together when narrow.
{-# INLINE resultsHeader #-}
resultsHeader :: [(Word32,Text,Maybe Int,Bool)] -> Text -> Word32 -> Text -> [(Int,Text,Bool)] -> [UICmd]
resultsHeader tabs summary sortId preview options =
 [kit KitTabsBegin] ++
 [Kit KitTab wid (label <> maybe "" (\n -> "  " <> T.pack (show n)) count) (if active then 1 else 0) 0 0
 |(wid,label,count,active)<-tabs] ++
 [Kit KitHeaderMeta 0 summary 0 0 0,SameLine] ++ choice sortId preview options ++ [kit KitTabsEnd]


-- | Preserve the component style and stable native close identity when docking.
{-# INLINE placeWindow #-}
placeWindow :: Float -> Float -> Float -> Float -> [UICmd] -> [UICmd]
placeWindow x y width height commands =
 let stripped=filter (not . placement) commands
     (styles,body)=span sharedStyle stripped
     position=SetWindowPosAlways x y
     size=SetWindowSizeAlways width height
 in styles ++ case body of
     window@(BeginWindow _):rest -> position:size:window:rest
     window@(BeginWindowClose _ _):rest -> position:size:window:rest
     -- On Air leads with its native font-sized default, which keeps an earlier pos/size
     -- (ui_components.h KitBroadcastWindowSize), so the dock rect goes ahead of it
     -- (6c run 1020_1636: the TR drop was dropped here and stayed at the FloatWindow cascade).
     kit@(Kit KitBroadcastWindowSize _ _ _ _ _):window@(BeginWindow _):rest -> position:size:kit:window:rest
     kit@(Kit KitBroadcastWindowSize _ _ _ _ _):window@(BeginWindowClose _ _):rest -> position:size:kit:window:rest
     _ -> body
 where
  sharedStyle (Kit KitStyleBegin _ _ _ _ _)=True
  sharedStyle _=False
  placement (SetWindowPos _ _)=True
  placement (SetWindowSize _ _)=True
  placement (SetWindowPosAlways _ _)=True
  placement (SetWindowSizeAlways _ _)=True
  -- An on-open size would pull a docked window out of its slot rect every time it opens.
  placement (SetWindowSizeOnAppearance _ _)=True
  -- A minimum larger than the quadrant would push the window past its slot rect (S3, 2026-11-04).
  placement (SetWindowMinSize _ _)=True
  placement _=False


{-# INLINE paging #-}
paging :: Word32 -> Word32 -> Text -> Bool -> Bool -> [UICmd]
paging previous next caption hasPrevious hasNext =
 [Kit KitPagerBegin 0 caption 0 0 0,SameLine
 ,if hasPrevious then actionButton previous "<" secondary 28 28 else disabledButton "<" 28 28
 ,SameLine
 ,if hasNext then actionButton next ">" secondary 28 28 else disabledButton ">" 28 28]
