{-# LANGUAGE OverloadedStrings #-}
module Main where
import qualified OpenGirl.Env
import Control.Monad (unless)
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import Viewer.UITypes
import Viewer.GUI.Components
import qualified Viewer.GUI.PanelSpec as PanelSpec

check :: Bool -> String -> IO ()
check ok message=unless ok (error message)

-- placeWindow as shipped at lanedjcap-75b612ac: the NEG control for the On Air dock rule below.
legacyPlaceWindow :: Float -> Float -> Float -> Float -> [UICmd] -> [UICmd]
legacyPlaceWindow x y width height commands =
 let stripped=filter (not . placement) commands
     (styles,body)=span sharedStyle stripped
     position=SetWindowPosAlways x y
     size=SetWindowSizeAlways width height
 in styles ++ case body of
     window@(BeginWindow _):rest -> position:size:window:rest
     window@(BeginWindowClose _ _):rest -> position:size:window:rest
     _ -> body
 where
  sharedStyle (Kit KitStyleBegin _ _ _ _ _)=True
  sharedStyle _=False
  placement (SetWindowPos _ _)=True
  placement (SetWindowSize _ _)=True
  placement (SetWindowPosAlways _ _)=True
  placement (SetWindowSizeAlways _ _)=True
  placement _=False

main :: IO ()
main=do
 OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
 let view=sharedWindow 2 (BeginWindowClose 2016 "People Search##hs") []
     placed=placeWindow 0 40 720 380 view
 check (case placed of
          Kit KitStyleBegin _ _ _ _ _:SetWindowPosAlways _ _:SetWindowSizeAlways _ _:BeginWindowClose 2016 _:_->True
          _->False) "shared style preserves actual dock placement and close identity"
 -- 6c run 1020_1636: On Air (renderDJPanel) leads with Kit KitBroadcastWindowSize, which keeps an EARLIER pos/size,
 -- so the dock rect must come ahead of the Kit AND the window; the old rule dropped it (window kept the cascade).
 -- placeWindow is applyDock's only placement step; Panels itself links the renderer FFI, which this pure exe cannot.
 let djKit=Kit KitBroadcastWindowSize 0 "" 1.0 1136 642
     djHeader=PanelSpec.panelWindowCommand "DJ"
     djList=[djKit,djHeader,TabBarBegin 9480 "##dj_tabs",EndWindow]
     -- the 1x TR quadrant that run logged: [Dock] DJ -> DockTR rect=(436,65,1136,336)px
     (dx,dy,dw,dh)=(436,65,700,271)::(Float,Float,Float,Float)
     djPinned cmds=take 4 cmds==[SetWindowPosAlways dx dy,SetWindowSizeAlways dw dh,djKit,djHeader]
 check (djPinned (placeWindow dx dy dw dh djList)) "On Air dock rect lands ahead of its Kit size and its window"
 check (djPinned (placeWindow dx dy dw dh (SetWindowSize 9 9:djList))) "a stray On Air size command is stripped"
 check (not (djPinned (legacyPlaceWindow dx dy dw dh djList))) "NEGCTL fires: the old placeWindow drops the On Air dock rect"
 check (legacyPlaceWindow dx dy dw dh djList==djList) "NEGCTL is the 1636 defect: the old rule returned the list unpinned"
 -- Every BeginWindow-led panel, and anything without a window, comes out exactly as before.
 let docked=[[SetWindowPos 9 9,SetWindowSize 9 9,PanelSpec.panelWindowCommand (PanelSpec.canonicalName s),EndWindow]
            |s<-PanelSpec.dockablePanelSpecs]
     others=[view,[BeginWindow "Chat##hs",EndWindow],[EndWindow],[],[djKit,EndWindow]]
 check (not (null docked)) "dockable panel specs are present"
 check (and [placeWindow 1 2 3 4 c==legacyPlaceWindow 1 2 3 4 c|c<-docked++others]) "BeginWindow-led placement is unchanged"
 -- The Notifications history declares an on-open 440x300; docked, that would pull it out of its slot on every open.
 let notifHeader=PanelSpec.panelWindowCommand "Notifications"
     onOpen=[SetWindowPos 9 9,SetWindowSize 440 300,SetWindowSizeOnAppearance 440 300,notifHeader,EndWindow]
 check (placeWindow 1 2 3 4 onOpen==[SetWindowPosAlways 1 2,SetWindowSizeAlways 3 4,notifHeader,EndWindow])
   "a docked list loses its on-open size"
 check (SetWindowSizeOnAppearance 440 300 `elem` legacyPlaceWindow 1 2 3 4 onOpen) "NEGCTL fires: the old placeWindow keeps the on-open size"
 putStrLn ("PASS On Air dock placement: rect ahead of Kit+window (NEGCTL old rule unpinned), "
           ++ show (length docked) ++ " BeginWindow-led panels unchanged, on-open size stripped (NEGCTL kept)")
 -- S3 (2026-11-04): a minimum larger than the quadrant would push a docked window past its slot rect.
 let friendsHeader=PanelSpec.panelWindowCommand "Friends"
     withMin=[SetWindowPos 9 9,SetWindowSize 360 420,SetWindowMinSize 270 315,friendsHeader,EndWindow]
 check (placeWindow 1 2 3 4 withMin==[SetWindowPosAlways 1 2,SetWindowSizeAlways 3 4,friendsHeader,EndWindow])
   "a docked list loses its minimum size"
 check (SetWindowMinSize 270 315 `elem` legacyPlaceWindow 1 2 3 4 withMin) "NEGCTL fires: the old placeWindow keeps the minimum size"
 -- The engine reads mode 3 of the size opcode as the minimum; 2 (on-open) would take it as a size.
 check (case cmdToRaw (SetWindowMinSize 270 315) of
          UICmdRaw t i (w,h,mode,_) _ -> t==uiSetWindowSize && i==0 && (w,h,mode)==(270,315,3)) "minimum size is size-opcode mode 3"
 putStrLn "PASS S3 minimum size: stripped from a docked list (NEGCTL kept), wire = size opcode mode 3"
 let row=identityRow 31107 "A real name" "real.name" "AR" (Just True) False
     raw=map cmdToRaw row
 check (map crId raw==[31107,0,0]) "only the identity row owns the interaction ID"
 check (all ((==58).crType) raw) "components use the explicit C wire opcode"
 check (length [()|Kit KitRow _ _ _ _ _<-row]==1) "one resident has one row interaction"
 let unicode=T.replicate 100 "語"
     payload=crText(cmdToRaw(Kit KitRow 31100 unicode 0 1 0))
 check (B.length payload<=127) "fixed FFI text budget respected"
 check (case E.decodeUtf8' payload of Right _->True;_->False) "UTF-8 names are never split mid-codepoint"
 let labels=componentText True (T.replicate 200 "語")
 check (T.concat [t|Kit KitText _ t _ _ _<-labels]==T.replicate 200 "語") "long detail text survives chunking without loss"
 let unknown=identityRow 31109 "Unknown" "" "U" Nothing False
 check (case unknown of Kit KitRow _ _ _ online _:_->online==(-1);_->False) "unknown presence has a distinct wire value, never offline"
 let page=paging 31400 31401 "1-7 received" False True
 check ([wid|Kit KitButton wid _ _ _ _<-page]==[31401]) "unavailable previous page owns no action"
 let empty=metadata "Born" ""
 check (null empty) "unknown metadata is absent"
 let tabs=countedTabs [(31030,"All",Just 7,True),(31031,"Online",Just 2,False),(31032,"Friends",Nothing,False)]
 check ([t|Kit KitTab _ t _ _ _<-tabs]==["All  7","Online  2","Friends"]) "actual counts are preserved and unknown count is omitted"
 check (fromEnum KitStatusSeparator==31) "append-only wire enum remains aligned with native header"
 check (fromEnum KitShapeSlider==66) "the shape slider row is op 66, as in engine/ui_components.h"
 putStrLn "PASS shared components: UTF-8, wire encoding, interaction ownership, omission, counts"
