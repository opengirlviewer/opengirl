{-# LANGUAGE OverloadedStrings #-}
module Viewer.GUI.PeoplePanel
 (renderPeoplePanel,readPeopleFacts,viewportWindowRect,placeViewportWindow) where
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import LLCommon.UUID(uuidFromString,isNull)
import Viewer.GUI.PanelState
import Viewer.GUI.PanelContext
import Viewer.GUI.PeopleModel
import Viewer.GUI.PeopleSearch
import Viewer.GUI.Components(placeWindow)
import Viewer.GUI.StatusBar(statusScale,statusDockReserve)
import Viewer.UIFFI(getWorkAreaTop,getStatusHeight)
import Viewer.UITypes

{-# INLINE readPeopleFacts #-}
readPeopleFacts :: GUIState -> IO PeopleFacts
readPeopleFacts gs=do
 friends<-readIORef(gsFriends gs)
 nearby<-readIORef(gsNearby gs)
 nearbySelf<-readIORef(gsNearbyYouIdx gs)
 names<-readIORef(gsNameCache gs)
 muted<-readIORef(gsMuted gs)
 ours<-readIORef(gsOurAgentId gs)
 let ready=case uuidFromString ours of Just uid->not(isNull uid);_->False
 pure PeopleFacts
  {pfFriends=if ready then Just(Set.fromList(map (T.toLower.T.pack)(Map.keys friends))) else Nothing
  ,pfNearby=if ready && (not(null nearby)||nearbySelf>=0) then Just(Set.fromList(map (T.toLower.naUUID) nearby)) else Nothing
  ,pfNames=Map.fromList[(T.toLower(T.pack uid),T.pack name)|(uid,name)<-Map.toList names]
  ,pfBlocked=Set.map (T.toLower.T.pack) muted,pfOurAgent=if ready then Just(T.toLower(T.pack ours)) else Nothing,pfCanAct=ready}

-- Actual available band, including the measured wrapped status and bottom toolbar.
{-# INLINE viewportWindowRect #-}
viewportWindowRect :: Float -> Float -> Float -> Float -> Float -> Float
                   -> (Float,Float,Float,Float)
viewportWindowRect rawScale desiredW desiredH winW top bottom =
 let s=statusScale rawScale
     width=max 1(min(desiredW*s)(max 1(winW-40)))
     height=max 1(min(desiredH*s)(max 1(bottom-top-8)))
 in (max 0((winW-width)/2),max 0 top,width,height)

-- Like the existing dock geometry rule: force only when geometry changes, never
-- every frame. The user retains dragging/resizing while the viewport is stable.
{-# INLINE placeViewportWindow #-}
placeViewportWindow :: GUIState -> T.Text -> Float -> (Float,Float,Float,Float)
                    -> [UICmd] -> IO [UICmd]
placeViewportWindow gs name scale (x,y,w,h) commands=do
 let key=(statusScale scale,x,y,w,h)
 changed<-atomicModifyIORef' (gsUiViewportGeometry gs) $ \old ->
   (Map.insert name key old,Map.lookup name old/=Just key)
 let reset (BeginWindow label:rest)=BeginWindow label:SetScrollY 0:rest
     reset (BeginWindowClose wid label:rest)=BeginWindowClose wid label:SetScrollY 0:rest
     reset (one:rest)=one:reset rest
     reset []=[]
 pure(if changed then reset(placeWindow x y w h commands) else commands)

{-# INLINE renderPeoplePanel #-}
renderPeoplePanel :: GUIState -> PanelContext -> IO [UICmd]
renderPeoplePanel gs ctx=do
 scale<-readIORef(gsUiScale gs)
 facts<-readPeopleFacts gs
 top<-getWorkAreaTop
 measured<-getStatusHeight
 panels<-readIORef(gsPanelOpen gs)
 let s=statusScale scale
     visible=Map.findWithDefault False "StatsBar" panels && pfCanAct facts
     reserve=statusDockReserve visible s measured
     y=top+reserve+(if s>1.1 then 10 else 34)
     toolbar=if Map.findWithDefault False "Toolbar" panels
               then fromIntegral(ceiling(23*1.5*s)::Int) else 0
     rect=viewportWindowRect s 1040 680 (pcWinWidth ctx) y (pcWinHeight ctx-toolbar)
 detailW<-readIORef(gsPeopleDetailW gs)
 commands<-withPeopleSplitter detailW<$>renderPeopleSearchWith s facts(gsPeopleSearch gs)
 placeViewportWindow gs "PeopleSearch" s rect commands
