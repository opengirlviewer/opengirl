{-# LANGUAGE OverloadedStrings #-}
-- | People Search view built from the frozen shared components. Protocol Low36.
module Viewer.GUI.PeopleSearch
 (PeopleSearchState(..),PeopleSearchResult(..),newPeopleSearchState
 ,renderPeopleSearch,renderPeopleSearchWith,syncPeopleLegacy,renderPeopleView
 ,peopleSplitterId,peopleDetailDrag,withPeopleSplitter) where
import Data.IORef
import Data.Word
import Data.Text(Text)
import qualified Data.Text as T
import Data.Foldable(toList)
import Data.Sequence(Seq)
import qualified Data.Sequence as Seq
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe(fromMaybe)
import Data.Time(getCurrentTime)
import Viewer.UITypes
import Viewer.GUI.Components
import Viewer.GUI.PanelSpec(panelWindowCommand)
import Viewer.GUI.PeopleModel
import qualified Viewer.GUI.WidgetIds as W

data PeopleSearchState=PeopleSearchState
 { pssSearchText :: !(IORef Text), pssResults :: !(IORef(Seq PeopleSearchResult))
 , pssSearching :: !(IORef Bool), pssPageOffset :: !(IORef Int)
 , pssSelectedIdx :: !(IORef(Maybe Int))
 , pssModel :: !(IORef PeopleModel), pssLegacyQuery :: !(IORef(Maybe Text))
 }
{-# INLINE newPeopleSearchState #-}
newPeopleSearchState :: IO PeopleSearchState
newPeopleSearchState=PeopleSearchState <$> newIORef "" <*> newIORef Seq.empty <*> newIORef False
 <*> newIORef 0 <*> newIORef Nothing <*> newIORef emptyPeopleModel <*> newIORef Nothing

-- Existing Unified Search shares the transport. Its old100-ID presentation is
-- capped to100 entries so a101st row cannot alias its paging control. Dedicated
-- People displays every received record using its disjoint exact-ID registry.
{-# INLINE syncPeopleLegacy #-}
syncPeopleLegacy :: PeopleSearchState -> IO ()
syncPeopleLegacy state=do
 now<-getCurrentTime
 model<-atomicModifyIORef' (pssModel state) (\old -> let current=expirePeopleQuery now old in(current,current))
 previous<-readIORef(pssLegacyQuery state)
 writeIORef(pssSearchText state)(pmQueryText model)
 writeIORef(pssPageOffset state)(pmOffset model)
 writeIORef(pssSearching state)(pmBusy model)
 writeIORef(pssResults state)(Seq.fromList(take 100
  [row|uid<-toList(pmOrder model),Just row<-[Map.lookup uid(pmRows model)]]))
 if previous/=pmQueryID model then writeIORef(pssSelectedIdx state) Nothing else pure()
 writeIORef(pssLegacyQuery state)(pmQueryID model)

{-# INLINE renderPeopleSearch #-}
renderPeopleSearch :: PeopleSearchState -> IO [UICmd]
renderPeopleSearch=renderPeopleSearchWith 1 emptyPeopleFacts

{-# INLINE renderPeopleSearchWith #-}
renderPeopleSearchWith :: Float -> PeopleFacts -> PeopleSearchState -> IO [UICmd]
renderPeopleSearchWith scale facts state=do
 now<-getCurrentTime
 commands<-atomicModifyIORef' (pssModel state) $ \old ->
  let expired=expirePeopleQuery now old
      (model,view)=preparePeopleView facts expired
  in (model,renderPeopleView scale facts model view)
 syncPeopleLegacy state
 pure commands

-- | G4 (owner 12-13): a draggable bar between the People list and its detail pane, so the list can be
-- widened for long names. The engine kit draws it when KitBodyBegin carries a splitter id (its f[1] =
-- the DETAIL width in scale-1 px; the list takes the rest, so the bar stays inside the body) and sends
-- the drag as scale-1 px. The pure view keeps its frozen wire; the panel adds the bar on top of it.
-- PIN class: PIN_RENDER (view transform + render-thread event handler).
peopleSplitterId :: Word32
peopleSplitterId = 16271

{-# INLINE peopleSplitterId #-}
{-# INLINE peopleDetailDrag #-}
-- | New detail width after a drag of @delta@ scale-1 px (drag right = a narrower detail = a wider list).
peopleDetailDrag :: Float -> Float -> Float
peopleDetailDrag delta detailW
 | isNaN delta || isInfinite delta = clampD detailW
 | otherwise = clampD (detailW - delta)
 where clampD = max 200 . min 1600

{-# INLINE withPeopleSplitter #-}
-- | Put the splitter id + the detail width on the view's KitBodyBegin (the kit's own clamp keeps
-- both panes at least 200 px wide).
withPeopleSplitter :: Float -> [UICmd] -> [UICmd]
withPeopleSplitter detailW = map go
 where
  go (Kit KitBodyBegin _ t _ f2 f3) = Kit KitBodyBegin peopleSplitterId t (peopleDetailDrag 0 detailW) f2 f3
  go c = c

{-# INLINE renderPeopleView #-}
renderPeopleView :: Float -> PeopleFacts -> PeopleModel -> PeopleView -> [UICmd]
renderPeopleView scale facts model view=
 [SetWindowPos 200 80,SetWindowSize (1040*scale) (680*scale)] ++
 sharedWindow scale (panelWindowCommand "PeopleSearch") (
  map searchAvailability (searchToolbar (fromIntegral W.psSearchText) "Search people" 31020 (fromIntegral W.psSearch))
  ++ filterControls
  ++ resultsHeader [(31030+fromIntegral(fromEnum tab),tabName tab,count,tab==pmTab model)|(tab,count)<-pvCounts view]
       summary 31040 (sortName(pmSort model)) [(fromEnum order,sortName order,order==pmSort model)|order<-[minBound..maxBound]]
  ++ [Tooltip "Counts apply to this received page and your filters. The directory does not provide a total."]
  ++ maybe [] (\message->[ColorText message 1 0.25 0.25]) (pmError model)
  ++ [kit KitBodyBegin,kit KitListBegin,listHeading "Name" True]
  ++ listBody
  ++ [kit KitListEnd,kit KitDetailBegin]
  ++ detail
  ++ [kit KitDetailEnd,kit KitBodyEnd,kit KitFooterBegin]
  ++ [Kit KitFooterLabel 0 selectedCaption 0 0 0]
  ++ paging (fromMaybe 0(pvPrevious view))(fromMaybe 0(pvNext view)) pageCaption
       (pvPrevious view/=Nothing)(pvNext view/=Nothing)
  ++ [Tooltip "Next requests another 100-row offset; it is not a known directory total.",kit KitFooterEnd])
 where
  searchAvailability (Kit KitButton wid text role width height)
   | wid==fromIntegral W.psSearch && not(pfCanAct facts)=Kit KitDisabledButton 0 text role width height
  searchAvailability command=command
  filterControls
   | not(pmFiltersOpen model)=[]
   | otherwise=[Checkbox 31021 "Exact name" (pmExactName model),SameLine
               ,Checkbox 31022 "Hide blocked" (pmHideBlocked model)]
  summary
   | pmBusy model="Searching..."
   | pmQueryID model==Nothing="Search by name"
   | not(pmHasReply model)="No reply yet"
   | pvShown view==pvReceived view=T.pack(show(pvReceived view))<>" received"
   | otherwise=T.pack(show(pvShown view))<>" shown / "<>T.pack(show(pvReceived view))<>" received"
  listBody
   | pmBusy model=componentText True "Searching the directory..."
   | pmQueryID model==Nothing=componentText True "Enter a name, then Search."
   | not(pvAvailable view)=componentText True "This information is not available."
   | null(pvRows view)&&pmHasReply model=componentText True "No people match this page and filter."
   | otherwise=concat
      [identityRow wid (peopleName facts row)(peopleUsername row)(peopleInitials(peopleName facts row))
        (Just(psrOnline row))(pmSelected model==Just(psrAgentID row))
      |(wid,row)<-pvRows view]
  selectedCaption=maybe "No person selected" (("Selected: "<>).peopleName facts)(pvSelected view)
  pageCaption=case pmQueryID model of
   Nothing -> ""
   Just _ -> "Page "<>T.pack(show(pmOffset model `div` 100+1))
  detail=case pvSelected view of
   Nothing -> componentText True "Select a person to see details."
   Just row ->
    detailIdentity (peopleName facts row)(peopleUsername row)(peopleInitials(peopleName facts row))(Just(psrOnline row))
    ++ [Separator]
    ++ metadata "Status" (if psrOnline row then "Online" else "Offline")
    ++ [Tooltip "Presence reported by the most recent directory reply."]
    ++ case Map.lookup(psrAgentID row)(pmProfiles model) of
      Nothing -> componentText True "View profile to load more details." ++ actions row
      Just profile -> metadata "Born" (ppBorn profile) ++
       (if T.null(ppAbout profile) then [] else componentText True(ppAbout profile)) ++ actions row
  action actionKind label role width height=
    case lookup actionKind(pvActions view) of
     Just wid->[actionButton wid label role width height]
     Nothing->[]
  actions row
   | not(pfCanAct facts)=[]
   | otherwise=
     let im=action OpenPersonIM "IM" secondary (-0.5) 36
         add=action FriendPerson "Add Friend" secondary (-1) 36
         social=if null im then [] else im++[SameLine]++
          (if null add then [disabledButton (if maybe False (Set.member(psrAgentID row)) (pfFriends facts) then "Friends" else "Add Friend") (-1) 36] else add)
         links=action TeleportPerson "Offer teleport" link 0 28
             ++ action OpenPersonPay "Pay" link 0 28
             ++ action BlockPerson "Block" danger 0 28
             ++ action UnblockPerson "Unblock" danger 0 28
     in [kit KitActionsBegin] ++ action ViewPersonProfile "View Profile" primary (-1) 36
       ++ social ++ addSameLines links
  addSameLines []=[]
  addSameLines [one]=[one]
  addSameLines(one:rest)=one:SameLine:addSameLines rest
  tabName PeopleAll="All"
  tabName PeopleOnline="Online"
  tabName PeopleFriends="Friends"
  tabName PeopleNearby="Nearby"
  sortName PeopleServerOrder="Server order"
  sortName PeopleNameAsc="Name A-Z"
  sortName PeopleNameDesc="Name Z-A"
  sortName PeopleOnlineFirst="Online first"
