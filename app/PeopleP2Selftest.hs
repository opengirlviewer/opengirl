{-# LANGUAGE OverloadedStrings #-}
module Main where
import qualified OpenGirl.Env
import Control.Monad(unless,forM_,void)
import Control.Exception(bracket_)
import System.Directory(getTemporaryDirectory,createDirectory,removeDirectoryRecursive,withCurrentDirectory)
import System.FilePath((</>))
import qualified Data.Sequence as Seq
import qualified Viewer.GUI.EventHandlers as EH
import qualified Viewer.GUI.PanelState as GS
import qualified Viewer.GUI.PanelSpec as PanelSpec
import qualified Viewer.UIFFI as UI
import Data.IORef
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List(nub,find)
import Data.Maybe(fromJust)
import Data.Time(getCurrentTime,addUTCTime)
import Numeric(showHex)
import LLCommon.UUID(LLUUID(..),uuidFromString,uuidToString,isNull,generateUUID)
import Viewer.PeopleProtocol
import Viewer.GUI.PeopleModel
import Viewer.GUI.PeopleSearch
import Viewer.GUI.PeoplePanel(readPeopleFacts,viewportWindowRect,placeViewportWindow)
import Viewer.GUI.PeopleController
import Viewer.UITypes
import qualified Viewer.GUI.WidgetIds as W

check :: String -> Bool -> IO ()
check why ok=unless ok(error why)
right :: Show a => Either a b -> b
right (Right x)=x
right (Left e)=error(show e)
uid :: Int -> T.Text
uid n="00000000-0000-4000-8000-"<>T.pack(replicate(12-length hex)'0'++hex)
 where hex=showHex n ""
uuid :: T.Text -> LLUUID
uuid=fromJust.uuidFromString.T.unpack
row :: Int -> PeopleSearchResult
row n=PeopleSearchResult(uid n)("Name"<>T.pack(show n)) "Example" (even n)
var :: BS.ByteString -> BS.ByteString
var bytes=BS.cons(fromIntegral(BS.length bytes+1))(BS.snoc bytes 0)
wireRow :: PeopleSearchResult -> BS.ByteString
wireRow r=uuidBytes(uuid(psrAgentID r))<>var(TE.encodeUtf8(psrFirstName r))<>
 var(TE.encodeUtf8(psrLastName r))<>var ""<>
 BS.pack[if psrOnline r then 1 else 0,7,0,0,0]
packet :: T.Text -> T.Text -> [PeopleSearchResult] -> BS.ByteString
packet owner query rows=uuidBytes(uuid owner)<>uuidBytes(uuid query)<>
 BS.singleton(fromIntegral(length rows))<>BS.concat(map wireRow rows)
rowID :: T.Text -> PeopleView -> Word
rowID wanted view=fromIntegral(fst(fromJust(find((==wanted).psrAgentID.snd)(pvRows view))))
actionID kind view=fromJust(lookup kind(pvActions view))
texts :: [UICmd] -> [T.Text]
texts commands=[text|Kit _ _ text _ _ _<-commands]

main :: IO ()
main=do
 OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
 now<-getCurrentTime
 let q1=uid 10001;q2=uid 10002;owner=uid 9999
 check "254-byte ASCII query accepted" (fmap T.length(validatePeopleQuery(T.replicate 254 "a"))==Right 254)
 check "255-byte ASCII query rejected" (case validatePeopleQuery(T.replicate 255 "a") of Left _->True;_->False)
 let unicode=T.replicate 84 "界"<>"ab"
 check "254-byte Unicode query accepted without splitting" (validatePeopleQuery unicode==Right unicode)
 check "255-byte Unicode query rejected" (case validatePeopleQuery(T.replicate 85 "界") of Left _->True;_->False)
 check "embedded null rejected" (case validatePeopleQuery "ab\0cd" of Left _->True;_->False)
 check "query trim explicit" (validatePeopleQuery "  Aurora  "==Right "Aurora")
 let encoded=right(encodePeopleQueryBytes unicode)
 check "Var1 payload including terminator fits255" (BS.length encoded==255&&BS.last encoded==0)
 let unicodeRow=PeopleSearchResult(uid 3) "Zoë" "Resident" True
     packetRows=[row 1,row 2,unicodeRow]
     raw=packet owner q1 packetRows
     decoded=right(decodePeopleReply raw)
 check "wire agent/query correlation fields preserved" (prAgentID decoded==uuid owner&&prQueryID decoded==uuid q1)
 check "three records consume5-byte tails exactly" (prPeople decoded==packetRows)
 forM_ [BS.take 32 raw,BS.init raw,raw<>BS.singleton 0] $ \bad ->
  check "malformed/truncated/trailing reply rejected" (case decodePeopleReply bad of Left _->True;_->False)
 let badUtf=uuidBytes(uuid owner)<>uuidBytes(uuid q1)<>BS.singleton 1<>uuidBytes(uuid(uid 1))<>
       var(BS.singleton 255)<>var "Example"<>var ""<>BS.pack[1,0,0,0,0]
 check "invalid UTF8 is not displayed as a resident" (case decodePeopleReply badUtf of Left _->True;_->False)

 let initial=right(beginPeopleQuery now q1 "Name" 0 emptyPeopleModel)
     allRows=map row[1..101]
     (received,accepted)=acceptPeopleReply q1 (allRows++[(row 1){psrOnline=True}]) initial
     facts=emptyPeopleFacts{pfFriends=Just(Set.fromList[uid 2,uid 4]),pfNearby=Just(Set.fromList[uid 2,uid 3,uid 4])
       ,pfNames=Map.singleton(uid 3)"Display Three",pfBlocked=Set.singleton(uid 4),pfOurAgent=Just owner,pfCanAct=True}
     (published,view)=preparePeopleView facts received
 check "101 unique rows and duplicate updated, not appended" (accepted&&Map.size(pmRows received)==101&&length(pvRows view)==101)
 check "row IDs disjoint and unique past101 records" (length(nub(map fst(pvRows view)))==101&&all(>=peopleActionBase)(map fst(pvRows view)))
 check "new band excludes inventory registries" (fromIntegral W.psActionBase>=W.invFolderBase+W.invFolderSpan)
 check "actual current-page counts" (pvCounts view==[(PeopleAll,Just 101),(PeopleOnline,Just 51),(PeopleFriends,Just 2),(PeopleNearby,Just 3)])
 check "no fabricated global total, next only possible-page action" (pvPrevious view==Nothing&&pvNext view/=Nothing)
 let oldRow=fromIntegral(rowID(uid 2)view)
     (sorted,descending)=preparePeopleView facts(changePeopleSort PeopleNameDesc published)
 check "sort preserves UUID widget identity" (rowID(uid 2)descending==fromIntegral oldRow)
 let (selected,noEffect)=consumePeopleIntent oldRow sorted
 check "selection changes only selection" (pmSelected selected==Just(uid 2)&&noEffect==Nothing)
 let (selectedFrame,selectedView)=preparePeopleView facts selected
     oldIM=actionID OpenPersonIM selectedView
     nextRow=fromIntegral(rowID(uid 3)selectedView)
     (third,_)=consumePeopleIntent nextRow selectedFrame
     (thirdFrame,thirdView)=preparePeopleView facts third
 check "different residents never reuse action IDs" (oldIM/=actionID OpenPersonIM thirdView)
 check "old-frame action cannot target new selection" (snd(consumePeopleIntent oldIM thirdFrame)==Nothing)
 let query2=right(beginPeopleQuery now q2 "Other" 100 thirdFrame)
     (obsolete,kept)=acceptPeopleReply q1 allRows query2
 check "new page clears rows and selection" (Map.null(pmRows query2)&&pmSelected query2==Nothing&&Map.null(pmFrame query2))
 check "obsolete reply rejected without state changes" (not kept&&obsolete==query2)
 let (reply2,_)=acceptPeopleReply q2 [row 2,row 3] query2
     (newFrame,newView)=preparePeopleView facts reply2
 check "new request never reuses an old resident ID" (rowID(uid 2)newView/=fromIntegral oldRow)
 check "old query click ignored" (pmSelected(fst(consumePeopleIntent oldRow newFrame))==Nothing)
 let (_,friendView)=preparePeopleView facts(changePeopleTab PeopleFriends published)
 check "Friends is membership in the received page" (Set.fromList(map(psrAgentID.snd)(pvRows friendView))==Set.fromList[uid 2,uid 4])
 let (_,hideView)=preparePeopleView facts published{pmHideBlocked=True,pmTab=PeopleFriends}
 check "Hide blocked changes actual filtered counts" (map(psrAgentID.snd)(pvRows hideView)==[uid 2]&&lookup PeopleAll(pvCounts hideView)==Just(Just 100))
 let (_,unknown)=preparePeopleView emptyPeopleFacts received{pmTab=PeopleFriends}
 check "unknown membership omitted, never zero" (lookup PeopleFriends(pvCounts unknown)==Just Nothing&&not(pvAvailable unknown))
 check "legacy username normalization uses real protocol names" (peopleUsername unicodeRow=="zoë")
 check "initials derive from the actual name" (peopleInitials "Aurora Vale"=="AV")
 check "query timeout becomes recoverable" (not(pmBusy(expirePeopleQuery(addUTCTime 31 now) initial)))
 let withProfile=cachePeopleProfile(uid 2)(PeopleProfile "2001-02-03" "Synthetic biography.") thirdFrame
     (profileState,profileView)=preparePeopleView facts withProfile
 check "another resident profile never leaks into detail" ("2001-02-03" `notElem` texts(renderPeopleView 1 facts profileState profileView))
 check "unknown profile fields not fabricated" (all (\t->t/="Groups"&&t/="Language"&&t/="Interests") (texts(renderPeopleView 1 facts profileState profileView)))

 events<-newIORef([])
 let emit kind target=modifyIORef' events (++[(kind,target)])
     caps=PeopleCapabilities
       {peopleRequest= \qid query offset->emit ("query:"<>query<>":"<>T.pack(show offset)) qid
       ,peopleProfile=emit "profile",peopleOpenIM=emit "im",peopleFriend=emit "friend"
       ,peopleTeleport=emit "teleport",peopleOpenPay=emit "pay"
       ,peopleBlock= \target block->emit(if block then "block" else "unblock") target}
 state<-newPeopleSearchState
 _<-startPeopleQuery state caps now q1 "Name" 0
 yes<-receivePeopleReply state q1 allRows
 check "controller routes the correlated reply" yes
 writeIORef events []
 let publish=atomicModifyIORef'(pssModel state)(preparePeopleView facts)
 baseView<-publish
 void(activatePeopleWidget state caps (fromIntegral(rowID(uid 42)baseView)))
 check "actual IO controller selection calls no capabilities" . null =<< readIORef events
 activeView<-publish
 forM_ [ViewPersonProfile,OpenPersonIM,FriendPerson,TeleportPerson,OpenPersonPay,BlockPerson] $ \kind ->
  void(activatePeopleWidget state caps(actionID kind activeView))
 got<-readIORef events
 check "every controller effect keeps the exact UUID" (got==[(k,uid 42)|k<-["profile","im","friend","teleport","pay","block"]])
 writeIORef events []
 void(activatePeopleWidget state caps(fromIntegral(rowID(uid 43)activeView)))
 _<-publish
 void(activatePeopleWidget state caps(actionID OpenPersonIM activeView))
 check "stale IO action has no side effect" . null =<< readIORef events
 _<-startPeopleQuery state caps now q2 (T.replicate 255 "x") 0
 check "oversize query makes no transport call" . null =<< readIORef events
 failed<-startPeopleQuery state caps{peopleRequest= \_ _ _->ioError(userError "synthetic transport failure")} now q2 "Name" 0
 check "ordinary transport IO failure is recoverable" (case failed of Left _->True;_->False)
 check "wire preserves the high exact widget ID" (crId(cmdToRaw(Kit KitRow 1200000101 "Name" 0 1 0))==1200000101)

 -- Exercise the actual product UIEvent dispatcher with network capabilities
 -- replaced by recording functions. No sockets or resident actions are used.
 let dispatchProof=do
      gs<-GS.newGUIStateWith PanelSpec.defaultPanelState
      GS.guiSetOurAgentId gs (T.unpack owner)
      -- Production viewport application: changing live scale/status geometry
      -- forces once; stable geometry leaves explicit user dragging/resizing alone.
      let initial=viewportWindowRect 1 1040 680 1440 110 775
          scaled=viewportWindowRect 2 1040 680 1440 284 741
          baseCommands=[SetWindowPos 200 110,SetWindowSize 1040 680,
                        BeginWindowClose 999 "synthetic viewport",EndWindow]
          forced cs=[(x,y)|SetWindowPosAlways x y<-cs]
          sized cs=[(w,h)|SetWindowSizeAlways w h<-cs]
      firstPlace<-placeViewportWindow gs "PeopleSearch" 1 initial baseCommands
      stablePlace<-placeViewportWindow gs "PeopleSearch" 1 initial baseCommands
      nextPlace<-placeViewportWindow gs "PeopleSearch" 2 scaled baseCommands
      check "initial viewport is applied once" (forced firstPlace==[(200,110)])
      check "stable geometry preserves user moves and sizes" (null(forced stablePlace)&&null(sized stablePlace))
      check "live2x follows measured status and actual viewport" (forced nextPlace==[(20,284)]&&sized nextPlace==[(1400,449)])
      check "legacy FirstUseEver commands cannot relocate an existing window" (null(forced baseCommands))
      check "reflow resets scrolling at the new visible top" (case dropWhile (\c->case c of BeginWindowClose{}->False;_->True) nextPlace of
        BeginWindowClose{}:SetScrollY 0:_->True;_->False)
      let plain=cmdToRaw(ColorButton 19060 "CaliGirl" 0.86 0.31 0.59)
          wrapped=cmdToRaw(ColorButtonWrap 19060 "CaliGirl" 0.86 0.31 0.59)
      check "colored wrap preserves opcode/action/color and only opts into f3" (crType plain==crType wrapped&&crId plain==crId wrapped&&crF plain==(0.86,0.31,0.59,0)&&crF wrapped==(0.86,0.31,0.59,1))
      unknownNearby<-readPeopleFacts gs
      check "real GUI facts omit an empty unsampled Nearby state" (pfNearby unknownNearby==Nothing)
      writeIORef(GS.gsNearbyYouIdx gs) 0
      knownEmptyNearby<-readPeopleFacts gs
      check "real GUI facts retain measured empty Nearby as zero" (pfNearby knownEmptyNearby==Just Set.empty)
      writeIORef(GS.gsChatLogEnabled gs) False
      writes<-newIORef([]::[(T.Text,T.Text)])
      requests<-newIORef([])
      let note label target=modifyIORef' writes (++[(label,T.pack(uuidToString target))])
          va=EH.ViewerActions
            {EH.vaRequestProfile=note "profile"
            ,EH.vaOfferFriendship= \target _->note "friend" target
            ,EH.vaOfferTeleport= \target _->note "teleport" target
            ,EH.vaSearchPeople= \qid query offset->modifyIORef' requests (++[(qid,query,offset)])}
          dispatch ids=EH.handleUIEvents gs va "Synthetic" "Tester" (map ButtonClicked ids)
          product=GS.gsPeopleSearch gs
      writeIORef(pssModel product) received
      first<-atomicModifyIORef'(pssModel product)(preparePeopleView facts)
      dispatch[fromIntegral(rowID(uid 101)first)]
      check "product dispatcher selection sends nothing" . null =<< readIORef writes
      check "product dispatcher selection opens no IM" . Map.null =<< readIORef(GS.gsIMSessions gs)
      check "product dispatcher selection opens no pay dialog" . maybe True (const False) =<< readIORef(GS.gsPayDialog gs)
      selectedProduct<-atomicModifyIORef'(pssModel product)(preparePeopleView facts)
      dispatch[ actionID kind selectedProduct |kind<-[ViewPersonProfile,OpenPersonIM,FriendPerson,TeleportPerson,OpenPersonPay,BlockPerson]]
      actual<-readIORef writes
      check "product profile/friend/TP adapters preserve UUID101" (actual==[(k,uid 101)|k<-["profile","friend","teleport"]])
      ims<-readIORef(GS.gsIMSessions gs)
      check "IM opens an empty draft for exact UUID without send" (Map.keys ims==[uuidBytes(uuid(uid 101))]&&all(Seq.null.GS.isMessages)(Map.elems ims))
      paid<-readIORef(GS.gsPayDialog gs)
      check "Pay opens exact UUID dialog with no amount or payment" (maybe False (\d->GS.pdTargetUUID d==uuid(uid 101)&&T.null(GS.pdAmount d)) paid)
      check "Block changes only the selected UUID mute state" . Set.member(T.unpack(uid 101)) =<< readIORef(GS.gsMuted gs)
      -- The account's own block list joins the mutes: this PC's file keeps only what was muted here, an unmute made
      -- before the list came holds, and every change made here goes to the grid.
      told<-newIORef([]::[(Bool,String,T.Text)])
      writeIORef(GS.gsMuteToGrid gs)(\on who name->modifyIORef' told (++[(on,who,name)]))
      let person=T.unpack . uid
          mutedNow n=Set.member(person n)<$>readIORef(GS.gsMuted gs)
      GS.guiUnmuteAvatar gs (person 202)
      GS.guiAddAccountBlocks gs [(person 202,"Freed Here"),(person 203,"Grid Name")]
      blocked<-mapM mutedNow [101,202,203]
      check "the account's blocks join the mutes; an unmute made here first holds" (blocked==[True,False,True])
      (own,_)<-readIORef(GS.gsMutedHere gs)
      check "the account's blocks do not enter this PC's file" (own==Set.fromList[person 101])
      GS.guiUnmuteAvatar gs (person 203)
      check "an account block can be lifted here" . not =<< mutedNow 203
      check "every change made here is told to the grid, with the list's name" . (==[(False,person 202,""),(False,person 203,"Grid Name")]) =<< readIORef told
      check "Unmute's button carries the slot, past row 100 too" (map (W.unmuteButtonAt . W.unmuteButton)[0,100,5000]==map Just[0,100,5000])
      dispatch[fromIntegral(rowID(uid 100)selectedProduct)]
      _<-atomicModifyIORef'(pssModel product)(preparePeopleView facts)
      dispatch[actionID FriendPerson selectedProduct,actionID TeleportPerson selectedProduct,actionID OpenPersonPay selectedProduct]
      check "old-frame social buttons produce no new network calls" . (==actual) =<< readIORef writes
      UI.setInputBuf (fromIntegral W.psSearchText) "Name"
      dispatch[fromIntegral W.psSearch]
      sent<-readIORef requests
      check "actual search dispatcher uses unique non-null correlation" (case sent of [(qid,"Name",0)]->not(isNull qid);_->False)
      case sent of
       [(qid,_,_)]->do
        current<-readIORef(pssModel product)
        check "dispatcher and model share exact request UUID" (pmQueryID current==Just(T.pack(uuidToString qid))&&Map.null(pmRows current)&&pmSelected current==Nothing)
       _->pure()
      UI.setInputBuf (fromIntegral W.psSearchText) (replicate 255 'x')
      dispatch[fromIntegral W.psSearch]
      check "actual dispatcher rejects oversized transport" . ((==1).length) =<< readIORef requests
 temporary<-getTemporaryDirectory
 nonce<-generateUUID
 let scratch=temporary</>("opengirl-people-p2-"++uuidToString nonce)
 bracket_ (createDirectory scratch) (removeDirectoryRecursive scratch) (withCurrentDirectory scratch dispatchProof)
 putStrLn "PASS people-p2: wire bounds/UTF8, query correlation,101+ IDs, filter/sort/page ownership, omissions, exact safe capability dispatch"
