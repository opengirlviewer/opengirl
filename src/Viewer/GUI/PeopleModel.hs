{-# LANGUAGE OverloadedStrings #-}
-- | Pure People query/view controller. PIN_RENDER owns view/action publication;
-- protocol delivery only atomically replaces this immutable model.
module Viewer.GUI.PeopleModel
  ( PeopleSearchResult(..), PeopleProfile(..), PeopleFacts(..), emptyPeopleFacts
  , PeopleTab(..), PeopleSort(..), PersonAction(..), PeopleIntent(..)
  , PeopleModel(..), PeopleView(..), emptyPeopleModel
  , validatePeopleQuery, beginPeopleQuery, acceptPeopleReply, expirePeopleQuery
  , cachePeopleProfile, peopleName, peopleUsername, peopleInitials
  , preparePeopleView, consumePeopleIntent, changePeopleTab, changePeopleSort
  , peopleActionBase, peopleActionLimit, lookupPeopleResult
  ) where
import qualified Viewer.GUI.WidgetIds as W
import Data.Char (isControl, toUpper)
import Data.Foldable (toList)
import Data.List (foldl', sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down(..))
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.ByteString as BS
import Data.Time (UTCTime, diffUTCTime)
import Data.Word (Word32)
import LLCommon.UUID (uuidFromString, uuidToString, isNull)

import Viewer.PeopleProtocol (PeopleSearchResult(..),validatePeopleQuery)

data PeopleProfile = PeopleProfile
 { ppBorn :: !Text, ppAbout :: !Text } deriving (Eq,Show)
data PeopleFacts = PeopleFacts
 { pfFriends :: !(Maybe (Set Text)), pfNearby :: !(Maybe (Set Text))
 , pfNames :: !(Map Text Text), pfBlocked :: !(Set Text)
 , pfOurAgent :: !(Maybe Text), pfCanAct :: !Bool
 } deriving (Eq,Show)
{-# INLINE emptyPeopleFacts #-}
emptyPeopleFacts :: PeopleFacts
emptyPeopleFacts=PeopleFacts Nothing Nothing Map.empty Set.empty Nothing False

data PeopleTab=PeopleAll|PeopleOnline|PeopleFriends|PeopleNearby deriving(Eq,Ord,Enum,Bounded,Show)
data PeopleSort=PeopleServerOrder|PeopleNameAsc|PeopleNameDesc|PeopleOnlineFirst deriving(Eq,Ord,Enum,Bounded,Show)
data PersonAction=ViewPersonProfile|OpenPersonIM|FriendPerson|TeleportPerson|OpenPersonPay|BlockPerson|UnblockPerson
 deriving(Eq,Ord,Show)
data PeopleIntent=SelectPerson !Text|PersonAction !PersonAction !Text|PeoplePage !Int deriving(Eq,Ord,Show)

-- Dedicated, disjoint from inventory's1000000000..1199999999 registry.
{-# INLINE peopleActionBase #-}
{-# INLINE peopleActionLimit #-}
peopleActionBase, peopleActionLimit :: Word32
peopleActionBase=fromIntegral W.psActionBase
peopleActionLimit=peopleActionBase+fromIntegral W.psActionSpan

data PeopleModel=PeopleModel
 { pmQueryID :: !(Maybe Text), pmQueryText :: !Text, pmOffset :: !Int
 , pmRows :: !(Map Text PeopleSearchResult), pmOrder :: !(Seq Text)
 , pmBusy :: !Bool, pmHasReply :: !Bool, pmStarted :: !(Maybe UTCTime), pmError :: !(Maybe Text)
 , pmSelected :: !(Maybe Text), pmTab :: !PeopleTab, pmSort :: !PeopleSort
 , pmFiltersOpen :: !Bool, pmExactName :: !Bool, pmHideBlocked :: !Bool
 , pmProfiles :: !(Map Text PeopleProfile)
 , pmNextWidget :: !Word32, pmIDs :: !(Map PeopleIntent Word32), pmFrame :: !(Map Word32 PeopleIntent)
 } deriving(Eq,Show)
{-# INLINE emptyPeopleModel #-}
emptyPeopleModel :: PeopleModel
emptyPeopleModel=PeopleModel Nothing "" 0 Map.empty Seq.empty False False Nothing Nothing
 Nothing PeopleAll PeopleNameAsc False False False Map.empty peopleActionBase Map.empty Map.empty

data PeopleView=PeopleView
 { pvRows :: ![(Word32,PeopleSearchResult)]
 , pvSelected :: !(Maybe PeopleSearchResult)
 , pvActions :: ![(PersonAction,Word32)]
 , pvPrevious :: !(Maybe Word32), pvNext :: !(Maybe Word32)
 , pvCounts :: ![(PeopleTab,Maybe Int)], pvAvailable :: !Bool
 , pvReceived :: !Int, pvShown :: !Int
 } deriving(Eq,Show)

{-# INLINE validID #-}
validID :: Text -> Maybe Text
validID text=case uuidFromString (T.unpack text) of
 Just uid | not (isNull uid) -> Just (T.pack(uuidToString uid))
 _ -> Nothing

{-# INLINE beginPeopleQuery #-}
beginPeopleQuery :: UTCTime -> Text -> Text -> Int -> PeopleModel -> Either Text PeopleModel
beginPeopleQuery now queryID raw offset model=do
 query<-validatePeopleQuery raw
 qid<-maybe (Left "Invalid search request identifier.") Right (validID queryID)
 if offset<0 || offset>2147483500 || offset `mod` 100/=0 then Left "Invalid search page." else
  Right model {pmQueryID=Just qid,pmQueryText=query,pmOffset=offset,pmRows=Map.empty,pmOrder=Seq.empty
   ,pmBusy=True,pmHasReply=False,pmStarted=Just now,pmError=Nothing,pmSelected=Nothing
   ,pmIDs=Map.empty,pmFrame=Map.empty}

{-# INLINE acceptPeopleReply #-}
acceptPeopleReply :: Text -> [PeopleSearchResult] -> PeopleModel -> (PeopleModel,Bool)
acceptPeopleReply queryID rows model
 | validID queryID/=pmQueryID model || pmQueryID model==Nothing=(model,False)
 | otherwise=(foldl' add (model{pmBusy=False,pmHasReply=True,pmError=Nothing}) rows,True)
 where
  add state row=case validID(psrAgentID row) of
   Nothing -> state
   Just uid | T.null(T.strip(psrFirstName row<>psrLastName row)) -> state
            | otherwise ->
      let fresh=not(Map.member uid(pmRows state))
          record=row{psrAgentID=uid}
      in state{pmRows=Map.insert uid record(pmRows state)
              ,pmOrder=if fresh then pmOrder state Seq.|> uid else pmOrder state}

{-# INLINE expirePeopleQuery #-}
expirePeopleQuery :: UTCTime -> PeopleModel -> PeopleModel
expirePeopleQuery now model=case pmStarted model of
 Just started | pmBusy model && diffUTCTime now started>=30 ->
  model{pmBusy=False,pmError=Just "No directory reply received. Try searching again."}
 _ -> model

{-# INLINE cachePeopleProfile #-}
cachePeopleProfile :: Text -> PeopleProfile -> PeopleModel -> PeopleModel
cachePeopleProfile uid profile model=case validID uid of
 Just key -> model{pmProfiles=Map.insert key profile(pmProfiles model)}
 Nothing -> model

{-# INLINE lookupPeopleResult #-}
lookupPeopleResult :: Text -> PeopleModel -> Maybe PeopleSearchResult
lookupPeopleResult uid=Map.lookup uid . pmRows

{-# INLINE peopleName #-}
peopleName :: PeopleFacts -> PeopleSearchResult -> Text
peopleName facts row=case Map.lookup(psrAgentID row)(pfNames facts) of
 Just name | not(T.null(T.strip name)) && T.toCaseFold name/=T.toCaseFold(psrAgentID row) -> name
 _ -> T.unwords(filter (not.T.null) [psrFirstName row,psrLastName row])

{-# INLINE peopleUsername #-}
peopleUsername :: PeopleSearchResult -> Text
peopleUsername row=T.toLower $
 if T.null lastName || T.toCaseFold lastName=="resident" then psrFirstName row
 else psrFirstName row<>"."<>lastName
 where lastName=psrLastName row

{-# INLINE peopleInitials #-}
peopleInitials :: Text -> Text
peopleInitials text=T.map toUpper $ case filter(not.T.null)(T.words text) of
 [] -> ""
 [word] -> T.take 2 word
 words' -> T.take 1(head words')<>T.take 1(last words')

{-# INLINE changePeopleTab #-}
changePeopleTab :: PeopleTab -> PeopleModel -> PeopleModel
changePeopleTab tab model=model{pmTab=tab,pmFrame=Map.empty}
{-# INLINE changePeopleSort #-}
changePeopleSort :: PeopleSort -> PeopleModel -> PeopleModel
changePeopleSort mode model=model{pmSort=mode,pmFrame=Map.empty}

{-# INLINE registerIntent #-}
registerIntent :: PeopleIntent -> PeopleModel -> (PeopleModel,Maybe Word32)
registerIntent intent model=case Map.lookup intent(pmIDs model) of
 Just wid -> (model{pmFrame=Map.insert wid intent(pmFrame model)},Just wid)
 Nothing | pmNextWidget model>=peopleActionLimit ->
  (model{pmError=Just "People action identifiers exhausted; reopen the viewer.",pmFrame=Map.empty},Nothing)
 Nothing ->
  let wid=pmNextWidget model
  in (model{pmNextWidget=wid+1,pmIDs=Map.insert intent wid(pmIDs model),pmFrame=Map.insert wid intent(pmFrame model)},Just wid)

{-# INLINE preparePeopleView #-}
preparePeopleView :: PeopleFacts -> PeopleModel -> (PeopleModel,PeopleView)
preparePeopleView facts model=
 let ordered=[row|uid<-toList(pmOrder model),Just row<-[Map.lookup uid(pmRows model)]]
     exact row=not(pmExactName model) || any ((==T.toCaseFold(pmQueryText model)).T.toCaseFold)
       [peopleName facts row,T.unwords[psrFirstName row,psrLastName row],peopleUsername row]
     base=filter(\row -> exact row && (not(pmHideBlocked model)||Set.notMember(psrAgentID row)(pfBlocked facts))) ordered
     subset PeopleAll=Just base
     subset PeopleOnline=Just(filter psrOnline base)
     subset PeopleFriends=(\ids -> filter(\r -> Set.member(psrAgentID r) ids) base) <$> pfFriends facts
     subset PeopleNearby=(\ids -> filter(\r -> Set.member(psrAgentID r) ids) base) <$> pfNearby facts
     counts=[(tab,if pmHasReply model then length <$> subset tab else Nothing)|tab<-[minBound..maxBound]]
     available=case subset(pmTab model) of Just _->True;_->False
     visible=fromMaybe [] (subset(pmTab model))
     key row=(T.toCaseFold(peopleName facts row),psrAgentID row)
     sorted=case pmSort model of
      PeopleServerOrder -> visible
      PeopleNameAsc -> sortOn key visible
      PeopleNameDesc -> sortOn (Down . key) visible
      PeopleOnlineFirst -> sortOn(\r -> (not(psrOnline r),key r)) visible
     visibleIDs=Set.fromList(map psrAgentID sorted)
     selected=pmSelected model >>= (\uid -> if Set.member uid visibleIDs then Map.lookup uid(pmRows model) else Nothing)
     seed=model{pmSelected=psrAgentID <$> selected,pmFrame=Map.empty}
     addRow (m,acc) row=let (m',wid)=registerIntent(SelectPerson(psrAgentID row)) m
                        in (m',maybe acc (\i -> (i,row):acc) wid)
     (withRows,reverseRows)=foldl' addRow(seed,[]) sorted
     actions=case selected of
      Just row | pfCanAct facts ->
       let uid=psrAgentID row
           self=pfOurAgent facts==Just uid
           isFriend=maybe False(Set.member uid)(pfFriends facts)
       in ViewPersonProfile : if self then [] else
         [OpenPersonIM]++[FriendPerson|not isFriend]++
         [TeleportPerson,OpenPersonPay,if Set.member uid(pfBlocked facts) then UnblockPerson else BlockPerson]
      _ -> []
     addAction (m,acc) action=case selected of
      Nothing -> (m,acc)
      Just row -> let(m',wid)=registerIntent(PersonAction action(psrAgentID row)) m
                  in(m',maybe acc(\i -> acc++[(action,i)]) wid)
     (withActions,buttons)=foldl' addAction(withRows,[]) actions
     pageOK=pfCanAct facts && pmHasReply model && not(pmBusy model)
     (withPrev,prev)=if pageOK && pmOffset model>0 then registerIntent(PeoplePage(pmOffset model-100)) withActions else(withActions,Nothing)
     (withNext,next)=if pageOK && Map.size(pmRows model)>=100 && pmOffset model<=2147483400
       then registerIntent(PeoplePage(pmOffset model+100)) withPrev else(withPrev,Nothing)
 in(withNext,PeopleView(reverse reverseRows) selected buttons prev next counts available (Map.size(pmRows model)) (length sorted))

-- | Resolve exactly the target published for this widget. IDs never move to a
-- different resident, and a new request discards old registrations entirely.
{-# INLINE consumePeopleIntent #-}
consumePeopleIntent :: Word32 -> PeopleModel -> (PeopleModel,Maybe PeopleIntent)
consumePeopleIntent wid model=case Map.lookup wid(pmFrame model) of
 Just (SelectPerson uid) | Map.member uid(pmRows model) ->
  (model{pmSelected=Just uid,pmFrame=Map.empty},Nothing)
 Just intent@(PersonAction _ uid) | pmSelected model==Just uid && Map.member uid(pmRows model) ->(model,Just intent)
 Just intent@(PeoplePage offset) | not(pmBusy model) && pmHasReply model
   && ((offset==pmOffset model-100&&offset>=0)||(offset==pmOffset model+100&&Map.size(pmRows model)>=100))
    ->(model,Just intent)
 _ ->(model,Nothing)
