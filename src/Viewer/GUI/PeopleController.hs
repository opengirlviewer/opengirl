{-# LANGUAGE OverloadedStrings #-}
-- | IO boundary for the pure People controller. Injected capabilities make action
-- targets testable without sockets, residents, payments, or GUI persistence.
module Viewer.GUI.PeopleController
 (PeopleCapabilities(..),startPeopleQuery,receivePeopleReply,activatePeopleWidget
 ,setPeopleTab,setPeopleSort,setPeopleFilter,rememberPeopleProfile) where
import Control.Exception (IOException,try)
import Data.IORef
import Data.Text(Text)
import qualified Data.Text as T
import Data.Word(Word32)
import Data.Time(UTCTime)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Viewer.GUI.PeopleModel
import Viewer.GUI.PeopleSearch(PeopleSearchState(..),syncPeopleLegacy)

data PeopleCapabilities=PeopleCapabilities
 { peopleRequest :: Text -> Text -> Int -> IO ()
 , peopleProfile :: Text -> IO (),peopleOpenIM :: Text -> IO ()
 , peopleFriend :: Text -> IO (),peopleTeleport :: Text -> IO ()
 , peopleOpenPay :: Text -> IO (),peopleBlock :: Text -> Bool -> IO ()
 }

{-# INLINE startPeopleQuery #-}
startPeopleQuery :: PeopleSearchState -> PeopleCapabilities -> UTCTime -> Text -> Text -> Int -> IO(Either Text Text)
startPeopleQuery state caps now qid raw offset=do
 outcome<-atomicModifyIORef' (pssModel state) $ \model ->
  case beginPeopleQuery now qid raw offset model of
   Right next -> (next,Right(pmQueryText next))
   Left message -> (model{pmQueryID=Nothing,pmQueryText=T.strip raw,pmRows=Map.empty,pmOrder=Seq.empty
     ,pmBusy=False,pmHasReply=False,pmSelected=Nothing,pmIDs=Map.empty,pmFrame=Map.empty,pmError=Just message},Left message)
 writeIORef(pssSelectedIdx state) Nothing
 syncPeopleLegacy state
 case outcome of
  Left _ -> pure outcome
  Right query -> do
   sent <- try(peopleRequest caps qid query offset) :: IO(Either IOException ())
   case sent of
    Right _ -> pure outcome
    Left _ -> do
     let message="Search could not be sent. Try again."
     atomicModifyIORef' (pssModel state) $ \model ->
      (if pmQueryID model==Just qid then model{pmBusy=False,pmError=Just message} else model,())
     pure(Left message)

{-# INLINE receivePeopleReply #-}
receivePeopleReply :: PeopleSearchState -> Text -> [PeopleSearchResult] -> IO Bool
receivePeopleReply state qid rows=atomicModifyIORef' (pssModel state)(acceptPeopleReply qid rows)

-- A selection produces no capability call. All other resident effects use the
-- exact UUID encoded in the published action, never a recomputed row index.
{-# INLINE activatePeopleWidget #-}
activatePeopleWidget :: PeopleSearchState -> PeopleCapabilities -> Word32 -> IO(Maybe Int)
activatePeopleWidget state caps wid=do
 intent<-atomicModifyIORef' (pssModel state)(consumePeopleIntent wid)
 case intent of
  Just(PeoplePage offset) -> pure(Just offset)
  Just(PersonAction action uid) -> do
   outcome <- try (case action of
    ViewPersonProfile -> peopleProfile caps uid
    OpenPersonIM -> peopleOpenIM caps uid
    FriendPerson -> peopleFriend caps uid
    TeleportPerson -> peopleTeleport caps uid
    OpenPersonPay -> peopleOpenPay caps uid
    BlockPerson -> peopleBlock caps uid True
    UnblockPerson -> peopleBlock caps uid False) :: IO(Either IOException ())
   case outcome of
    Right _ -> pure()
    Left _ -> atomicModifyIORef' (pssModel state)
      (\m -> (m{pmError=Just "That action could not be completed.",pmFrame=Map.empty},()))
   pure Nothing
  _ -> pure Nothing

{-# INLINE setPeopleTab #-}
setPeopleTab :: PeopleSearchState -> Int -> IO ()
setPeopleTab state tab
 | tab>=fromEnum(minBound::PeopleTab)&&tab<=fromEnum(maxBound::PeopleTab)=
    atomicModifyIORef' (pssModel state) (\m -> (changePeopleTab(toEnum tab) m,()))
 | otherwise=pure()
{-# INLINE setPeopleSort #-}
setPeopleSort :: PeopleSearchState -> Int -> IO ()
setPeopleSort state mode
 | mode>=fromEnum(minBound::PeopleSort)&&mode<=fromEnum(maxBound::PeopleSort)=
    atomicModifyIORef' (pssModel state) (\m -> (changePeopleSort(toEnum mode) m,()))
 | otherwise=pure()
{-# INLINE setPeopleFilter #-}
setPeopleFilter :: PeopleSearchState -> Int -> Bool -> IO ()
setPeopleFilter state which enabled=atomicModifyIORef' (pssModel state) $ \model ->
 let changed=case which of
      0 -> model{pmFiltersOpen=enabled,pmFrame=Map.empty}
      1 -> model{pmExactName=enabled,pmFrame=Map.empty}
      2 -> model{pmHideBlocked=enabled,pmFrame=Map.empty}
      _ -> model
 in (changed,())
{-# INLINE rememberPeopleProfile #-}
rememberPeopleProfile :: PeopleSearchState -> Text -> PeopleProfile -> IO ()
rememberPeopleProfile state uid profile=atomicModifyIORef' (pssModel state) (\m -> (cachePeopleProfile uid profile m,()))
