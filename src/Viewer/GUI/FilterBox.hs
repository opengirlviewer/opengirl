{-# LANGUAGE OverloadedStrings #-}
-- | INVSEARCH (lane-DEVFIX 2026-12-06): search / filter boxes that keep their text and filter as you type.
--
-- A plain 'InputText' is the chat-send widget: the engine clears it on Enter (renderer_c_api.cpp,
-- UI_INPUT_TEXT) and reports nothing while you type. A filter built on it showed an EMPTY box over a
-- filtered list, and only Enter could change the filter (inventory "hat", hlscout1 / O0). These boxes
-- are 'InputTextPersist' instead. The engine gives each one its own buffer (engine/ui_input_buffers.h
-- kFilterBoxIds = 'liveFilterBoxIds' ++ two of 'queryBoxIds'; 18010 had its own already) and reports
-- every edit of a LIVE box (the On Air rule), so each handler reads its own box: the filter is always
-- what the box shows, and an emptied box shows the whole list again. Server searches keep Enter = search.
module Viewer.GUI.FilterBox
  ( liveFilterBoxIds
  , queryBoxIds
  , filterBoxCmd
  , readFilterBox
  , setFilterBox
  , noMatchesCmd
  , rowsOrNoMatches
  , filterCountText
  ) where

import Data.IORef (IORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Viewer.UIFFI (getInputBuf, setInputBuf)
import Viewer.UITypes (UICmd (..))

-- | The boxes that filter a local list as you type (the engine's first kLiveFilterBoxes):
-- Area Search, Friends, Nearby, Groups, TP history, Inventory, Chat search, Console search,
-- IM search, Quick Find.
{-# INLINE liveFilterBoxIds #-}
liveFilterBoxIds :: [Word32]
liveFilterBoxIds = [3001, 3003, 3004, 3005, 3006, 3007, 3008, 3009, 8600, 22000]

-- | Server searches (Event Search, Places, World Map): the box keeps its text, Enter still searches.
{-# INLINE queryBoxIds #-}
queryBoxIds :: [Word32]
queryBoxIds = [15050, 16750, 18010]

-- | The box. FREE. The engine labels it "##persist_<id>"; width 0 = the same default width the
-- plain InputText had (neither sets one).
{-# INLINE filterBoxCmd #-}
filterBoxCmd :: Word32 -> UICmd
filterBoxCmd wid = InputTextPersist wid "" 0

-- | What the box shows now. PIN_RENDER: reads the engine buffer ImGui edits on hs-render; call it
-- from the box's TextChanged handler (the render-thread UI dispatch).
{-# INLINE readFilterBox #-}
readFilterBox :: Word32 -> IO Text
readFilterBox wid = T.pack <$> getInputBuf wid

-- | Any writer of a filter's text other than the box itself (Quick Find's X, "/find <text>") writes
-- the box too, so the two never disagree. PIN_RENDER, like 'readFilterBox'.
{-# INLINE setFilterBox #-}
setFilterBox :: Word32 -> IORef Text -> Text -> IO ()
setFilterBox wid ref t = setInputBuf wid (T.unpack t) >> writeIORef ref t

-- | F3: what a list the filter emptied shows instead of nothing. FREE.
{-# INLINE noMatchesCmd #-}
noMatchesCmd :: Text -> UICmd
noMatchesCmd needle = ColorText ("(no matches for \"" <> needle <> "\")") 0.6 0.6 0.6

-- | F3: a list's rows, or the no-matches line when the filter left the list empty. FREE.
{-# INLINE rowsOrNoMatches #-}
rowsOrNoMatches :: Text -> Bool -> [UICmd] -> [UICmd]
rowsOrNoMatches needle emptied rows
  | emptied && not (T.null needle) = [noMatchesCmd needle]
  | otherwise                      = rows

-- | F3: a count while a filter is on reads "N of M items"; with no filter, "M items". FREE.
{-# INLINE filterCountText #-}
filterCountText :: Text -> Int -> Int -> Text
filterCountText needle shown total
  | T.null needle = tshow total <> " items"
  | otherwise     = tshow shown <> " of " <> tshow total <> " items"
  where tshow = T.pack . show
