-- | Group IM session titles (owner 09-28, lane A's note: group tabs were named after whoever spoke first).
--
-- A group session's tab title is the group's NAME from the member's own groups list; until that name is known the
-- session is titled with the group id, and a later list write upgrades it. The line's sender is deliberately NOT
-- an input here: it cannot become the title. Pure, so it is QuickCheck-tested ('app/GroupTitleSelftest.hs').
module Viewer.GUI.GroupTitle
  ( knownGroupTitle
  , groupSessionTitleAfter
  ) where

import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import LLCommon.UUID (LLUUID(..), uuidToString)

-- | The group's name from the groups list (@(group id, name)@ pairs), if it is there with a non-empty name.
-- Session keys are the raw 16-byte group id; ids are compared case-folded (the login seed and the wire decoders
-- need not agree on hex case).
knownGroupTitle :: [(String, String)] -> BS.ByteString -> Maybe Text
knownGroupTitle groups groupKey =
  case [ T.pack name | (gid, name) <- groups, map toLower gid == key, not (null name) ] of
    (t:_) -> Just t
    []    -> Nothing
  where key = map toLower (uuidToString (LLUUID groupKey))

-- | A group session's title after a line arrives (or the groups list changes): the known group name; else the
-- title the session already has; a new session falls back to the group id.
groupSessionTitleAfter :: [(String, String)] -> BS.ByteString -> Maybe Text -> Text
groupSessionTitleAfter groups groupKey existing =
  fromMaybe (fromMaybe (T.pack (uuidToString (LLUUID groupKey))) existing) (knownGroupTitle groups groupKey)
