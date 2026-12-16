{-# LANGUAGE OverloadedStrings #-}
-- | About Land table rows, pure (lane-ALPHA 2026-10-25).
--
-- The Owner / Group row shows a name (or the UUID while the name is unknown) and, when there is
-- a UUID, a Copy button beside it. A long name ("FogBound Blues Staff (group)", shots7b 10-25)
-- left the button too little room in the table cell, and the cell clipped it to "Co". The button
-- is now 'ButtonWrap': the engine measures its full width against the room left on the line and
-- starts a new line when it would not fit, so the button is always whole and the name is never
-- cut either.
module Viewer.GUI.LandRows
  ( aboutLandPartyRow
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)

import Viewer.NameLookup (PartyLabel(..))
import Viewer.UITypes (UICmd(..))

-- | One Owner / Group row of the About Land table: label cell, then the name cell (hover = the
-- UUID) and its wrap-aware Copy button.
{-# INLINE aboutLandPartyRow #-}
aboutLandPartyRow :: Text -> Word32 -> PartyLabel -> [UICmd]
aboutLandPartyRow label btn pl =
  [ TableNextCol, ColorText label 0.6 0.6 0.6
  , TableNextCol, UIText (plText pl) ]
  ++ case plUUID pl of
       Nothing -> []
       Just u -> [ Tooltip (T.pack (u ++ if plPending pl then "\n(name lookup pending)" else ""))
                 , SameLine, ButtonWrap btn ("Copy##land" <> T.pack (show btn))
                 , Tooltip "Copy the UUID" ]
