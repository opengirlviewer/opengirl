{-# LANGUAGE OverloadedStrings #-}
-- | [ELLIE-LOOK] design A (bug 3; mockup r2 approved by Yeuph 2026-12-07 20:30Z, Envy GO 15:33):
-- the provider card the Ellie panel and Ellie Controls share, and the right-aligned column
-- the Ellie header's Providers button sits in. Pure, so QC reads exactly the commands the
-- panels draw (QC ellieProviderCard_shape).
--
-- One compact row per provider: a dot (filled lilac = the active provider, a ring otherwise),
-- the name, the coloured status word ('Ellie.ellieProviderRowStatus') and ONE right-aligned
-- button ('Ellie.ellieProviderRowButton': Install / Sign in / Use / none). A small Refresh closes the
-- list, with a small Sign out beside it while the active provider's sign-in is on this PC (not in
-- the button column: there a second click on "Use" would sign the user out). The old
-- "PROVIDER" caption, the per-row "<name>: <status>" line and the environment variable line are gone. Geometry is mockup r2's at UI scale 1.5 (px v = v * s, s = the user
-- scale): rows 48 apart, the word column at 176 (further right when a name is long), buttons
-- 112 x 34 with 14 to the card's right edge.
--
-- RIGHT ALIGNMENT without knowing the window width: a full-width child holds two children
-- side by side; the left one is sized "all but N px" (ImGui's negative child width), so the
-- right one is exactly the N-px column, flush right. N includes ItemSpacing.x, 6 x 1.5 s
-- (overlay_system.cpp:847, ScaleAllSizes(1.5 s) at :728). Non-bordered children have zero
-- window padding, so positions inside each child are local to it. The theme paints every
-- child (its ChildBg is opaque), so each child repaints the background at its own origin:
-- one flat colour, no seam. Heights are whole pixels so an inner child never exceeds its
-- parent by a fraction (that would grow a scrollbar).
--
-- PIN_RENDER: pure command builds, called from the panel builds on hs-render.
module Viewer.GUI.EllieRows
  ( ellieProviderCard
  , ellieRightColumn
  , ellieCardColour
  , ellieRowGap
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import qualified Viewer.Ellie.Types as Ellie
import qualified Viewer.GUI.WidgetIds as W
import Viewer.UITypes (UICmd(..))

-- | The provider card's fill (mockup r2 #17141F).
{-# INLINE ellieCardColour #-}
ellieCardColour :: (Float, Float, Float)
ellieCardColour = (0.09, 0.08, 0.12)

-- | ItemSpacing.x at user scale s: 6 x 1.5 s (overlay_system.cpp:847 + ScaleAllSizes).
{-# INLINE ellieRowGap #-}
ellieRowGap :: Float -> Float
ellieRowGap s = 9 * s

-- | @ellieRightColumn s name h colW paint left right@: a full-width child @name@, @h@ px tall,
-- with @left@ in an all-but-@colW@ child (@name_l@) and @right@ in the @colW@-px column flush
-- right (@name_r@). @paint@ (the background) is drawn first in all three.
{-# INLINE ellieRightColumn #-}
ellieRightColumn :: Float -> Text -> Float -> Float -> [UICmd] -> [UICmd] -> [UICmd] -> [UICmd]
ellieRightColumn s name h colW paint left right =
  [BeginChild name 0 hh False] ++ paint
  ++ [BeginChild (name <> "_l") (negate (colW + ellieRowGap s)) hh False] ++ paint ++ left ++ [EndChild]
  ++ [SameLine, BeginChild (name <> "_r") 0 hh False] ++ paint ++ right ++ [EndChild]
  ++ [EndChild]
  where
    hh = fromIntegral (floor h :: Int)

-- | The card for a non-empty roster: @s@ = user UI scale, @active@ = the active provider's
-- name, @slots@ = (selector slot, entry with the probe overlay), in the order the Use / Sign in
-- ids are numbered by. The caller draws the empty-roster message instead.
{-# INLINE ellieProviderCard #-}
ellieProviderCard :: Float -> Text -> [(Int, Ellie.EllieProviderEntry)] -> [UICmd]
ellieProviderCard s active slots =
  ellieRightColumn s "##ellie_prov" cardH (btnW + btnPad) [paint] leftCol rightCol
  where
    px v = v * s
    pitch = px 48
    top = px 12
    btnW = px 112
    btnH = px 34
    btnPad = px 14
    dotX = px 20
    nameX = px 34
    -- the word column: mockup r2's 176, or past the longest name (7.5 px a character at the
    -- body font is generous: the 12-07 BoxName shots measured ~7.2 on a capitals-heavy line)
    longest = maximum (0 : [T.length (Ellie.epeLabel e) | (_, e) <- slots])
    wordX = max (px 176) (nameX + px 7.5 * fromIntegral longest + px 14)
    n = length slots
    refreshY = top + fromIntegral n * pitch - px 14
    refreshH = px 26
    cardH = refreshY + refreshH + px 10
    (cr, cg, cb) = ellieCardColour
    paint = DrawRectFilledRounded 0 0 8000 (fromIntegral (floor cardH :: Int)) cr cg cb 0
    rowY i = top + fromIntegral (i :: Int) * pitch
    leftCol = concat (zipWith rowLeft [0 ..] slots) ++ refresh ++ signOut
    rightCol = concat (zipWith rowButton [0 ..] slots)
    rowLeft i (_, entry) =
      let y = rowY i
          cy = y + px 11
          isActive = Ellie.epeName entry == active
          label = Ellie.epeLabel entry
          (word, (wr, wg, wb)) = Ellie.ellieProviderRowStatus entry
          dot
            | isActive = [DrawCircleFilled dotX cy (px 6) 0.78 0.58 0.92]
            | otherwise =
                [ DrawCircleFilled dotX cy (px 6) 0.54 0.53 0.63
                , DrawCircleFilled dotX cy (px 4.5) cr cg cb ]
          name
            | Ellie.ellieEntryClosed entry = [ColorText label 0.54 0.53 0.63]   -- [ELLIE-CLOSED] greyed
            | isActive = [PushFont 0 True, ColorText label 0.94 0.94 0.96, PopFont]
            | otherwise = [ColorText label 0.85 0.85 0.88]
      in dot ++ [SetCursorPos nameX y] ++ name ++ [SetCursorPos wordX y, ColorText word wr wg wb]
    rowButton i (slot, entry) =
      let y = rowY i - px 7
          key = Ellie.epeName entry
      in case Ellie.ellieProviderRowButton active entry of
           Ellie.EllieRowSignIn ->
             [ SetCursorPos 0 y
             , ColorButtonSized (fromIntegral (W.ellieProviderSignInBase + slot))
                 ("Sign in##ellie_signin_" <> key) 0.55 0.22 0.46 btnW btnH ]
           Ellie.EllieRowInstall ->     -- the sign-in window: it installs, then signs in
             [ SetCursorPos 0 y
             , ColorButtonSized (fromIntegral (W.ellieProviderSignInBase + slot))
                 ("Install##ellie_install_" <> key) 0.55 0.22 0.46 btnW btnH ]
           Ellie.EllieRowUse ->
             [ SetCursorPos 0 y
             , ColorButtonSized (fromIntegral (W.ellieProviderUseBase + slot))
                 ("Use##ellie_use_" <> key) 0.50 0.38 0.72 btnW btnH ]
           Ellie.EllieRowNoButton -> []
    refresh =
      [ SetCursorPos (px 14) refreshY
      , PushFont (px 15) False
      , ColorButtonSized (fromIntegral W.ellieProviderRefresh) "Refresh##ellie_refresh"
          0.30 0.36 0.44 (px 84) refreshH
      , PopFont ]
    signOut
      | or [ Ellie.epeSignedIn e && not (null (Ellie.epeSetupScript e)) | (_, e) <- slots, Ellie.epeName e == active ] =
          [ SetCursorPos (px 108) refreshY
          , PushFont (px 15) False
          , ColorButtonSized (fromIntegral W.ellieProviderSignOut) "Sign out##ellie_signout"
              0.23 0.20 0.33 (px 84) refreshH
          , PopFont ]
      | otherwise = []
