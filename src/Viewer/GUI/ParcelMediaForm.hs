{-# LANGUAGE OverloadedStrings #-}
-- | About Land: the General / Media tabs. Media shows the land's media settings from the
-- newest agent-parcel reply and changes them through the DJ panel's checked parcel write
-- (Viewer.ParcelMusic: one CAP write, only the changed keys may move, automatic restore).
-- Prereg memory/lanes/lane-ALPHA_PARCEL_MEDIA_PREREG_2026-10-24.md + Envy R1 (10-24): no
-- rights check of ours, the sim decides; a hint line when the land is not ours.
--
-- Widget band 36000-36099 (Viewer.GUI.WidgetIds). The text boxes are persistent ImGui
-- buffers; they are filled from the land when its values change (another parcel, or a
-- write ended), never while only the same values arrive again, and only the fields a
-- person actually changed are sent.
module Viewer.GUI.ParcelMediaForm
  ( aboutLandTabs
  , aboutLandSize
  , parcelMediaFormEvent
  ) where

import Data.Int (Int32)
import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

import LLCommon.LLSD (LLSD(..))
import Viewer.ParcelMusicTap
import Viewer.UIFFI (getInputBuf, setInputBuf)
import Viewer.UITypes

idTabs, idTabGeneral, idTabMedia, idApply, idRevert :: Word32
idTabs = 36090
idTabGeneral = 36091
idTabMedia = 36092
idApply = 36020
idRevert = 36021

-- | Text boxes: id, CAP key, label, the land's value.
textFields :: [(Word32, String, T.Text, LandView -> T.Text)]
textFields =
  [ (36001, "music_url", "Music URL", lvMusicURL)
  , (36002, "media_url", "Media URL", lvMediaURL)
  , (36003, "media_type", "Media type", lvMediaType)
  , (36004, "media_desc", "Media description", lvMediaDesc)
  , (36005, "media_width", "Media width (pixels)", T.pack . show . lvMediaWidth)
  , (36006, "media_height", "Media height (pixels)", T.pack . show . lvMediaHeight) ]

-- | Check boxes: id, CAP key, label, the land's value.
checkFields :: [(Word32, String, T.Text, LandView -> Bool)]
checkFields =
  [ (36010, "media_loop", "Loop media", lvMediaLoop)
  , (36011, "auto_scale", "Auto-scale the media texture", lvAutoScale)
  , (36012, "obscure_media", "Hide the media URL from visitors", lvObscureMedia)
  , (36013, "obscure_music", "Hide the music URL from visitors", lvObscureMusic) ]

data Form = Form
  { fmGen     :: !Int
  , fmFilled  :: ![(Word32, String)]       -- ^ what each box held right after filling
  , fmChecks0 :: !(Map.Map Word32 Bool)    -- ^ the land's switches when filled
  , fmChecks  :: !(Map.Map Word32 Bool)    -- ^ the switches as the person set them
  , fmNote    :: !T.Text
  , fmLand    :: !(Int, Word64)            -- ^ (local id, region) the boxes were filled from
  }

{-# NOINLINE formRef #-}
formRef :: IORef (Maybe Form)
formRef = unsafePerformIO (newIORef Nothing)

{-# NOINLINE tabRef #-}
tabRef :: IORef Int
tabRef = unsafePerformIO (newIORef 0)

{-# NOINLINE sizedRef #-}
sizedRef :: IORef Bool
sizedRef = unsafePerformIO (newIORef False)

-- | About Land's window size: 525 x 640 at UI scale 1, times the UI scale (the Media tab's
-- rows fit at that height), the height clamped to @room@ (the viewer's height below the
-- window's top, less the bottom bar) so Apply is never below the screen: ImGui does not
-- clamp an explicit size; the tab scrolls instead. Without a size ImGui auto-fitted the
-- window to ~90 px: every line here is wrapping text (ColorText wraps at the window's own
-- edge), which has no width of its own to fit to. FirstUseEver never fixes a narrow size
-- already SAVED in the layout file (no minimum-size UICmd exists, and the window's live
-- width is not readable here), so the first frame of each session forces the size (Always)
-- and later frames only declare it (FirstUseEver): resizable for the rest of the session.
-- A docked About Land strips both.
aboutLandSize :: Float -> Float -> IO UICmd
aboutLandSize uiScale room = do
  first <- atomicModifyIORef' sizedRef (\done -> (True, not done))
  let w = 525 * uiScale
      h = max (200 * uiScale) (min (640 * uiScale) room)
  pure (if first then SetWindowSizeAlways w h else SetWindowSize w h)

-- | The About Land window body: a General tab (@general@, today's content) and a Media tab.
aboutLandTabs :: [UICmd] -> IO [UICmd]
aboutLandTabs general = do
  tab <- readIORef tabRef
  media <- if tab == 1 then mediaTab else pure []
  pure $ [ TabBarBegin idTabs "##aboutland_tabs"
         , TabItem idTabGeneral "General" False ]
         ++ (if tab == 0 then general else [])
         ++ [ TabItemEnd
            , TabItem idTabMedia "Media" False ]
         ++ media
         ++ [ TabItemEnd, TabBarEnd ]

-- | Refill the boxes from the land when its values changed since the last fill.
syncForm :: Int -> LandView -> IO Form
syncForm gen lv = do
  mf <- readIORef formRef
  case mf of
    Just fm | fmGen fm == gen -> pure fm
    _ -> do
      mapM_ (\(i, _, _, get) -> setInputBuf i (T.unpack (get lv))) textFields
      filled <- mapM (\(i, _, _, _) -> (,) i <$> getInputBuf i) textFields
      let checks = Map.fromList [ (i, get lv) | (i, _, _, get) <- checkFields ]
          note = maybe "" fmNote mf
          fm = Form gen filled checks checks note (lvLocalId lv, lvRegion lv)
      writeIORef formRef (Just fm)
      pure fm

mediaTab :: IO [UICmd]
mediaTab = do
  v <- parcelMusicView
  case pmvLand v of
    Nothing -> pure [ ColorText "No land information yet. Wait a few seconds." 0.6 0.6 0.6 ]
    Just lv -> do
      fm <- syncForm (pmvLandGen v) lv
      cur <- mapM (\(i, _) -> (,) i <$> getInputBuf i) (fmFilled fm)
      let idle = pmvReady v && not (pmvBusy v)
          dirty = or (zipWith (\(_, a) (_, b) -> a /= b) cur (fmFilled fm)) || fmChecks fm /= fmChecks0 fm
          hint = if lvOwnedByUs lv then [] else [ ColorText notOursHint 0.9 0.75 0.4 ]
          help i = [ ColorText ((if noMediaType (lvMediaType lv) then "No media type on this land. " else "")
                                <> "Empty, or like video/*, text/html, image/*, audio/*") 0.6 0.6 0.6
                   | i == 36003 ]
          texture = if T.null (lvMediaID lv) || lvMediaID lv == "00000000-0000-0000-0000-000000000000"
                      then "none" else lvMediaID lv
          editRows = concat [ [ UIText label, InputTextPersist i (T.pack ("##lm_" ++ show i)) 0 ] ++ help i
                            | (i, _, label, _) <- textFields ]
                     ++ [ ColorText ("Media texture: " <> texture) 0.6 0.6 0.6 ]
                     ++ [ Checkbox i label (Map.findWithDefault (get lv) i (fmChecks fm))
                        | (i, _, label, get) <- checkFields ]
          -- uiTextFull: a URL or media desc can pass the 127 bytes one UIText keeps.
          readRows = concat [ uiTextFull (label <> ": " <> shown i (get lv)) | (i, _, label, get) <- textFields ]
                     ++ [ UIText ("Media texture: " <> texture) ]
                     ++ [ UIText (label <> ": " <> (if get lv then "on" else "off")) | (_, _, label, get) <- checkFields ]
          buttons
            | not idle = [ ColorText "Working on this land..." 0.6 0.6 0.6 ]
            | dirty = [ ButtonWrap idApply "Apply media settings", SameLine, ButtonWrap idRevert "Revert" ]
            | otherwise = [ ColorTextAtomic "Nothing changed yet." 0.5 0.5 0.5, SameLine, ButtonWrap idRevert "Revert" ]
          statusLines = [ ColorText (pmvStatus v) 0.7 0.7 0.7 | not (T.null (pmvStatus v)) ]
                        ++ [ ColorText (fmNote fm) 0.9 0.5 0.4 | not (T.null (fmNote fm)) ]
      pure $ [ ColorText (lvName lv) 1.0 1.0 0.5 ] ++ hint ++ [ Separator ]
             ++ (if idle then editRows else readRows)
             ++ [ Separator ] ++ buttons ++ statusLines
  where
    orNone t = if T.null t then "(none)" else t
    shown i t = if i == 36003 && noMediaType t then "no media type" else orNone t

-- | True when the event was this form's (or its tabs').
parcelMediaFormEvent :: UIEvent -> IO Bool
parcelMediaFormEvent ev = case ev of
  TabChanged i _
    | i == idTabGeneral -> writeIORef tabRef 0 >> pure True
    | i == idTabMedia -> writeIORef tabRef 1 >> pure True
  CheckboxToggled i b
    | i `elem` [ c | (c, _, _, _) <- checkFields ] -> do
        modifyIORef' formRef (fmap (\fm -> fm { fmChecks = Map.insert i b (fmChecks fm), fmNote = "" }))
        pure True
  ButtonClicked i
    | i == idRevert -> writeIORef formRef Nothing >> pure True
    | i == idApply -> apply >> pure True
  _ -> pure False

-- | Send only what the person changed; the write itself checks everything else. A box whose
-- value means the same as the land's ("00" for 0, a trailing space on a URL) is not a change.
-- Refused when the land changed since the boxes were filled (the edits were for that land).
apply :: IO ()
apply = do
  mf <- readIORef formRef
  v <- parcelMusicView
  case mf of
    Nothing -> pure ()
    Just fm
      | fmap (\lv -> (lvLocalId lv, lvRegion lv)) (pmvLand v) /= Just (fmLand fm) ->
          setNote fm "The land changed; check the values and press Apply again."
    Just fm -> do
      cur <- mapM (\(i, _) -> (,) i <$> getInputBuf i) (fmFilled fm)
      let typed = [ (i, s) | ((i, s), (_, s0)) <- zip cur (fmFilled fm), s /= s0
                           , textEdit (i, s) /= textEdit (i, s0) ]
          keyOf i = case [ k | (j, k, _, _) <- textFields, j == i ] of
            (k : _) -> k
            [] -> ""
          trim = T.unpack . T.strip . T.pack
          textEdit :: (Word32, String) -> Either String (String, LLSD)
          textEdit (i, s) = case keyOf i of
            k | k `elem` ["media_width", "media_height"] ->
                  maybe (Left "Width and height must be whole numbers.")
                        (\n -> Right (k, LLSDInteger n)) (readMaybe (trim s) :: Maybe Int32)
              | k == "media_desc" -> Right (k, LLSDString s)
              | otherwise -> Right (k, LLSDString (trim s))
          checkEdits = [ (k, LLSDInteger (if b then 1 else 0))
                       | (i, k, _, _) <- checkFields
                       , Just b <- [Map.lookup i (fmChecks fm)]
                       , Map.lookup i (fmChecks0 fm) /= Just b ]
      case mapM textEdit typed of
        Left why -> setNote fm (T.pack why)
        Right textEdits
          | null (textEdits ++ checkEdits) -> setNote fm "Nothing changed."
          | otherwise -> setNote fm "" >> parcelMediaApply (textEdits ++ checkEdits)
  where
    setNote fm t = writeIORef formRef (Just fm { fmNote = t })
