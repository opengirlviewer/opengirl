-- | Existing per-frame view data, isolated to let view modules avoid importing Panels.
-- This changes module ownership only; PIN_RENDER and all field meanings are unchanged.
module Viewer.GUI.PanelContext (PanelContext(..)) where
import Data.Text (Text)
import Data.Word (Word8,Word64)
import Viewer.SceneTypes (SceneObject)
import Viewer.GUI.AreaSearch (AreaSearchState)
import Viewer.GUI.PanelState (InventoryState)

-- | Per-frame context needed by panels (read from WorldDemo state).
data PanelContext = PanelContext
  { pcFrameCount  :: !Int
  , pcFps         :: !Float
  , pcObjectCount :: !Int
  , pcDrawCalls   :: !Int
  , pcTexCount    :: !Int
  , pcSceneObjects :: ![SceneObject]   -- ^ all objects for area search
  , pcCamPos       :: !(Float, Float, Float)  -- ^ camera position (SL coords)
  , pcAreaSearch   :: !(Maybe AreaSearchState)  -- ^ area search state
  , pcFrameMs     :: !Float  -- ^ total frame time in ms
  , pcGpuMs       :: !Float  -- ^ GPU time in ms
  , pcCpuMs       :: !Float  -- ^ CPU time in ms
  , pcTexStats    :: !(Int, Int, Int)  -- ^ (decoded, failed, active downloads)
  , pcMeshStats   :: !(Int, Int, Int)  -- ^ (decoded, failed, active downloads)
  , pcCulledCount :: !Int    -- ^ frustum-culled objects this frame
  , pcTotalObjects :: !Int   -- ^ total objects in scene graph
  , pcRegionName  :: !Text   -- ^ current region name
  , pcNetStats    :: !(Int, Int, Int, Int)  -- ^ (pktsRecv, pktsSent, bytesRecv, bytesSent)
  , pcNetRates   :: !(Int, Int, Int, Int)  -- ^ (pktsRecv/s, pktsSent/s, bytesRecv/s, bytesSent/s)
  , pcMeshCount  :: !Int  -- ^ mesh objects in draw range
  , pcSculptCount :: !Int -- ^ sculpt objects in draw range
  , pcAvatarCount :: !Int -- ^ avatars in draw range
  , pcCamFwd     :: !(Float, Float, Float)  -- ^ camera forward direction (SL coords)
  , pcBalance    :: !Int                    -- ^ L$ balance
  , pcInventory  :: !(Maybe InventoryState) -- ^ inventory state (if available)
  , pcParcelName :: !Text                  -- ^ current parcel name
  , pcWinWidth   :: !Float                 -- ^ window width in pixels
  , pcWinHeight  :: !Float                 -- ^ window height in pixels
  , pcAnimStats  :: !(Int, Int, Int)       -- ^ (decoded, failed, active) animation assets
  , pcAnimPlaying :: !Int                  -- ^ total animations currently playing (all avatars)
  , pcRegionHandle :: !Word64              -- ^ current region handle (for world map)
  , pcSimAccess   :: !Word8               -- ^ sim access level (13=PG, 21=Mature, 42=Adult)
  }

